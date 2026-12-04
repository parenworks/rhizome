;;; IPC for Rhizome: the stumpish equivalent
;;;
;;; A Unix domain socket ($XDG_RUNTIME_DIR/rhizome.sock, or
;;; /tmp/rhizome-UID.sock when XDG_RUNTIME_DIR is unset or empty) that
;;; accepts one command per line and replies with the result:
;;;
;;;   rhizome-cmd switch-workspace 3
;;;   rhizome-cmd current-workspace
;;;   rhizome-cmd "(+ 1 2)"            ; Lisp forms are evaluated
;;;
;;; Safety model: the socket thread only reads and writes bytes.
;;; Commands are enqueued and executed by the WM's main thread (see
;;; the poll loop in wm-protocol.lisp), so no Wayland request is ever
;;; made from a foreign thread.

(in-package #:rhizome)

;;; --- Command queue (drained by the main loop) ---

(defvar *ipc-queue* nil
  "Pending command thunks, executed by the WM's main thread.")
(defvar *ipc-lock* (bt:make-lock "rhizome-ipc")
  "Protects *ipc-queue*.")

(defun ipc-enqueue (thunk)
  "Queue THUNK for execution by the WM's main thread."
  (bt:with-lock-held (*ipc-lock*)
    (push thunk *ipc-queue*)))

(defun ipc-drain ()
  "Execute all queued commands on the calling (main) thread."
  (loop
    (let ((thunk nil))
      (bt:with-lock-held (*ipc-lock*)
        (setf thunk (pop *ipc-queue*)))
      (unless thunk (return))
      (handler-case
          (funcall thunk)
        (serious-condition (e)
          (format t "~&; Rhizome: ipc command error: ~A~%"
                  (format-reply "~A" e)))))))

;;; --- Command dispatch ---

(defvar *command-reply-seconds* 1
  "Seconds ipc-dispatch-line shows a command's reply (see
show-command-reply).")

(defun parse-command-line (line)
  "Split a NAME ARGS... command LINE. Return the command keyword and
its argument list. Arguments are split on whitespace and each one
that reads as an integer becomes that integer; a command listed in
*rest-of-line-commands* gets the rest of the line as one string."
  (let* ((name-and-rest (cl-ppcre:split "\\s+" line :limit 2))
         (command (intern (string-upcase (first name-and-rest)) :keyword))
         (rest (second name-and-rest)))
    (values command
            (cond ((or (null rest) (zerop (length rest))) nil)
                  ((member command *rest-of-line-commands*) (list rest))
                  (t (mapcar (lambda (token)
                               (or (ignore-errors (parse-integer token))
                                   token))
                             (cl-ppcre:split "\\s+" rest)))))))

(defun ipc-dispatch-line (line)
  "Execute one command LINE and return the result as a string.
A line starting with ( is evaluated as a Lisp form in the RHIZOME
package; otherwise it is NAME ARGS..., split by parse-command-line and
looked up with find-command.
The result is printed with FORMAT-REPLY, so any value, and any serious
condition from the evaluation or the command, yields a bounded string.
The reply to a form or a command is shown on screen only when it is
non-empty and the form or command showed no message of its own."
  (let ((line (string-trim " " (remove #\newline line))))
    (cond
      ((zerop (length line)) "")
      ((char= (char line 0) #\()
       (let ((serial *message-serial*)
             (result
               (handler-case
                   (let ((*package* (find-package "RHIZOME")))
                     (format-reply "~{~A~^ ~}"
                                   (multiple-value-list
                                     (eval (read-from-string line)))))
                 (serious-condition (e)
                   (format-reply "error: ~A" e)))))
         (show-command-reply result serial 1)))
      (t
       (multiple-value-bind (command args) (parse-command-line line)
         (let ((handler (find-command command)))
           (cond
             (handler
               (let ((serial *message-serial*)
                      (result
                        (handler-case
                            (let ((r (funcall handler (current-output)
                                                   args)))
                              (format-reply "~A" (or r "")))
                          (serious-condition (e)
                            (format-reply "error: ~A" e)))))
                 (show-command-reply result serial *command-reply-seconds*)))
             (t
               (format nil "unknown command: ~A (try: ~{~A~^ ~})"
                       command (command-names))))))))))

;;; --- Unix domain socket via CFFI (no extra dependencies) ---

(defun ipc-socket-path ()
  "Path of the IPC socket: $XDG_RUNTIME_DIR/rhizome.sock, or
/tmp/rhizome-UID.sock when XDG_RUNTIME_DIR is unset or empty.
session/rhizome-cmd computes the same path."
  (or (let ((override (uiop:getenv "RHIZOME_IPC_SOCKET")))
        (and override (plusp (length override)) override))
      (let ((runtime-dir (uiop:getenv "XDG_RUNTIME_DIR")))
        (if (and runtime-dir (plusp (length runtime-dir)))
            (concatenate 'string runtime-dir "/rhizome.sock")
            (format nil "/tmp/rhizome-~A.sock"
                    (cffi:foreign-funcall "getuid" :int))))))

(defparameter *ipc-thread* nil
  "The accept-thread for the IPC socket.")
(defparameter *ipc-fd* nil
  "Listening socket fd.")

(defun %ipc-socket ()
  (cffi:foreign-funcall "socket" :int 1 :int 1 :int 0 :int)) ; AF_UNIX, SOCK_STREAM

(defun %ipc-bind (fd path)
  "Bind FD to PATH (a unix socket address)."
  (cffi:with-foreign-object (addr :uint8 110)
    (cffi:foreign-funcall "memset" :pointer addr :int 0 :long 110 :pointer)
    (setf (cffi:mem-aref addr :uint16 0) 1) ; AF_UNIX
    (cffi:with-foreign-string (cpath path)
      (loop for i below (min 107 (length path))
            do (setf (cffi:mem-aref addr :uint8 (+ 2 i))
                     (cffi:mem-aref cpath :uint8 i))))
    (cffi:foreign-funcall "bind" :int fd :pointer addr :uint 110 :int)))

(defun %ipc-write-string (fd string)
  "Write STRING to FD as UTF-8 followed by a newline. Write every
encoded octet, retrying short writes and writes interrupted by a
signal. Return the number of octets written, or NIL when write fails."
  (let* ((octets (sb-ext:string-to-octets
                  (concatenate 'string string (string #\newline))
                  :external-format :utf-8))
         (total (length octets)))
    (cffi:with-pointer-to-vector-data (ptr octets)
      (loop with offset = 0
            while (< offset total)
            do (let ((n (cffi:foreign-funcall "write" :int fd
                                              :pointer (cffi:inc-pointer ptr offset)
                                              :long (- total offset) :long)))
                 (cond ((plusp n) (incf offset n))
                       ((and (minusp n) (= (sb-alien:get-errno) sb-unix:eintr)))
                       (t (return nil))))
            finally (return total)))))

(defun ipc-handle-connection (client-fd)
  "Read newline-terminated commands from CLIENT-FD until EOF,
queueing each for the main thread. Results are written back from the
main thread by the queued thunk."
  (cffi:with-foreign-object (buf :uint8 4096)
    (let ((acc ""))
      (loop
        (let ((n (cffi:foreign-funcall "read" :int client-fd :pointer buf
                                       :long 4096 :long)))
          (cond
            ((<= n 0) (return))
            (t
             (let ((chunk (cffi:foreign-string-to-lisp buf :count n)))
               (setf acc (concatenate 'string acc chunk))
               (let ((lines nil))
                 ;; split complete lines off the accumulator
                 (loop
                  (let ((pos (position #\newline acc)))
                    (unless pos (return))
                    (push (subseq acc 0 pos) lines)
                    (setf acc (subseq acc (1+ pos)))))
                 (dolist (line (nreverse lines))
                   (ipc-enqueue
                     (lambda ()
                       (%ipc-write-string client-fd (ipc-dispatch-line line))))))))))))
    (cffi:foreign-funcall "close" :int client-fd :int)))

(defun ipc-accept-loop (fd)
  "Accept connections until the socket closes."
  (handler-case
      (loop
        (let ((client (cffi:foreign-funcall "accept" :int fd
                                            :pointer (cffi:null-pointer)
                                            :pointer (cffi:null-pointer) :int)))
          (when (< client 0) (return))
          (ipc-handle-connection client)))
    (error (e)
      (format t "~&; Rhizome: ipc accept loop ended: ~A~%" e))))

(defun start-ipc-server (&optional (path (ipc-socket-path)))
  "Start the IPC command socket on PATH (the default location unless
given)."
  (when *ipc-thread* (return-from start-ipc-server))
  (let ((fd (%ipc-socket)))
    (when (< fd 0)
      (format t "~&; Rhizome: ipc: cannot create socket~%")
      (return-from start-ipc-server))
    (cffi:foreign-funcall "unlink" :string path :int)
    (when (< (%ipc-bind fd path) 0)
      (format t "~&; Rhizome: ipc: cannot bind ~A~%" path)
      (cffi:foreign-funcall "close" :int fd :int)
      (return-from start-ipc-server))
    (cffi:foreign-funcall "listen" :int fd :int 8 :int)
    (setf *ipc-fd* fd
          *ipc-thread*
          (bt:make-thread (lambda () (ipc-accept-loop fd))
                          :name "rhizome-ipc"))
    (format t "~&; Rhizome: ipc listening on ~A~%" path)))

(defun stop-ipc-server ()
  "Stop the IPC server and remove the socket."
  (when *ipc-fd*
    (cffi:foreign-funcall "shutdown" :int *ipc-fd* :int 2 :int)
    (cffi:foreign-funcall "close" :int *ipc-fd* :int)
    (setf *ipc-fd* nil))
  (when (and *ipc-thread* (bt:thread-alive-p *ipc-thread*))
    (handler-case (bt:destroy-thread *ipc-thread*)
      (error ())))
  (setf *ipc-thread* nil))

;;; --- Client side (used by tests; rhizome-cmd uses the shell) ---

(defun ipc-send-command (path line)
  "Connect to the IPC socket at PATH, send LINE, return the reply."
  (let ((fd (%ipc-socket)))
    (when (< fd 0) (error "cannot create socket"))
    (unwind-protect
         (progn
           (cffi:with-foreign-object (addr :uint8 110)
             (cffi:foreign-funcall "memset" :pointer addr :int 0 :long 110 :pointer)
             (setf (cffi:mem-aref addr :uint16 0) 1)
             (cffi:with-foreign-string (cpath path)
               (loop for i below (min 107 (length path))
                     do (setf (cffi:mem-aref addr :uint8 (+ 2 i))
                              (cffi:mem-aref cpath :uint8 i))))
             (when (< (cffi:foreign-funcall "connect" :int fd :pointer addr
                                            :uint 110 :int) 0)
               (error "cannot connect to ~A" path)))
           (%ipc-write-string fd line)
           ;; Read the reply (up to newline)
           ;; Decode once all octets are in: a multi-octet character
           ;; can straddle two reads
           (cffi:with-foreign-object (buf :uint8 4096)
             (let ((acc (make-array 0 :element-type '(unsigned-byte 8)
                                      :adjustable t :fill-pointer 0)))
               (loop
                 (let ((n (cffi:foreign-funcall "read" :int fd :pointer buf
                                                :long 4096 :long)))
                   (when (<= n 0) (return))
                   (dotimes (i n)
                     (vector-push-extend (cffi:mem-aref buf :uint8 i) acc))
                   (when (find 10 acc :start (- (length acc) n)) (return))))
               (let ((reply (sb-ext:octets-to-string
                             (coerce acc '(simple-array (unsigned-byte 8) (*)))
                             :external-format :utf-8)))
                 (string-trim " " (subseq reply 0 (or (position #\newline reply)
                                                      (length reply))))))))
      (cffi:foreign-funcall "close" :int fd :int))))
