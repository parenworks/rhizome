;;; Tests for the pure-CL DBus wire layer: the session bus path,
;;; marshalling roundtrips, recorded Notify calls, and LIVE
;;; integration (auth, Hello, RequestName, GetNameOwner,
;;; Properties.Get) against a private dbus-daemon started for the run.
;;; The live section never connects to the session bus: it refuses
;;; unless the bus path names the private daemon's socket, and it is
;;; skipped when dbus-daemon is missing or does not start.

(ql:quickload :rhizome :silent t)

(in-package #:rhizome)

;;; notify-send 0.8.9 Notify calls captured from a session bus
;;; (dbus-monitor --binary), one whole little-endian message each.
(defparameter *notify-send-test-wire*
  "6c0100016c000000090000009600000001016f001e0000002f6f72672f667265
656465736b746f702f4e6f74696669636174696f6e730000020173001d000000
6f72672e667265656465736b746f702e4e6f74696669636174696f6e73000000
06017300050000003a312e3232000000080167000d73757373736173617b7376
7d6900000000000003017300060000004e6f7469667900000701730005000000
3a312e38330000000b0000006e6f746966792d73656e64000000000000000000
0000000004000000746573740000000000000000000000000000000030000000
07000000757267656e637900017900010a00000073656e6465722d7069640001
780000000000000083d501000000000020030000")

(defparameter *notify-send-critical-wire*
  "6c0100016c000000090000009600000001016f001e0000002f6f72672f667265
656465736b746f702f4e6f74696669636174696f6e730000020173001d000000
6f72672e667265656465736b746f702e4e6f74696669636174696f6e73000000
06017300050000003a312e3232000000080167000d73757373736173617b7376
7d6900000000000003017300060000004e6f7469667900000701730005000000
3a312e38350000000b0000006e6f746966792d73656e64000000000000000000
0000000004000000746573740000000000000000000000000000000030000000
07000000757267656e637900017900020a00000073656e6465722d7069640001
7800000000000000cad501000000000000000000")

(defparameter *notify-send-probe-wire*
  "6c0100017c000000090000009600000001016f001e0000002f6f72672f667265
656465736b746f702f4e6f74696669636174696f6e730000020173001d000000
6f72672e667265656465736b746f702e4e6f74696669636174696f6e73000000
06017300050000003a312e3232000000080167000d73757373736173617b7376
7d6900000000000003017300060000004e6f7469667900000701730005000000
3a312e38370000000b0000006e6f746966792d73656e64000000000000000000
00000000100000007268697a6f6d652d70726f62652d72310000000000000000
0000000000000000300000000000000007000000757267656e63790001790001
0a00000073656e6465722d706964000178000000000000000ad6010000000000
20030000")

;;; A connection's reader thread reads one end of a socket pair; the
;;; checks write wire bytes to the other end.
(defun test-socketpair ()
  "Return a connected pair of AF_UNIX stream sockets as two descriptors."
  (cffi:with-foreign-object (fds :int 2)
    (assert (zerop (cffi:foreign-funcall "socketpair" :int 1 :int 1 :int 0
                                         :pointer fds :int)))
    (values (cffi:mem-aref fds :int 0) (cffi:mem-aref fds :int 1))))

(defun test-fake-connection (fd)
  "Return a DBUS-CONNECTION on descriptor FD with its reader thread
running, as DBUS-CONNECT leaves one after Hello. An error out of
DBUS-READER-LOOP ends the thread, not the test process."
  (let ((conn (make-dbus-connection
                :fd fd :lock (bt:make-lock "test-dbus")
                :pending (make-hash-table) :queue nil
                :queue-lock (bt:make-lock "test-dbus-queue")
                :queue-cond (bt:make-condition-variable)
                :running t :unique-name ":1.1")))
    (setf (dbus-connection-thread conn)
          (bt:make-thread (lambda ()
                            (handler-case (dbus-reader-loop conn)
                              (error (e) e)))
                          :name "test-dbus-reader"))
    conn))

(defun test-close-connection (conn)
  "Shut CONN's socket down, wait for its reader thread to end, then
close CONN's descriptor."
  (cffi:foreign-funcall "shutdown" :int (dbus-connection-fd conn)
                                   :int 2 :int)
  (bt:join-thread (dbus-connection-thread conn))
  (%sock-close (dbus-connection-fd conn)))

(defun test-await (predicate &optional (seconds 3))
  "Poll PREDICATE until it returns true or SECONDS pass; return its
last value."
  (loop with deadline = (+ (get-internal-real-time)
                           (* seconds internal-time-units-per-second))
        for value = (funcall predicate)
        until (or value (> (get-internal-real-time) deadline))
        do (sleep 0.02)
        finally (return value)))

(defun test-peer-eof-p (fd &optional (seconds 2))
  "T when a read on FD returns end of file within SECONDS. NIL when:
- FD has no input by then;
- the read yields data;
- the read fails after poll reports a hang-up or error."
  (cffi:with-foreign-object (pfd :char 8)
    (setf (cffi:mem-ref pfd :int 0) fd
          (cffi:mem-ref pfd :short 4) 1   ; POLLIN
          (cffi:mem-ref pfd :short 6) 0)
    (and (plusp (cffi:foreign-funcall "poll" :pointer pfd :unsigned-long 1
                                      :int (round (* seconds 1000)) :int))
         (cffi:with-foreign-pointer (buf 1)
           (zerop (%sock-read fd buf 1))))))

(defun test-queued (conn)
  "Return CONN's incoming queue head first: a message as its serial,
any other item as itself."
  (bt:with-lock-held ((dbus-connection-queue-lock conn))
    (mapcar (lambda (item)
              (if (dbus-message-p item) (dbus-message-serial item) item))
            (dbus-connection-queue conn))))

(defun test-call-bytes (serial &key (signature "s") (values (list "ping")))
  "Return the wire bytes of a method call with SERIAL, as a peer sends it."
  (build-outgoing
    (make-outgoing-message
      :type +dbus-msg-call+ :destination ":1.1"
      :path "/org/rhizome/Test" :interface "org.rhizome.Test"
      :member "Ping" :signature signature :values values)
    serial))

(require :sb-posix)

(defun call-with-session-bus-address (address thunk)
  "Call THUNK with DBUS_SESSION_BUS_ADDRESS set to ADDRESS in this
process, or unset when ADDRESS is NIL, and return its values. The
previous value is restored on exit."
  (let ((old (uiop:getenv "DBUS_SESSION_BUS_ADDRESS")))
    (flet ((put (value)
             (if value
                 (sb-posix:setenv "DBUS_SESSION_BUS_ADDRESS" value 1)
                 (sb-posix:unsetenv "DBUS_SESSION_BUS_ADDRESS"))))
      (put address)
      (unwind-protect (funcall thunk)
        (put old)))))

(defun dbus-test-daemon-program ()
  "Absolute path of the dbus-daemon executable, or NIL when none is
installed."
  (let ((found (handler-case
                   (string-trim '(#\Newline)
                                (uiop:run-program
                                 '("sh" "-c" "command -v dbus-daemon")
                                 :output :string :ignore-error-status t))
                 (error () nil))))
    (and found (plusp (length found)) found)))

(defun dbus-test-private-bus-config (socket)
  "Text of a session bus configuration that listens on SOCKET only and
has no activatable services."
  (format nil "<!DOCTYPE busconfig PUBLIC \"-//freedesktop//DTD D-Bus Bus Configuration 1.0//EN\"
 \"http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd\">
<busconfig><type>session</type><listen>unix:path=~A</listen>
<auth>EXTERNAL</auth><policy context=\"default\">
<allow send_destination=\"*\" eavesdrop=\"true\"/><allow eavesdrop=\"true\"/>
<allow own=\"*\"/></policy></busconfig>~%"
          socket))

(defun call-with-private-bus (function)
  "Start a dbus-daemon listening only on a socket in a fresh temporary
directory and call FUNCTION with the socket path and the bus address.
Return FUNCTION's value, or :SKIPPED when dbus-daemon is not installed
or its socket does not appear. On exit the daemon is killed and the
directory removed."
  (let ((program (dbus-test-daemon-program))
        (dir nil)
        (process nil))
    (unless program
      (format t "~&SKIP: dbus-daemon not installed; live broker assertions skipped~%")
      (return-from call-with-private-bus :skipped))
    (unwind-protect
         (let* ((root (setf dir
                            (sb-posix:mkdtemp
                             (namestring
                              (merge-pathnames "rhizome-dbus-test-XXXXXX"
                                               (uiop:temporary-directory))))))
                (socket (format nil "~A/bus" root))
                (config (format nil "~A/bus.conf" root)))
           (with-open-file (s config :direction :output)
             (write-string (dbus-test-private-bus-config socket) s))
           (setf process
                 (uiop:launch-program
                  (list program (format nil "--config-file=~A" config)
                        "--nofork")
                  :output nil :error-output nil))
           (loop repeat 100
                 until (or (probe-file socket)
                           (not (uiop:process-alive-p process)))
                 do (sleep 0.05))
           (if (probe-file socket)
               (funcall function socket (format nil "unix:path=~A" socket))
               (progn
                 (format t "~&SKIP: dbus-daemon did not start; live broker assertions skipped~%")
                 :skipped)))
      (when process
        (handler-case (uiop:terminate-process process)
          (error () nil))
        (uiop:wait-process process))
      (when dir
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir)
                                    :validate t
                                    :if-does-not-exist :ignore)))))

(defun dbus-live-checks (ok private-socket)
  "Run the live broker checks over a connection to PRIVATE-SOCKET,
reporting each through OK, called as (OK name actual expected).
Return :RAN. When DBUS-BUS-PATH is not PRIVATE-SOCKET, report one
failed check and return :REFUSED without connecting: this guard keeps
the checks off any bus but the private daemon's."
  (let ((path (dbus-bus-path)))
    (unless (and (stringp private-socket) (string= path private-socket))
      (funcall ok "the session bus path is the private daemon's socket; refusing to connect"
               path private-socket)
      (return-from dbus-live-checks :refused))
    (format t "~&LIVE: connecting to the private dbus-daemon at ~A~%" path)
    (let ((conn (dbus-connect :path path)))
      (unwind-protect
           (progn
             (funcall ok "connects to the private bus" (and conn t) t)
             (when conn
               (funcall ok "Hello returned a unique name"
                        (and (search ":1." (dbus-connection-unique-name conn)
                                     :test #'string=)
                             t)
                        t)
               (let ((names (dbus-list-names conn)))
                 (funcall ok "ListNames sees the broker's own name"
                          (and (member "org.freedesktop.DBus" names
                                       :test #'string=)
                               t)
                          t))
               (funcall ok "RequestName succeeds (1 = primary owner)"
                        (dbus-request-name conn "org.rhizome.Test") 1)
               (multiple-value-bind (reply body)
                   (dbus-call conn "org.freedesktop.DBus" "/org/freedesktop/DBus"
                              "org.freedesktop.DBus" "GetNameOwner"
                              :signature "s"
                              :values (list "org.rhizome.Test"))
                 (funcall ok "GetNameOwner returns our unique name"
                          (and reply (first body)
                               (string= (first body)
                                        (dbus-connection-unique-name conn)))
                          t))
               (multiple-value-bind (reply body)
                   (dbus-call conn "org.freedesktop.DBus" "/org/freedesktop/DBus"
                              "org.freedesktop.DBus.Properties" "Get"
                              :signature "ss"
                              :values (list "org.freedesktop.DBus" "Features"))
                 (funcall ok "Properties.Get returns a variant (broker's Features)"
                          (and reply (consp (first body))
                               (string= (car (first body)) "as"))
                          t))
               (funcall ok "reader thread running"
                        (and (bt:thread-alive-p (dbus-connection-thread conn)) t)
                        t)))
        ;; SHUT_RDWR: the reader's blocked read returns end of file
        (when conn
          (cffi:foreign-funcall "shutdown" :int (dbus-connection-fd conn)
                                           :int 2 :int)
          (bt:join-thread (dbus-connection-thread conn))
          (%sock-close (dbus-connection-fd conn)))))
    :ran))

(defun dbus-refusal-control (ok)
  "Check through OK that DBUS-LIVE-CHECKS refuses when
DBUS_SESSION_BUS_ADDRESS names the usual session bus and no private
daemon runs. For the duration, DBUS-CONNECT and %SOCK-CONNECT are
replaced by functions that record the call and signal an error, so a
missing refusal fails here without reaching any bus."
  (let ((calls '())
        (inner '())
        (result nil)
        (saved (list (cons 'dbus-connect (fdefinition 'dbus-connect))
                     (cons '%sock-connect (fdefinition '%sock-connect)))))
    (flet ((recorder (name)
             (lambda (&rest args)
               (push (cons name args) calls)
               (error "~A called in the refusal control" name))))
      (unwind-protect
           (progn
             (setf (fdefinition 'dbus-connect) (recorder 'dbus-connect)
                   (fdefinition '%sock-connect) (recorder '%sock-connect))
             (setf result
                   (handler-case
                       (call-with-session-bus-address
                        (format nil "unix:path=/run/user/~D/bus" (%sock-getuid))
                        (lambda ()
                          (dbus-live-checks
                           (lambda (name actual expected)
                             (push (list name (equal actual expected)) inner))
                           "/nonexistent/rhizome-dbus-control/bus")))
                     (error (e) (list :error (princ-to-string e))))))
        (loop for (name . function) in saved
              do (setf (fdefinition name) function))))
    (funcall ok "with the session bus address set and no private daemon, the live section refuses"
             result :refused)
    (funcall ok "the refusal reports one failed check"
             (mapcar #'second inner) '(nil))
    (funcall ok "the refusal makes no connection attempt"
             (reverse calls) nil)))

(let ((pass 0) (fail 0))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass) (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected)))))
    ;; --- the session bus address (no connection) ---
    (ok "unix:path=X in DBUS_SESSION_BUS_ADDRESS yields X"
        (call-with-session-bus-address "unix:path=/tmp/rhizome-dbus-test/bus"
                                       #'dbus-bus-path)
        "/tmp/rhizome-dbus-test/bus")
    (ok "unix:path=X,guid=abc yields X"
        (call-with-session-bus-address
         "unix:path=/tmp/rhizome-dbus-test/bus,guid=abc" #'dbus-bus-path)
        "/tmp/rhizome-dbus-test/bus")
    (ok "in an address list, the first unix:path entry gives the path"
        (call-with-session-bus-address
         "tcp:host=localhost,port=1;unix:path=/tmp/rhizome-dbus-test/a,guid=abc;unix:path=/tmp/rhizome-dbus-test/b"
         #'dbus-bus-path)
        "/tmp/rhizome-dbus-test/a")
    (ok "with no address set, the path is /run/user/<uid>/bus"
        (call-with-session-bus-address nil #'dbus-bus-path)
        (format nil "/run/user/~D/bus" (%sock-getuid)))
    ;; --- marshalling roundtrips ---
    (let ((buf (make-dbus-buffer)))
      (dbus-marshal buf '(:byte) 200)
      (ok "byte roundtrip" (nth-value 0 (dbus-unmarshal buf '(:byte) 0)) 200))
    (let ((buf (make-dbus-buffer)))
      (dbus-marshal buf '(:boolean) t)
      (ok "boolean roundtrip"
          (nth-value 0 (dbus-unmarshal buf '(:boolean) 0)) t))
    (let ((buf (make-dbus-buffer)))
      (dbus-marshal buf '(:string) "hello wörld")
      (ok "utf8 string roundtrip"
          (nth-value 0 (dbus-unmarshal buf '(:string) 0)) "hello wörld"))
    (let ((buf (make-dbus-buffer)))
      (dbus-marshal buf '(:int32) -7)
      (ok "int32 roundtrip"
          (nth-value 0 (dbus-unmarshal buf '(:int32) 0))
          (ldb (byte 32 0) -7)))
    (let ((buf (make-dbus-buffer)))
      (dbus-marshal buf '(:variant) (cons "s" "a variant"))
      (ok "variant roundtrip"
          (nth-value 0 (dbus-unmarshal buf '(:variant) 0))
          (cons "s" "a variant")))
    (let ((buf (make-dbus-buffer)))
      (dbus-marshal buf '(:double) 1.5d0)
      (ok "double roundtrip"
          (nth-value 0 (dbus-unmarshal buf '(:double) 0)) 1.5d0))
    (let ((buf (make-dbus-buffer)))
      ;; the header-fields signature: array of (byte, variant).
      ;; The last element carries NO trailing padding inside the
      ;; array length (pinned against gdbus's Hello wire bytes;
      ;; dbus-broker rejects the padded form)
      (dbus-marshal buf '(:array (:struct (:byte) (:variant)))
                    (list (list 1 (cons "o" "/a/path"))
                          (list 3 (cons "s" "Member"))))
      (ok "a(yv) roundtrip"
          (nth-value 0
            (dbus-unmarshal buf '(:array (:struct (:byte) (:variant))) 0))
          (list (list 1 (cons "o" "/a/path"))
                (list 3 (cons "s" "Member")))))
    ;; an INT64 aligns to 8: after an INT32 it starts at offset 8,
    ;; not 4
    (let ((buf (make-dbus-buffer)))
      (dbus-marshal buf '(:struct (:int32) (:int64))
                    (list 7 #x0102030405060708))
      (ok "(ix) roundtrip, int64 after an int32"
          (nth-value 0
            (dbus-unmarshal buf '(:struct (:int32) (:int64)) 0))
          (list 7 #x0102030405060708)))
    (let ((buf (make-dbus-buffer)))
      (dbus-marshal buf '(:int32) 7)
      (dbus-marshal buf '(:uint64) #x1122334455667788)
      (ok "uint64 read from offset 4 decodes the 8-aligned value"
          (nth-value 0
            (dbus-unmarshal buf '(:uint64)
                            (nth-value 1 (dbus-unmarshal buf '(:int32) 0))))
          #x1122334455667788))
    (let ((buf (make-dbus-buffer)))
      ;; the array length excludes the 4 bytes of padding between
      ;; the length word and the first 8-aligned element; the last
      ;; element here is 4 bytes long and starts on the boundary
      ;; where the first one ends
      (dbus-marshal buf '(:array (:struct (:variant)))
                    (list (list (cons "s" "abcdefg"))
                          (list (cons "y" 5))))
      (ok "a(v) roundtrip keeps a short last element"
          (nth-value 0
            (dbus-unmarshal buf '(:array (:struct (:variant))) 0))
          (list (list (cons "s" "abcdefg"))
                (list (cons "y" 5)))))

    ;; --- recorded Notify calls ---
    (flet ((wire-octets (hex)
             (let ((digits (remove-if-not
                            (lambda (c) (digit-char-p c 16)) hex)))
               (coerce (loop for i from 0 below (length digits) by 2
                             collect (parse-integer digits :start i
                                                           :end (+ i 2)
                                                           :radix 16))
                       '(vector (unsigned-byte 8))))))
      (loop for (label hex summary urgency pid expire)
              in (list (list "notify-send -t 800 test"
                             *notify-send-test-wire* "test" 1 120195 800)
                       (list "notify-send -u critical -t 0 test"
                             *notify-send-critical-wire* "test" 2 120266 0)
                       (list "notify-send -t 800 rhizome-probe-r1"
                             *notify-send-probe-wire* "rhizome-probe-r1"
                             1 120330 800))
            do (let* ((msg (ignore-errors (parse-message (wire-octets hex))))
                      (body (and msg (dbus-message-body msg)))
                      (hints (seventh body)))
                 (flet ((hint (key)
                          (cdr (second (assoc key hints :test #'equal)))))
                   (ok (format nil "~A: parses" label) (and msg t) t)
                   (ok (format nil "~A: summary" label)
                       (fourth body) summary)
                   (ok (format nil "~A: urgency hint" label)
                       (hint "urgency") urgency)
                   (ok (format nil "~A: sender-pid hint" label)
                       (hint "sender-pid") pid)
                   (ok (format nil "~A: expire timeout" label)
                       (eighth body) expire)))))

    ;; --- a connection's reader thread on a socket pair ---
    (multiple-value-bind (ours theirs) (test-socketpair)
      (let ((conn (test-fake-connection ours)))
        (unwind-protect
             (let* ((bad (test-call-bytes 1))
                    (sig (search (vector 8 1 (char-code #\g) 0 1
                                         (char-code #\s) 0)
                                 bad)))
               ;; a body signature naming a type that does not exist
               (setf (aref bad (+ sig 5)) (char-code #\z))
               (sock-write-all theirs bad)
               (sock-write-all theirs (test-call-bytes 2))
               (test-await (lambda () (test-queued conn)) 2)
               (ok "a message that does not parse is dropped"
                   (test-queued conn) '(2))
               (ok "the reader keeps reading after a message that does not parse"
                   (and (bt:thread-alive-p (dbus-connection-thread conn))
                        (dbus-connection-running conn))
                   t))
          (test-close-connection conn)
          (%sock-close theirs))))
    ;; a big-endian header, which the parser does not read
    (multiple-value-bind (ours theirs) (test-socketpair)
      (let ((conn (test-fake-connection ours)))
        (unwind-protect
             (progn
               (sock-write-all theirs
                               (coerce (list (char-code #\B) 1 0 1 0 0 0 0
                                             0 0 0 4 0 0 0 0)
                                       '(vector (unsigned-byte 8))))
               (sock-write-all theirs (test-call-bytes 5))
               (test-await (lambda () (test-queued conn)) 2)
               (ok "a big-endian message is dropped" (test-queued conn) '(5))
               (ok "the reader keeps reading after a big-endian message"
                   (and (bt:thread-alive-p (dbus-connection-thread conn))
                        (dbus-connection-running conn))
                   t))
          (test-close-connection conn)
          (%sock-close theirs))))
    ;; a body length past the 128 MiB protocol maximum cannot be framed
    (multiple-value-bind (ours theirs) (test-socketpair)
      (let ((conn (test-fake-connection ours))
            (huge (+ (expt 2 27) 8)))
        (unwind-protect
             (progn
               (sock-write-all theirs
                               (coerce (list (char-code #\l) 1 0 1
                                             (ldb (byte 8 0) huge)
                                             (ldb (byte 8 8) huge)
                                             (ldb (byte 8 16) huge)
                                             (ldb (byte 8 24) huge)
                                             1 0 0 0 0 0 0 0)
                                       '(vector (unsigned-byte 8))))
               (test-await (lambda () (test-queued conn)) 2)
               (ok "a length past the protocol maximum shuts the connection down"
                   (list (dbus-connection-running conn) (test-queued conn))
                   '(nil (:closed)))
               ;; before the cleanup below shuts or closes anything
               (ok "the peer reads end of file after a header past the protocol maximum"
                   (test-peer-eof-p theirs) t))
          (test-close-connection conn)
          (%sock-close theirs))))
    ;; several messages in one read, then the peer closing
    (multiple-value-bind (ours theirs) (test-socketpair)
      (let ((conn (test-fake-connection ours)))
        (unwind-protect
             (progn
               (sock-write-all theirs
                               (concatenate '(vector (unsigned-byte 8))
                                            (test-call-bytes 1)
                                            (test-call-bytes 2)
                                            (test-call-bytes 3)))
               (test-await (lambda () (= 3 (length (test-queued conn)))) 2)
               (ok "messages are queued in arrival order"
                   (test-queued conn) '(1 2 3))
               (%sock-close theirs)
               (setf theirs nil)
               (test-await (lambda () (member :closed (test-queued conn))) 2)
               (ok ":CLOSED is queued after the messages read before it"
                   (test-queued conn) '(1 2 3 :closed)))
          (test-close-connection conn)
          (when theirs (%sock-close theirs)))))
    ;; longer than *DBUS-MAX-MESSAGE-BYTES*, within the protocol maximum
    (multiple-value-bind (ours theirs) (test-socketpair)
      (let ((conn (test-fake-connection ours))
            (limit *dbus-max-message-bytes*))
        (unwind-protect
             (progn
               (setf *dbus-max-message-bytes* 4096)
               (sock-write-all theirs
                               (test-call-bytes
                                 6 :values (list (make-string
                                                  8000
                                                  :initial-element #\x))))
               (sock-write-all theirs (test-call-bytes 7))
               (test-await (lambda () (test-queued conn)) 2)
               (ok "a message longer than the limit is dropped"
                   (test-queued conn) '(7))
               (ok "the reader keeps reading after a message over the limit"
                   (and (bt:thread-alive-p (dbus-connection-thread conn))
                        (dbus-connection-running conn))
                   t))
          (setf *dbus-max-message-bytes* limit)
          (test-close-connection conn)
          (%sock-close theirs))))
    ;; a fields array past the array limit, in a message under the
    ;; message limit: the log names the array length and the array limit
    (multiple-value-bind (ours theirs) (test-socketpair)
      (unwind-protect
           (let ((fields (+ +dbus-max-array-bytes+ 8))
                 (result :unread)
                 (log nil))
             (assert (<= (+ fields 24) +dbus-max-message-length+))
             (sock-write-all theirs
                             (coerce (list (char-code #\l) 1 0 1 0 0 0 0
                                           1 0 0 0
                                           (ldb (byte 8 0) fields)
                                           (ldb (byte 8 8) fields)
                                           (ldb (byte 8 16) fields)
                                           (ldb (byte 8 24) fields))
                                     '(vector (unsigned-byte 8))))
             (setf log (with-output-to-string (*standard-output*)
                         (setf result (dbus-read-message ours))))
             (ok "a fields array past the array limit logs the array limit"
                 (list result
                       (and (search (format nil "header fields length ~D"
                                            fields)
                                    log)
                            t)
                       (and (search (format nil "array length ~D"
                                            +dbus-max-array-bytes+)
                                    log)
                            t))
                 '(nil t t)))
        (%sock-close ours)
        (%sock-close theirs)))

    ;; --- the live broker, on a private daemon only ---
    (dbus-refusal-control #'ok)
    (call-with-private-bus
     (lambda (socket address)
       (call-with-session-bus-address
        address
        (lambda () (dbus-live-checks #'ok socket))))))

  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (unless (zerop fail) (uiop:quit 1)))

(uiop:quit 0)
