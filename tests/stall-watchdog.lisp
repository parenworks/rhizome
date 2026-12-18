;;; Main-loop stall watchdog: a busy span longer than the threshold logs
;;; one [stall] report (start line, the main thread's backtrace, end line
;;; with the duration), and so does a main thread blocked in its idle
;;; wait while input is pending; an idle wait with no input pending, a
;;; normal loop, and a disabled threshold log nothing; a malformed
;;; threshold logs one line; a late watchdog wake logs one line. The
;;; backtrace capture decompresses no debug info on the stalled thread,
;;; and leaves a blocking read, poll, sleep, and Wayland read to complete
;;; with the right result. With interrupts disabled the backtrace is
;;; reported unavailable after a 250 ms wait.
;;;
;;; Each case runs a stand-in main thread that calls the same markers
;;; and idle wait as RUN, with a 100 ms threshold.
(ql:quickload :rhizome)
(require :sb-bsd-sockets)
(require :sb-introspect)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(defparameter *stall-test-threshold-ms* 100
  "Stall threshold for these tests, in milliseconds.")

(defun stall-test-spin (seconds)
  "Compute without blocking for SECONDS of real time."
  (let ((end (+ (get-internal-real-time)
                (round (* seconds internal-time-units-per-second))))
        (n 0))
    (loop while (< (get-internal-real-time) end)
          do (setf n (logand (1+ (* n 3)) #xffff)))
    n))

(defun stall-test-stalled-function (seconds)
  "The function a stall happens in: spin for SECONDS."
  (stall-test-spin seconds)
  :done)

(defun stall-test-run (body &key (threshold-ms *stall-test-threshold-ms*)
                                 (interval 0.02) (after 0.15) fd
                                 (configure t))
  "Run BODY on a stand-in main thread named stall-test-main, watched by
a stall watchdog bound to *LOOP-WATCH* there, checking every INTERVAL
seconds and watching FD for pending input while idle. Unless CONFIGURE
is NIL, set (:debug (:stall-ms THRESHOLD-MS)) first. BODY runs between
NOTE-LOOP-BUSY and NOTE-LOOP-IDLE; the watchdog keeps running AFTER
seconds more. Return the report text and BODY's values as a list, or
:UNDEFINED when the watchdog is missing. An error on the stand-in
thread returns (:ERROR TEXT) as the values."
  (unless (fboundp 'start-stall-watchdog)
    (return-from stall-test-run (values :undefined nil)))
  (when configure
    (configure (list :debug (list :stall-ms threshold-ms))))
  (let* ((log (make-string-output-stream))
         (values nil)
         (main (sb-thread:make-thread
                (lambda ()
                  (handler-case
                      (let* ((watch (apply 'start-stall-watchdog
                                           :stream log :interval interval
                                           (and fd (list :fd fd))))
                             (*loop-watch* watch))
                        (unwind-protect
                             (progn
                               (funcall 'note-loop-busy)
                               (setf values (multiple-value-list (funcall body)))
                               (funcall 'note-loop-idle)
                               (sleep after))
                          (funcall 'stop-stall-watchdog watch)))
                    (error (e)
                      (setf values (list :error (princ-to-string e))))))
                :name "stall-test-main")))
    (sb-thread:join-thread main :timeout 20 :default nil)
    (values (get-output-stream-string log) values)))

(defun stall-test-lines (text)
  "TEXT's non-empty lines."
  (remove "" (uiop:split-string (if (stringp text) text "")
                                :separator '(#\Newline))
          :test #'string=))

(defun stall-test-count (text pattern)
  "Number of TEXT's lines matching the regex PATTERN."
  (count-if (lambda (line) (cl-ppcre:scan pattern line))
            (stall-test-lines text)))

(defun stall-test-duration-ms (text)
  "The duration in the report's end line, or NIL."
  (some (lambda (line)
          (cl-ppcre:register-groups-bind (ms)
              ("\\[stall\\]: main loop busy for (\\d+) ms" line)
            (parse-integer ms)))
        (stall-test-lines text)))

(defun stall-test-mentions-p (text name)
  "True when a backtrace line of TEXT mentions NAME, case ignored."
  (some (lambda (line)
          (and (cl-ppcre:scan "^; Rhizome \\[stall\\]:\\s+\\d+: " line)
               (search name line :test #'char-equal)))
        (stall-test-lines text)))

(defun stall-test-one-report-p (text)
  "True when TEXT holds exactly one start line and one end line."
  (and (= 1 (stall-test-count text "\\[stall\\]: main loop busy since"))
       (= 1 (stall-test-count text "\\[stall\\]: main loop busy for"))))

(defun stall-test-pipe (function)
  "Call FUNCTION with the read and write fds of a fresh pipe; close both
on exit."
  (multiple-value-bind (read-fd write-fd) (sb-posix:pipe)
    (unwind-protect (funcall function read-fd write-fd)
      (ignore-errors (sb-posix:close read-fd))
      (ignore-errors (sb-posix:close write-fd)))))

(defun stall-test-write-octets (fd octets)
  "Write the list OCTETS to FD."
  (let ((buffer (make-array (length octets) :element-type '(unsigned-byte 8)
                                            :initial-contents octets)))
    (sb-sys:with-pinned-objects (buffer)
      (sb-posix:write fd (sb-sys:vector-sap buffer) (length octets)))))

(defun stall-test-later (seconds function)
  "Call FUNCTION on a new thread after SECONDS, ignoring its errors: the
case that started it may already have closed what it writes to."
  (sb-thread:make-thread (lambda ()
                           (sleep seconds)
                           (ignore-errors (funcall function)))
                         :name "stall-test-feeder"))

(defun stall-test-socket-path ()
  "A fresh Unix socket path for a stand-in compositor."
  (format nil "~A/rhizome-stall-~D-~D"
          (string-right-trim "/" (or (uiop:getenv "XDG_RUNTIME_DIR")
                                     (uiop:getenv "TMPDIR")
                                     "/tmp"))
          (sb-posix:getpid) (random 1000000)))

(defun stall-test-compositor (function)
  "Listen on a fresh Unix socket, connect a wayflan display to it, and
call FUNCTION with the display and the accepted server-side socket.
Close everything on exit."
  (let ((path (stall-test-socket-path))
        (server (make-instance 'sb-bsd-sockets:local-socket :type :stream))
        (display nil)
        (peer nil))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind server path)
           (sb-bsd-sockets:socket-listen server 1)
           (setf display (wl:wl-display-connect (pathname path))
                 peer (sb-bsd-sockets:socket-accept server))
           (funcall function display peer))
      (ignore-errors (sb-bsd-sockets:socket-close server))
      (when peer (ignore-errors (sb-bsd-sockets:socket-close peer)))
      (when display (ignore-errors (wl:wl-display-disconnect display)))
      (ignore-errors (delete-file path)))))

(defun stall-test-elapsed (function)
  "Call FUNCTION; return a list of its value and the real time it took,
in seconds."
  (let* ((start (get-internal-real-time))
         (value (funcall function)))
    (list value (/ (- (get-internal-real-time) start)
                   (float internal-time-units-per-second)))))

(defun stall-test-blocking-read (read-fd)
  "Read up to 4 octets from READ-FD with a blocking read(2). Return the
count, the errno, and the first three octets read, as a list."
  (let ((buffer (make-array 4 :element-type '(unsigned-byte 8)
                              :initial-element 0)))
    (sb-sys:with-pinned-objects (buffer)
      (multiple-value-bind (n errno)
          (sb-unix:unix-read read-fd (sb-sys:vector-sap buffer) 4)
        (list n errno (coerce (subseq buffer 0 3) 'list))))))

(defun stall-test-callback-done (peer id)
  "Send wl_callback.done(7) for object ID on PEER: the object ID, size
12 and opcode 0, then the argument."
  (sb-bsd-sockets:socket-send
   peer (make-array 12 :element-type '(unsigned-byte 8)
                       :initial-contents
                       (list (ldb (byte 8 0) id) (ldb (byte 8 8) id) 0 0
                             0 0 12 0 7 0 0 0))
   12))

(defun stall-test-display-fd (display)
  "DISPLAY's compositor socket fd, read as WAIT-FOR-DISPLAY-INPUT reads it."
  (slot-value (xyz.shunter.wayflan.client::%wl-display-socket display)
              'xyz.shunter.wayflan.wire::%fd))

(defun stall-test-mini-loop (display seconds)
  "Run RUN's loop shape on DISPLAY for SECONDS: mark the pass busy,
dispatch the events waiting, then wait through LOOP-IDLE-WAIT. Return
the number of events dispatched."
  (let ((end (+ (get-internal-real-time)
                (round (* seconds internal-time-units-per-second))))
        (events 0))
    (loop while (< (get-internal-real-time) end)
          do (funcall 'note-loop-busy)
             (when (wl:wl-display-listen display)
               (incf events (wl:wl-display-dispatch-event display)))
             (funcall 'loop-idle-wait display 0.05))
    events))

(defun stall-test-idle-blocker (seconds)
  "Block the calling thread for SECONDS, as an interruption run on the
main thread inside its idle wait does. Return :BLOCKED."
  (sleep seconds)
  :blocked)

(defun stall-test-main-thread ()
  "The running stand-in main thread, or NIL."
  (find "stall-test-main" (sb-thread:list-all-threads)
        :key #'sb-thread:thread-name :test #'equal))

(defun stall-test-block-main (seconds &optional interruptible)
  "Interrupt the stand-in main thread to run STALL-TEST-IDLE-BLOCKER for
SECONDS. An interruption runs with interrupts disabled; with
INTERRUPTIBLE true it enables them, as a debugger or REPL request does."
  (let ((main (stall-test-main-thread)))
    (when main
      (sb-thread:interrupt-thread
       main (if interruptible
                (lambda ()
                  (sb-sys:with-interrupts (stall-test-idle-blocker seconds)))
                (lambda () (stall-test-idle-blocker seconds)))))))

(defun stall-test-decompress-threads (function)
  "Call FUNCTION with the debug-info caches emptied and SB-C::DECOMPRESS
recording the name of each thread that calls it. Return FUNCTION's
first value and the list of names."
  (let ((names '())
        (lock (sb-thread:make-mutex :name "stall-test-decompress")))
    (sb-int:encapsulate 'sb-c::decompress 'stall-test
                        (lambda (decompress vector)
                          (sb-thread:with-mutex (lock)
                            (push (sb-thread:thread-name sb-thread:*current-thread*)
                                  names))
                          (funcall decompress vector)))
    (unwind-protect
         (progn
           (setf sb-di::*uncompacted-fun-maps* nil
                 sb-di::*compiled-debug-funs* nil)
           (let ((value (funcall function)))
             (values value (remove-duplicates names :test #'equal))))
      (sb-int:unencapsulate 'sb-c::decompress 'stall-test))))

(defun stall-test-start-and-end-times (text)
  "The start time in TEXT's start line and the one in its end line."
  (values (cl-ppcre:register-groups-bind (time)
              ("busy since (\\S+), over" text)
            time)
          (cl-ppcre:register-groups-bind (time)
              ("busy for \\d+ ms since (\\S+)" text)
            time)))

(defun stall-test-stop-process (seconds)
  "Stop this whole process with SIGSTOP and have a child shell continue
it after SECONDS."
  (uiop:launch-program
   (list "sh" "-c"
         (format nil "kill -STOP ~D; sleep ~,2F; kill -CONT ~D"
                 (sb-posix:getpid) seconds (sb-posix:getpid)))))

(defun stall-test-with-config (config function)
  "Call FUNCTION with *CONFIG* set to CONFIG; restore it on exit."
  (let ((saved *config*))
    (setf *config* config)
    (unwind-protect (funcall function)
      (setf *config* saved))))

(defun stall-test-idle-stall (interruptible)
  "Run the loop shape on a stand-in compositor, block its main thread in
the idle wait for 800 ms by interruption (INTERRUPTIBLE as for
STALL-TEST-BLOCK-MAIN), and send an event 100 ms into the block.
Return the report text, the loop's values, and the events dispatched."
  (stall-test-compositor
   (lambda (display peer)
     (let* ((callback (wl:wl-display.sync display))
            (id (wl:wl-proxy-id callback))
            (events '()))
       (push (lambda (event &rest args) (push (cons event args) events))
             (wl:wl-proxy-hooks callback))
       (stall-test-later 0.3 (lambda () (stall-test-block-main 0.8 interruptible)))
       (stall-test-later 0.4 (lambda () (stall-test-callback-done peer id)))
       (multiple-value-bind (text values)
           (stall-test-run (lambda () (stall-test-mini-loop display 1.6))
                           :fd (stall-test-display-fd display))
         (values text values events))))))

(defun stall-test-called-by-run-p (name)
  "True when the compiled RUN calls the function NAME."
  (member 'run (mapcar #'car (sb-introspect:who-calls name))))

(defun run-stall-watchdog-tests (check)
  "Run every case, calling CHECK with a case name, a true value for a
pass, and a detail string. A case that signals fails under its name."
  (flet ((run-case (name function)
           (handler-case (funcall function)
             (error (e)
               (funcall check name nil (format nil "signalled: ~A" e))))))

    ;; --- a stall inside the busy span: one report, backtrace, duration ---
    (run-case
     "a busy stall"
     (lambda ()
       (multiple-value-bind (text values)
           (stall-test-run (lambda () (stall-test-stalled-function 0.5)))
         (funcall check "a stall over the threshold logs one start line and one end line"
                  (stall-test-one-report-p text) (format nil "log: ~S" text))
         (funcall check "the start line gives the stall's start time"
                  (and (stringp text)
                       (cl-ppcre:scan "\\[stall\\]: main loop busy since \\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\d\\.\\d{3}Z, over 100 ms"
                                      text))
                  (format nil "log: ~S" text))
         (funcall check "the start and end lines give the same start time"
                  (and (stringp text)
                       (multiple-value-bind (start end)
                           (stall-test-start-and-end-times text)
                         (and start (equal start end))))
                  (format nil "log: ~S" text))
         (funcall check "the backtrace names the stalled function"
                  (stall-test-mentions-p text "stall-test-stalled-function")
                  (format nil "log: ~S" text))
         (funcall check "the end line gives the stall's duration"
                  (let ((ms (stall-test-duration-ms text)))
                    (and ms (<= 480 ms 900)))
                  (format nil "log: ~S" text))
         (funcall check "the stalled function completes"
                  (equal values '(:done)) (format nil "values: ~S" values)))))

    ;; --- the backtrace capture decompresses no debug info on the stalled thread ---
    (run-case
     "capture without decompression"
     (lambda ()
       (multiple-value-bind (text names)
           (stall-test-decompress-threads
            (lambda ()
              (stall-test-run (lambda () (sleep 0.5) :slept))))
         (funcall check "a stall's backtrace is reported with debug-info caches empty"
                  (stall-test-mentions-p text "sleep")
                  (format nil "log: ~S" text))
         (funcall check "the stalled thread never decompresses debug info for its backtrace"
                  (not (member "stall-test-main" names :test #'equal))
                  (format nil "decompressing threads: ~S" names))
         (funcall check "the watchdog thread decompresses the debug info it needs"
                  (member "rhizome-stall-watchdog" names :test #'equal)
                  (format nil "decompressing threads: ~S" names)))))

    ;; --- an idle wait longer than the threshold is no stall ---
    (run-case
     "an idle wait"
     (lambda ()
       (stall-test-compositor
        (lambda (display peer)
          (declare (ignore peer))
          (multiple-value-bind (text values)
              (stall-test-run (lambda ()
                                (stall-test-spin 0.01)
                                (funcall 'loop-idle-wait display 0.4)))
            (funcall check "an idle wait of 400 ms logs nothing"
                     (equal text "") (format nil "log: ~S" text))
            (funcall check "the idle wait times out with NIL"
                     (equal values '(nil)) (format nil "values: ~S" values)))))))

    ;; --- a normal loop logs nothing ---
    (run-case
     "a normal loop"
     (lambda ()
       (stall-test-compositor
        (lambda (display peer)
          (declare (ignore peer))
          (let ((text (stall-test-run
                       (lambda () (stall-test-mini-loop display 0.6))
                       :fd (stall-test-display-fd display))))
            (funcall check "a loop of short busy spans and idle waits logs nothing"
                     (equal text "") (format nil "log: ~S" text)))))
       (let ((text (stall-test-run
                    (lambda ()
                      (loop repeat 50
                            do (funcall 'note-loop-busy)
                               (stall-test-spin 0.01))))))
         (funcall check "back-to-back short busy spans log nothing"
                  (equal text "") (format nil "log: ~S" text)))))

    ;; --- a stall in the idle wait with input pending ---
    (run-case
     "an idle-wait stall"
     (lambda ()
       (dolist (interruptible '(t nil))
         (multiple-value-bind (text values events)
             (stall-test-idle-stall interruptible)
           (let ((kind (if interruptible
                           "an interruptible block"
                           "a block with interrupts disabled")))
             (funcall check (format nil "~A in the idle wait with input pending logs one start line" kind)
                      (= 1 (stall-test-count
                            text "\\[stall\\]: main loop not reading pending input since \\S+, over 100 ms"))
                      (format nil "log: ~S" text))
             (if interruptible
                 (funcall check "the idle-wait stall's backtrace names the blocking function"
                          (stall-test-mentions-p text "stall-test-idle-blocker")
                          (format nil "log: ~S" text))
                 (funcall check "the idle-wait stall with interrupts disabled says why it has no backtrace"
                          (= 1 (stall-test-count text "\\[stall\\]: backtrace unavailable: no reply in 250 ms, the main thread has interrupts disabled$"))
                          (format nil "log: ~S" text)))
             (funcall check (format nil "~A ends with a line giving how long input waited" kind)
                      (some (lambda (line)
                              (cl-ppcre:register-groups-bind ((#'parse-integer ms))
                                  ("\\[stall\\]: main loop read pending input after (\\d+) ms since" line)
                                (<= 500 ms 1000)))
                            (stall-test-lines text))
                      (format nil "log: ~S" text))
             (funcall check (format nil "~A in the idle wait logs no busy stall" kind)
                      (zerop (stall-test-count text "main loop busy"))
                      (format nil "log: ~S" text))
             (funcall check (format nil "the loop reads the pending event once ~A ends" kind)
                      (and (equal values '(1)) (equal events '((:done 7))))
                      (format nil "values: ~S events: ~S" values events)))))))

    (run-case
     "an idle block without input"
     (lambda ()
       (stall-test-compositor
        (lambda (display peer)
          (declare (ignore peer))
          (stall-test-later 0.3 (lambda () (stall-test-block-main 0.6)))
          (let ((text (stall-test-run (lambda () (stall-test-mini-loop display 1.2))
                                      :fd (stall-test-display-fd display))))
            (funcall check "a main thread blocked in its idle wait with no input pending logs nothing"
                     (equal text "") (format nil "log: ~S" text)))))))

    ;; --- the watchdog's own late wake ---
    (run-case
     "a late watchdog wake"
     (lambda ()
       (let ((text (stall-test-run (lambda ()
                                     (funcall 'note-loop-idle)
                                     (stall-test-stop-process 0.5)
                                     (sleep 1.2))
                                   :after 0.1)))
         (funcall check "a watchdog wake delayed past the threshold logs one line with the delay"
                  (and (= 1 (length (stall-test-lines text)))
                       (cl-ppcre:register-groups-bind ((#'parse-integer ms))
                           ("\\[stall\\]: watchdog woke (\\d+) ms late at \\S+" text)
                         (<= 300 ms 1000)))
                  (format nil "log: ~S" text)))))

    ;; --- a disabled or malformed threshold ---
    (run-case
     "a disabled threshold"
     (lambda ()
       (let ((text (stall-test-run (lambda () (stall-test-stalled-function 0.3))
                                   :threshold-ms nil)))
         (funcall check "(:debug (:stall-ms nil)) logs nothing for a stall"
                  (equal text "") (format nil "log: ~S" text)))))

    (run-case
     "a malformed threshold"
     (lambda ()
       (dolist (debug '(t (:stall-ms "500")))
         (let ((text (stall-test-with-config
                      (list* :debug debug *config*)
                      (lambda ()
                        (stall-test-run (lambda () (stall-test-stalled-function 0.4))
                                        :configure nil)))))
           (funcall check (format nil "(:debug ~S) logs one line and no stall report" debug)
                    (and (= 1 (length (stall-test-lines text)))
                         (cl-ppcre:scan "\\[stall\\]: ignoring \\(:debug " text))
                    (format nil "log: ~S" text))))))

    ;; --- the backtrace interrupt leaves blocking calls intact ---
    (run-case
     "a blocking read"
     (lambda ()
       (stall-test-pipe
        (lambda (read-fd write-fd)
          (stall-test-later 0.4 (lambda () (stall-test-write-octets write-fd '(7 8 9))))
          (multiple-value-bind (text values)
              (stall-test-run (lambda () (stall-test-blocking-read read-fd)))
            (funcall check "a stall in a blocking read is reported with the read in its backtrace"
                     (and (stall-test-one-report-p text)
                          (stall-test-mentions-p text "unix-read"))
                     (format nil "log: ~S" text))
            (funcall check "the interrupted read completes with the octets written"
                     (equal values '((3 0 (7 8 9)))) (format nil "values: ~S" values)))))))

    (run-case
     "a blocking poll"
     (lambda ()
       (stall-test-pipe
        (lambda (read-fd write-fd)
          (stall-test-later 0.4 (lambda () (stall-test-write-octets write-fd '(1))))
          (multiple-value-bind (text values)
              (stall-test-run
               (lambda ()
                 (stall-test-elapsed (lambda () (wait-for-fd-input read-fd 3)))))
            (funcall check "a stall in poll is reported with poll in its backtrace"
                     (and (stall-test-one-report-p text)
                          (stall-test-mentions-p text "poll"))
                     (format nil "log: ~S" text))
            (funcall check "the interrupted poll returns true when its fd becomes readable"
                     (destructuring-bind (&optional value elapsed) (first values)
                       (and (eq value t) elapsed (< 0.35 elapsed 1.0)))
                     (format nil "values: ~S" values)))))))

    (run-case
     "a sleep"
     (lambda ()
       (multiple-value-bind (text values)
           (stall-test-run
            (lambda () (stall-test-elapsed (lambda () (sleep 0.5) :slept))))
         (funcall check "a stall in sleep is reported with sleep in its backtrace"
                  (and (stall-test-one-report-p text)
                       (stall-test-mentions-p text "sleep"))
                  (format nil "log: ~S" text))
         (funcall check "the interrupted sleep returns after its full time"
                  (destructuring-bind (&optional value elapsed) (first values)
                    (and (eq value :slept) elapsed (< 0.49 elapsed 0.8)))
                  (format nil "values: ~S" values)))))

    (run-case
     "a blocking Wayland read"
     (lambda ()
       (stall-test-compositor
        (lambda (display peer)
          (let* ((callback (wl:wl-display.sync display))
                 (id (wl:wl-proxy-id callback))
                 (events '()))
            (push (lambda (event &rest args) (push (cons event args) events))
                  (wl:wl-proxy-hooks callback))
            (stall-test-later 0.4 (lambda () (stall-test-callback-done peer id)))
            (multiple-value-bind (text values)
                (stall-test-run (lambda () (wl:wl-display-dispatch-event display)))
              (funcall check "a stall in a blocking Wayland read is reported with recvmsg in its backtrace"
                       (and (stall-test-one-report-p text)
                            (stall-test-mentions-p text "recvmsg"))
                       (format nil "log: ~S" text))
              (funcall check "the interrupted Wayland read dispatches the event sent"
                       (and (equal values '(1)) (equal events '((:done 7))))
                       (format nil "values: ~S events: ~S" values events))))))))

    ;; --- interrupts disabled: the backtrace waits 250 ms at most ---
    (run-case
     "interrupts disabled"
     (lambda ()
       (multiple-value-bind (text values)
           (stall-test-run (lambda ()
                             (sb-sys:without-interrupts
                               (stall-test-stalled-function 0.6))))
         (funcall check "a stall with interrupts disabled reports the backtrace unavailable after its wait"
                  (and (stall-test-one-report-p text)
                       (= 1 (stall-test-count text "\\[stall\\]: backtrace unavailable: no reply in 250 ms, the main thread has interrupts disabled$")))
                  (format nil "log: ~S" text))
         (funcall check "the stall with interrupts disabled completes"
                  (equal values '(:done)) (format nil "values: ~S" values)))))

    (run-case
     "a stall over before capture"
     (lambda ()
       (let ((text (stall-test-run (lambda ()
                                     (sb-sys:without-interrupts
                                       (stall-test-stalled-function 0.2)
                                       (funcall 'note-loop-idle))))))
         (funcall check "a stall that ends before its backtrace is taken says so"
                  (and (stall-test-one-report-p text)
                       (= 1 (stall-test-count text "\\[stall\\]: backtrace not taken: the stall ended first"))
                       (zerop (stall-test-count text "no reply")))
                  (format nil "log: ~S" text)))))

    ;; --- a stall no check caught over the threshold: one line ---
    (run-case
     "a stall between checks"
     (lambda ()
       (let ((log (make-string-output-stream)))
         (configure (list :debug (list :stall-ms *stall-test-threshold-ms*)))
         (let* ((watch (funcall 'start-stall-watchdog :stream log :interval 30))
                (*loop-watch* watch))
           (unwind-protect
                (progn
                  (funcall 'stall-watchdog-check watch)
                  (funcall 'note-loop-busy)
                  (stall-test-stalled-function 0.3)
                  (funcall 'note-loop-idle)
                  (funcall 'stall-watchdog-check watch)
                  (funcall 'stall-watchdog-check watch))
             (funcall 'stop-stall-watchdog watch)))
         (let ((text (get-output-stream-string log)))
           (funcall check "a stall that ended between checks logs one line with its duration"
                    (and (= 1 (length (stall-test-lines text)))
                         (cl-ppcre:scan "\\[stall\\]: main loop busy for \\d+ ms since .*, over before a backtrace" text))
                    (format nil "log: ~S" text))))))

    ;; --- two watched loops keep their own watches ---
    (run-case
     "two watched loops"
     (lambda ()
       (let* ((stalled nil)
              (quiet nil)
              (first-loop (sb-thread:make-thread
                           (lambda ()
                             (setf stalled
                                   (stall-test-run
                                    (lambda () (stall-test-stalled-function 0.4)))))))
              (second-loop (progn
                             (sleep 0.05)
                             (sb-thread:make-thread
                              (lambda ()
                                (setf quiet
                                      (stall-test-run (lambda ()
                                                        (funcall 'note-loop-idle)
                                                        (sleep 0.6)))))))))
         (sb-thread:join-thread first-loop :default nil :timeout 20)
         (sb-thread:join-thread second-loop :default nil :timeout 20)
         (funcall check "a second watched loop leaves the first loop's watchdog running"
                  (stall-test-one-report-p stalled) (format nil "log: ~S" stalled))
         (funcall check "the second loop's watchdog reports nothing of the first loop's stall"
                  (equal quiet "") (format nil "log: ~S" quiet)))))

    ;; --- a watchdog that cannot start leaves the loop running ---
    (run-case
     "a failed start"
     (lambda ()
       (let ((log (make-string-output-stream)))
         (sb-int:encapsulate 'start-stall-watchdog 'stall-test
                             (lambda (start &rest args)
                               (declare (ignore start args))
                               (error "stall-test start failure")))
         (unwind-protect
              (let ((watch (funcall 'try-start-stall-watchdog :stream log)))
                (let ((text (get-output-stream-string log)))
                  (funcall check "a watchdog that fails to start returns NIL and logs one line"
                           (and (null watch)
                                (= 1 (length (stall-test-lines text)))
                                (cl-ppcre:scan "\\[stall\\]: watchdog not started: stall-test start failure" text))
                           (format nil "watch: ~S log: ~S" watch text))))
           (sb-int:unencapsulate 'start-stall-watchdog 'stall-test)))))

    ;; --- RUN marks the loop and waits through the marked idle wait ---
    (dolist (name '(try-start-stall-watchdog stop-stall-watchdog
                    note-loop-busy loop-idle-wait))
      (funcall check (format nil "run calls ~(~A~)" name)
               (stall-test-called-by-run-p name)
               "not among run's callees"))
    (funcall check "run waits only through loop-idle-wait"
             (not (stall-test-called-by-run-p 'wait-for-display-input))
             "run calls wait-for-display-input directly")))

(let ((pass 0) (fail 0))
  (run-stall-watchdog-tests
   (lambda (name ok &optional detail)
     (if ok
         (progn (incf pass) (format t "~&PASS: ~A~%" name))
         (progn (incf fail)
                (format t "~&FAIL: ~A~@[ (~A)~]~%" name detail)))))
  (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
  (uiop:quit (if (zerop fail) 0 1)))
