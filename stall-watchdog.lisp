;;; Main-loop stall watchdog
;;;
;;; River delivers key events to clients only while the window manager
;;; is idle, so a main-loop stall holds a key release and the client's
;;; key repeat runs on for the stall's length. The main loop marks each
;;; busy span (NOTE-LOOP-BUSY at the top of a pass, NOTE-LOOP-IDLE
;;; before it waits). A watchdog thread reports a busy span longer than
;;; (:debug :stall-ms), and an idle span whose compositor socket has had
;;; input pending that long, with the main thread's backtrace and, when
;;; it ends, its length. It also reports its own wake when it comes that
;;; late, since a pause of the whole process stops every thread. An idle
;;; wait with no input pending is never a stall.

(in-package #:rhizome)

(defparameter *stall-threshold-default-ms* 500
  "Stall threshold in milliseconds when (:debug :stall-ms) is unset.")

(defparameter *stall-backtrace-frames* 30
  "Most frames taken from the main thread's stack for a stall report.")

(defparameter *stall-backtrace-wait* 0.25
  "Seconds the watchdog waits for the main thread's backtrace before
reporting it unavailable.")

(defparameter *stall-frame-text-limit* 160
  "Most characters printed for one backtrace frame.")

(defstruct (loop-watch (:constructor %make-loop-watch (thread stream interval fd)))
  "Span state shared by the main loop, its backtrace interrupt, and the
stall watchdog. The main thread writes BUSY-SINCE, SPAN, LAST-STALL,
and IDLE-WOKE. The backtrace interrupt, run on the main thread, writes
PCS, PC-COUNT, PC-EPOCH, and CAPTURED-SPAN. STOP-STALL-WATCHDOG writes
STOPPED. START-STALL-WATCHDOG, then the watchdog thread, write the
rest. Each slot is one word, written whole, so no lock is needed."
  (thread nil)
  (stream nil)
  (interval 0.1)
  ;; Compositor socket fd watched for pending input while idle, or NIL.
  (fd nil)
  ;; Internal real time the current busy span started, or NIL while idle.
  (busy-since nil)
  ;; Count of busy and idle spans started; each span has its own number.
  (span 0 :type fixnum)
  ;; Threshold in internal time units, or NIL when disabled.
  (limit nil)
  ;; (SPAN START END) of the latest busy span over LIMIT.
  (last-stall nil)
  ;; The idle span reported as stalled, and the internal real time the
  ;; main thread left it.
  (idle-flagged -1 :type fixnum)
  (idle-woke nil)
  ;; Return addresses from the latest backtrace interrupt: PC-COUNT of
  ;; them in PCS, the GC epoch then, and the span they belong to.
  (pcs (make-array *stall-backtrace-frames* :element-type 'sb-ext:word
                                            :initial-element 0)
   :type (simple-array sb-ext:word (*)))
  (pc-count 0 :type fixnum)
  (pc-epoch nil)
  (captured-span -1 :type fixnum)
  ;; Watchdog thread only: the reported stall's span, kind (:BUSY or
  ;; :IDLE), start time and its text; the span whose end was reported;
  ;; the idle span seen with input pending and since when; the
  ;; malformed setting last logged.
  (reported-span -1 :type fixnum)
  (reported-kind nil)
  (reported-since 0 :type fixnum)
  (reported-start "")
  (ended-span -1 :type fixnum)
  (pending-span -1 :type fixnum)
  (pending-since 0 :type fixnum)
  (warned-setting '%none)
  (stopped nil)
  (wakeup (sb-thread:make-semaphore :name "rhizome-stall-watchdog"))
  (watcher nil))

(defvar *loop-watch* nil
  "The LOOP-WATCH of the main loop running in this thread, or NIL. RUN
binds it around its loop; the main-loop markers do nothing while it
is NIL.")

(defun utc-timestamp (seconds microseconds)
  "Return the Unix time SECONDS plus MICROSECONDS as an ISO-8601 UTC
string with milliseconds, such as 2026-11-22T23:35:01.123Z."
  (multiple-value-bind (s m h day month year)
      (decode-universal-time
       (+ seconds (encode-universal-time 0 0 0 1 1 1970 0)) 0)
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D.~3,'0DZ"
            year month day h m s (floor microseconds 1000))))

(defun internal-time-timestamp (ticks)
  "Return the wall-clock time of the internal real time TICKS as a
UTC-TIMESTAMP string."
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (let ((ago (round (* (- (get-internal-real-time) ticks) 1000000)
                      internal-time-units-per-second)))
      (multiple-value-call #'utc-timestamp
        (floor (- (+ (* seconds 1000000) microseconds) ago) 1000000)))))

(defun stall-threshold-ms ()
  "Return the stall threshold in milliseconds from (:debug :stall-ms),
default *STALL-THRESHOLD-DEFAULT-MS*, or NIL when it is NIL or zero
(reporting off). When the (:debug ...) group is not a plist, or
:stall-ms is neither NIL nor a non-negative number, return NIL and the
group as a second value."
  (let ((group (handler-case (config-get '(:debug))
                 (error () '%unreadable))))
    (cond ((null group) *stall-threshold-default-ms*)
          ((not (and (listp group)
                     (handler-case (evenp (length group))
                       (error () nil))))
           (values nil group))
          (t
           (let ((ms (getf group :stall-ms '%missing)))
             (cond ((eq ms '%missing) *stall-threshold-default-ms*)
                   ((or (null ms) (eql ms 0)) nil)
                   ((and (realp ms) (plusp ms)) ms)
                   (t (values nil group))))))))

(defun update-stall-limit (watch)
  "Set WATCH's threshold from the configuration. Return the threshold in
milliseconds, or NIL when disabled. Log a malformed (:debug ...) group
once, until it changes."
  (multiple-value-bind (ms malformed) (stall-threshold-ms)
    (cond ((null malformed)
           (setf (loop-watch-warned-setting watch) '%none))
          ((not (equal malformed (loop-watch-warned-setting watch)))
           (setf (loop-watch-warned-setting watch) malformed)
           (stall-log watch "ignoring (:debug ~S): :stall-ms takes NIL or a number of milliseconds; stall reports are off"
                      malformed)))
    (setf (loop-watch-limit watch)
          (and ms (max 1 (round (* ms internal-time-units-per-second) 1000))))
    ms))

;;; --- Main-loop markers --

(defun end-busy-span (watch now)
  "Record WATCH's current busy span as LAST-STALL when it ran longer
than the threshold by NOW. Allocate only then."
  (let ((since (loop-watch-busy-since watch))
        (limit (loop-watch-limit watch)))
    (when (and since limit (> (- now since) limit))
      (setf (loop-watch-last-stall watch)
            (list (loop-watch-span watch) since now)))))

(defun note-loop-busy ()
  "Start a busy span of the main loop, ending the previous busy or idle
span. Call at the top of each loop pass, on the main thread."
  (let ((watch *loop-watch*))
    (when watch
      (let ((now (get-internal-real-time))
            (span (loop-watch-span watch)))
        (if (loop-watch-busy-since watch)
            (end-busy-span watch now)
            (when (= span (loop-watch-idle-flagged watch))
              (setf (loop-watch-idle-woke watch) now)))
        (setf (loop-watch-busy-since watch) nil)
        (sb-thread:barrier (:write))
        (setf (loop-watch-span watch) (1+ span))
        (sb-thread:barrier (:write))
        (setf (loop-watch-busy-since watch) now)))))

(defun note-loop-idle ()
  "End the main loop's busy span and start an idle span. Call on the
main thread just before it waits for input; a call while idle does
nothing."
  (let ((watch *loop-watch*))
    (when (and watch (loop-watch-busy-since watch))
      (end-busy-span watch (get-internal-real-time))
      (setf (loop-watch-busy-since watch) nil)
      (sb-thread:barrier (:write))
      (setf (loop-watch-span watch) (1+ (loop-watch-span watch))))))

(defun loop-span-state (watch)
  "Return WATCH's current span number, the time it went busy or NIL
while idle, and whether the span stayed the same while both were read."
  (let ((span (loop-watch-span watch)))
    (sb-thread:barrier (:read))
    (let ((since (loop-watch-busy-since watch)))
      (sb-thread:barrier (:read))
      (values span since (= span (loop-watch-span watch))))))

;;; --- Backtrace capture --

(defun walk-interrupted-stack (pcs)
  "Store in PCS the interrupted program counter, then the return address
of each frame on the frame-pointer chain of the latest interrupt
context, up to the length of PCS. Return the count stored, 0 outside
an interrupt. Read only the context and this thread's control stack.
A function whose callee keeps no frame of its own (an assembler
routine, or C code built without frame pointers) is off the chain
while that callee runs."
  (declare (type (simple-array sb-ext:word (*)) pcs)
           (optimize (speed 1) (safety 0) (debug 0)))
  (let ((index sb-kernel:*free-interrupt-context-index*))
    (declare (type fixnum index))
    (if (not (plusp index))
        0
        (let* ((context (sb-di::nth-interrupt-context (1- index)))
               (low (sb-sys:sap-int (sb-vm::current-sp)))
               (high (sb-kernel:get-lisp-obj-address sb-vm:*control-stack-end*))
               (fp (sb-vm:context-register context sb-vm::cfp-offset))
               (n 1))
          (declare (type sb-ext:word low high fp) (type fixnum n))
          (setf (aref pcs 0) (sb-sys:sap-int (sb-vm:context-pc context)))
          (loop while (and (< n (length pcs))
                           (<= low fp)
                           (< (+ fp 16) high)
                           (zerop (logand fp 7)))
                do (let ((ocfp (sb-sys:sap-ref-word (sb-sys:int-sap fp) 0))
                         (ra (sb-sys:sap-ref-word (sb-sys:int-sap fp) 8)))
                     (declare (type sb-ext:word ocfp ra))
                     (when (or (< ra 4096) (and (<= low ra) (< ra high)))
                       (return))
                     (setf (aref pcs n) ra
                           n (1+ n))
                     (when (<= ocfp fp)
                       (return))
                     (setf fp ocfp)))
          n))))

;; Runs on the main thread through INTERRUPT-THREAD (SIGURG), at any
;; point outside WITHOUT-INTERRUPTS, including inside malloc or a
;; foreign call. Constraints:
;; - No foreign call that can take a lock or allocate, and no debug-info
;;   lookup: naming a frame can decompress debug info, which calls
;;   malloc and deadlocks when the interrupt lands inside malloc. The
;;   handler reads only the interrupt context and the frame-pointer
;;   chain, and writes raw return addresses into the preallocated PCS
;;   vector; the watchdog thread names them.
;; - No I/O and no Lisp lock; nothing unwinds or signals past this
;;   function: HANDLER-CASE keeps any error inside it.
;; - A blocking call resumes: SIGURG is installed with SA_RESTART and
;;   errno is saved, so read, recvmsg, and sendmsg restart; poll and
;;   nanosleep, which the kernel never restarts, are retried by SBCL's
;;   wrappers with the time left. A raw foreign poll returns EINTR, as
;;   it already does on every GC stop signal.
;; - Inside WITHOUT-INTERRUPTS the interrupt is deferred: the watchdog
;;   waits only *STALL-BACKTRACE-WAIT*, and a late run records nothing
;;   unless SPAN is still the current span of the same kind.
(defun capture-stall-pcs (watch span busy-p)
  "Store the main thread's return addresses in WATCH, then set its
CAPTURED-SPAN to SPAN, when SPAN is still the current span and is busy
when BUSY-P is true, idle otherwise. Run only through INTERRUPT-THREAD."
  (when (and (= (loop-watch-span watch) span)
             (if busy-p
                 (loop-watch-busy-since watch)
                 (null (loop-watch-busy-since watch))))
    (let ((count (handler-case (walk-interrupted-stack (loop-watch-pcs watch))
                   (serious-condition () 0))))
      (setf (loop-watch-pc-count watch) count
            (loop-watch-pc-epoch watch) sb-kernel::*gc-epoch*)
      (sb-thread:barrier (:write))
      (setf (loop-watch-captured-span watch) span))))

(defun request-stall-backtrace (watch span busy-p)
  "Interrupt WATCH's thread to capture its return addresses for SPAN, a
busy span when BUSY-P is true, and wait up to *STALL-BACKTRACE-WAIT*
seconds. Return the list of addresses with the GC epoch of the capture
as a second value; :ENDED when SPAN ended first; or NIL when nothing
arrived or the thread is gone."
  (handler-case
      (sb-thread:interrupt-thread
       (loop-watch-thread watch)
       (lambda () (capture-stall-pcs watch span busy-p)))
    (sb-thread:interrupt-thread-error ()
      (return-from request-stall-backtrace nil)))
  (let ((deadline (+ (get-internal-real-time)
                     (round (* *stall-backtrace-wait*
                               internal-time-units-per-second)))))
    (flet ((captured ()
             (sb-thread:barrier (:read))
             (when (= (loop-watch-captured-span watch) span)
               (sb-thread:barrier (:read))
               (let ((pcs (loop-watch-pcs watch)))
                 (return-from request-stall-backtrace
                   (values (loop for index below (loop-watch-pc-count watch)
                                 collect (aref pcs index))
                           (loop-watch-pc-epoch watch)))))))
      (loop
        (captured)
        (when (/= (loop-watch-span watch) span)
          (captured)
          (return :ended))
        (when (>= (get-internal-real-time) deadline)
          (return nil))
        (sleep 0.005)))))

(defun thread-interrupts-disabled-p (thread)
  "True when THREAD's own *INTERRUPTS-ENABLED* reads NIL, as inside
WITHOUT-INTERRUPTS or an interruption already running there."
  (multiple-value-bind (enabled readp)
      (sb-thread:symbol-value-in-thread 'sb-sys:*interrupts-enabled* thread nil)
    (and readp (not enabled))))

;;; --- Reporting (watchdog thread) --

(defun stall-log-stream ()
  "Return a line-buffered stream on standard output's file descriptor.
Separate from *STANDARD-OUTPUT*, whose buffer the stalled main thread
may be using."
  (sb-sys:make-fd-stream (sb-sys:fd-stream-fd sb-sys:*stdout*)
                         :output t :buffering :line
                         :external-format :utf-8
                         :name "rhizome stall log"))

(defun stall-log-to (stream control &rest args)
  "Write one [stall] line, CONTROL applied to ARGS, to STREAM."
  (format stream "~&; Rhizome [stall]: ~?~%" control args)
  (force-output stream))

(defun stall-log (watch control &rest args)
  "Write one [stall] line, CONTROL applied to ARGS, to WATCH's stream."
  (apply #'stall-log-to (loop-watch-stream watch) control args))

(defun stall-frame-text (name)
  "Return the frame NAME as one line of at most *STALL-FRAME-TEXT-LIMIT*
characters, symbols of RHIZOME unqualified."
  (let ((text (handler-case
                  (if (stringp name)
                      name
                      (let ((*package* (find-package '#:rhizome))
                            (*print-length* 8)
                            (*print-level* 4)
                            (*print-pretty* nil)
                            (*print-readably* nil))
                        (prin1-to-string name)))
                (error () "#<unprintable frame>"))))
    (if (> (length text) *stall-frame-text-limit*)
        (concatenate 'string (subseq text 0 (- *stall-frame-text-limit* 3)) "...")
        (substitute #\Space #\Newline text))))

(defun stall-pc-text (pc interrupted-p)
  "Return a line naming the code at PC: the Lisp function holding it,
else the foreign symbol, else the bare address. INTERRUPTED-P is true
for the interrupted program counter and false for a return address."
  (let ((code (sb-di::code-header-from-pc pc)))
    (if code
        (stall-frame-text
         (sb-di:debug-fun-name
          (sb-di::debug-fun-from-pc
           code (- pc (sb-sys:sap-int (sb-kernel:code-instructions code)))
           interrupted-p)))
        (let ((symbol (sb-sys:sap-foreign-symbol (sb-sys:int-sap pc))))
          (if symbol
              (format nil "foreign function: ~A" symbol)
              (format nil "foreign code at #x~X" pc))))))

(defun stall-pc-texts (pcs epoch)
  "Return a line for each address in PCS, captured in GC epoch EPOCH.
Name them on this thread; when a GC ran after the capture, code may
have moved, so give the bare addresses as unresolved."
  (let ((texts (loop for pc in pcs
                     for interrupted-p = t then nil
                     collect (handler-case (stall-pc-text pc interrupted-p)
                               (error (e)
                                 (format nil "#x~X (not resolved: ~A)" pc
                                         (type-of e)))))))
    (if (eq epoch sb-kernel::*gc-epoch*)
        texts
        (loop for pc in pcs
              collect (format nil "#x~X (not resolved: a GC ran after capture)"
                              pc)))))

(defun report-stall-start (watch kind span since threshold-ms)
  "Record SPAN as the reported stall of KIND (:BUSY, or :IDLE with input
pending) that began at SINCE, and log its start line, then the main
thread's backtrace or why there is none."
  (let ((start (internal-time-timestamp since)))
    (setf (loop-watch-reported-span watch) span
          (loop-watch-reported-kind watch) kind
          (loop-watch-reported-since watch) since
          (loop-watch-reported-start watch) start)
    (ecase kind
      (:busy
       (stall-log watch "main loop busy since ~A, over ~D ms"
                  start (round threshold-ms)))
      (:idle
       (stall-log watch "main loop not reading pending input since ~A, over ~D ms"
                  start (round threshold-ms))))
    (multiple-value-bind (pcs epoch)
        (request-stall-backtrace watch span (eq kind :busy))
      (cond ((eq pcs :ended)
             (stall-log watch "backtrace not taken: the stall ended first"))
            ((null pcs)
             (stall-log watch "backtrace unavailable: no reply in ~D ms~:[~;, the main thread has interrupts disabled~]"
                        (round (* *stall-backtrace-wait* 1000))
                        (thread-interrupts-disabled-p (loop-watch-thread watch))))
            (t
             (loop for text in (stall-pc-texts pcs epoch)
                   for index from 0
                   do (stall-log watch "~3D: ~A" index text)))))))

(defun report-stall-end (watch stall)
  "Log the end of the busy stall STALL, a (SPAN START END) list, with its
length. A stall whose start went unreported gets this one line only."
  (destructuring-bind (span start end) stall
    (let ((ms (round (* (- end start) 1000) internal-time-units-per-second)))
      (if (= span (loop-watch-reported-span watch))
          (stall-log watch "main loop busy for ~D ms since ~A"
                     ms (loop-watch-reported-start watch))
          (stall-log watch "main loop busy for ~D ms since ~A, over before a backtrace"
                     ms (internal-time-timestamp start))))))

(defun report-idle-stall-end (watch)
  "Log the end of the reported idle stall once the main loop has left
its span: how long input waited, from when a pass first saw it pending
to when the main thread woke."
  (let ((span (loop-watch-reported-span watch)))
    (when (and (eq (loop-watch-reported-kind watch) :idle)
               (/= span (loop-watch-span watch)))
      (sb-thread:barrier (:read))
      (let ((woke (or (loop-watch-idle-woke watch) (get-internal-real-time))))
        (setf (loop-watch-reported-kind watch) nil)
        (stall-log watch "main loop read pending input after ~D ms since ~A"
                   (round (* (- woke (loop-watch-reported-since watch)) 1000)
                          internal-time-units-per-second)
                   (loop-watch-reported-start watch))))))

(defun fd-input-pending-p (fd)
  "True when FD, when given, is readable or hung up now. Poll without
waiting and read nothing, so the main loop's own reads are unaffected."
  (and fd
       (handler-case (sb-unix:unix-simple-poll fd :input 0)
         (error () nil))))

(defun stall-watchdog-check (watch)
  "One watchdog pass over WATCH: report once a busy span past the
threshold, or an idle span whose socket has had input pending that
long; then report each stall that has ended since the last pass."
  (let ((threshold-ms (update-stall-limit watch))
        (limit (loop-watch-limit watch)))
    (when limit
      (multiple-value-bind (span since stable) (loop-span-state watch)
        (let ((now (get-internal-real-time))
              (fresh (/= span (loop-watch-reported-span watch))))
          (cond ((not stable))
                (since
                 (setf (loop-watch-pending-span watch) -1)
                 (when (and fresh (> (- now since) limit))
                   (report-stall-start watch :busy span since threshold-ms)))
                ((not (fd-input-pending-p (loop-watch-fd watch)))
                 (setf (loop-watch-pending-span watch) -1))
                ((/= span (loop-watch-pending-span watch))
                 (setf (loop-watch-pending-span watch) span
                       (loop-watch-pending-since watch) now))
                ((and fresh (> (- now (loop-watch-pending-since watch)) limit))
                 (setf (loop-watch-idle-woke watch) nil)
                 (sb-thread:barrier (:write))
                 (setf (loop-watch-idle-flagged watch) span)
                 (report-stall-start watch :idle span
                                     (loop-watch-pending-since watch)
                                     threshold-ms)))))))
  (let ((stall (loop-watch-last-stall watch)))
    (when (and stall (/= (first stall) (loop-watch-ended-span watch)))
      (setf (loop-watch-ended-span watch) (first stall))
      (report-stall-end watch stall)))
  (report-idle-stall-end watch))

(defun note-watchdog-delay (watch before)
  "Log one line when this wake, after a wait that began at BEFORE, came
later than WATCH's interval by more than its threshold. Every thread
stops during a stop-the-world pause or a stop signal, so only this
measure shows such a pause while the loop is idle."
  (let* ((now (get-internal-real-time))
         (late (- now before
                  (round (* (loop-watch-interval watch)
                            internal-time-units-per-second))))
         (limit (loop-watch-limit watch)))
    (when (and limit (> late limit))
      (stall-log watch "watchdog woke ~D ms late at ~A (process paused or starved)"
                 (round (* late 1000) internal-time-units-per-second)
                 (internal-time-timestamp now)))))

(defun stall-watchdog-loop (watch)
  "Run STALL-WATCHDOG-CHECK on WATCH every INTERVAL seconds until it is
stopped, first logging a wake late by more than the threshold. A failed
pass is logged and the loop goes on."
  (loop
    (let ((before (get-internal-real-time)))
      (sb-thread:wait-on-semaphore (loop-watch-wakeup watch)
                                   :timeout (loop-watch-interval watch))
      (when (loop-watch-stopped watch)
        (return))
      (handler-case
          (progn
            (note-watchdog-delay watch before)
            (stall-watchdog-check watch))
        (error (e)
          (ignore-errors (stall-log watch "watchdog pass failed: ~A" e)))))))

(defun start-stall-watchdog (&key (thread sb-thread:*current-thread*)
                                  (stream (stall-log-stream))
                                  (interval 0.1)
                                  fd)
  "Watch THREAD's main-loop spans, checking every INTERVAL seconds,
watching FD, the compositor socket, for input pending while idle, and
writing reports to STREAM. Return the new LOOP-WATCH; bind
*LOOP-WATCH* to it in THREAD for the markers to record spans."
  (let ((watch (%make-loop-watch thread stream interval fd)))
    (update-stall-limit watch)
    (setf (loop-watch-watcher watch)
          (sb-thread:make-thread #'stall-watchdog-loop
                                 :name "rhizome-stall-watchdog"
                                 :arguments (list watch)))
    watch))

(defun try-start-stall-watchdog (&rest arguments &key stream &allow-other-keys)
  "Call START-STALL-WATCHDOG with ARGUMENTS and return its LOOP-WATCH.
When it signals an error, log one line to STREAM, or standard output,
and return NIL: the main loop runs without a watchdog."
  (handler-case (apply #'start-stall-watchdog arguments)
    (error (e)
      (ignore-errors
       (stall-log-to (or stream *standard-output*) "watchdog not started: ~A" e))
      nil)))

(defun stop-stall-watchdog (watch)
  "Stop WATCH's watchdog thread and wait up to two seconds for it to
exit. Do nothing when WATCH is NIL."
  (when watch
    (setf (loop-watch-stopped watch) t)
    (sb-thread:signal-semaphore (loop-watch-wakeup watch))
    (let ((watcher (loop-watch-watcher watch)))
      (when (and watcher (not (eq watcher sb-thread:*current-thread*)))
        (sb-thread:join-thread watcher :default nil :timeout 2)))
    nil))
