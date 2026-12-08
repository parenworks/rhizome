;;; bar-adoption-build.lisp - a WM adopts a surviving bar only when the
;;; bar loaded the same rhizome build. Each bar records its own build
;;; in a per-pid file under XDG_RUNTIME_DIR, or under /tmp when that is
;;; unset or empty, and the WM that launches a bar records the build
;;; under the new pid at launch, so a successor adopts a bar that is
;;; still loading. When no surviving bar of this display has the WM's
;;; build, each one is stopped by pid, with one log line naming it and
;;; saying whether it has another build or none, and a fresh bar is
;;; launched. A bar belongs to this display when the bar's environment
;;; and the WM's resolve to one socket path: an absolute
;;; WAYLAND_DISPLAY as given, a relative one (unset or empty counting as
;;; wayland-0) under that process's own XDG_RUNTIME_DIR. It never
;;; belongs when its environment cannot be read; an environment holding
;;; non-UTF-8 bytes is still read. A bar of another display is never
;;; touched, and no bar is stopped by name.
;;; stop-bar stops the adopted bar by its pid, and each bar stopped by
;;; pid loses its build file. A restart for changed settings logs no
;;; replacement for the bar it just stopped. The build identity covers
;;; every source component and changes with file contents.
;;;
;;; Stubbed here, so no real bar process is started or stopped:
;;;   - pgrep, kill, and pkill (uiop:run-program);
;;;   - launch, pid, liveness, terminate, and wait (uiop process calls);
;;;   - the environment reader and the build reader.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(defparameter *stub-pgrep-output* ""
  "What the stubbed pgrep prints: one pid per line.")

(defparameter *stub-environs* '()
  "Alist of pid to the environment list the stubbed reader returns.")

(defparameter *stub-builds* '()
  "Alist of pid to the build the stubbed build reader returns.")

(defparameter *stub-killed* '()
  "PIDs sent a kill, newest first.")

(defparameter *stub-pkills* 0
  "Count of pkill runs.")

(defparameter *stub-launches* '()
  "Keyword arguments of each launch-program call, newest first.")

(defparameter *stub-launch-pid* nil
  "The pid the next stubbed launch reports, or NIL for none.")

(defun stub-run-program (command &rest keys)
  (declare (ignore keys))
  (cond ((equal (first command) "pgrep")
         *stub-pgrep-output*)
        ((equal (first command) "kill")
         (push (parse-integer (second command)) *stub-killed*)
         "")
        ((equal (first command) "pkill")
         (incf *stub-pkills*)
         "")
        (t "")))

(defun stub-launch-program (command &rest keys)
  "Record KEYS; return a fake process: a list of :stub-bar-process and
the pid in *stub-launch-pid*."
  (declare (ignore command))
  (push keys *stub-launches*)
  (list :stub-bar-process *stub-launch-pid*))

(defun stub-process-info-pid (process)
  "The pid of a fake process from stub-launch-program."
  (and (consp process) (second process)))

(let* ((pass 0) (fail 0)
       (own-pid (sb-posix:getpid))
       (scratch (format nil "/tmp/rhizome-test-bar-build-~A" own-pid))
       (log-path (format nil "~A/bar.log" scratch))
       (saved-runtime (uiop:getenv "XDG_RUNTIME_DIR"))
       (saved-display (uiop:getenv "WAYLAND_DISPLAY"))
       (saved (mapcar (lambda (name)
                        (cons name (and (fboundp name)
                                        (symbol-function name))))
                      '(uiop:run-program uiop:launch-program
                        uiop:process-info-pid
                        uiop:process-alive-p uiop:terminate-process
                        uiop:wait-process bar-log-path
                        bar-process-environ bar-process-build))))
  (ensure-directories-exist (format nil "~A/" scratch))
  (labels ((ok (name actual expected)
             (if (equal actual expected)
                 (progn (incf pass)
                        (format t "~&PASS: ~A~%" name))
                 (progn (incf fail)
                        (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                name actual expected))))
           (try (thunk)
             ;; An error is a failed check, not a crashed suite
             (handler-case (funcall thunk)
               (error (e) (list :error (princ-to-string e)))))
           (set-env (name value)
             ;; A NIL VALUE unsets NAME
             (if value
                 (sb-posix:setenv name value 1)
                 (sb-posix:unsetenv name)))
           (scratch-file (name text)
             ;; Write TEXT to NAME in the scratch directory; return its path
             (let ((path (format nil "~A/~A" scratch name)))
               (with-open-file (s path :direction :output
                                       :if-exists :supersede)
                 (write-string text s))
               path))
           (tmp-build-path (pid)
             ;; The build file of PID with XDG_RUNTIME_DIR unset
             (format nil "/tmp/rhizome-bar-~D-~D.build"
                     (sb-posix:getuid) pid))
           (identity-over (paths)
             ;; rhizome-build-identity over PATHS in place of the
             ;; system's source files
             (let ((real (symbol-function 'rhizome-source-files)))
               (setf (symbol-function 'rhizome-source-files)
                     (lambda () paths))
               (unwind-protect (try #'rhizome-build-identity)
                 (setf (symbol-function 'rhizome-source-files) real))))
           (bar-env (pid &optional display)
             ;; PID's stubbed environment: DISPLAY, when given, as
             ;; WAYLAND_DISPLAY, and this process's XDG_RUNTIME_DIR
             (let ((runtime (uiop:getenv "XDG_RUNTIME_DIR")))
               (list* pid "HOME=/home/test"
                      (append
                       (and display
                            (list (format nil "WAYLAND_DISPLAY=~A" display)))
                       (and runtime
                            (list (format nil "XDG_RUNTIME_DIR=~A"
                                          runtime)))))))
           (run-start-bar (pids builds &optional
                                    (environs
                                     ;; readable, no WAYLAND_DISPLAY:
                                     ;; each bar is on wayland-0
                                     (mapcar #'bar-env pids)))
             ;; Run start-bar against PIDS, BUILDS, and ENVIRONS from a
             ;; clean state; return its log output
             (setf *stub-pgrep-output* (format nil "~{~A~%~}" pids)
                   *stub-builds* builds
                   *stub-environs* environs
                   *stub-killed* '()
                   *stub-pkills* 0
                   *stub-launches* '()
                   *bar-process* nil
                   *adopted-bar-pid* nil
                   *bar-starting* nil)
             (with-output-to-string (*standard-output*)
               (let ((result (try #'start-bar)))
                 (when (and (consp result) (eq (first result) :error))
                   (format t "start-bar signalled: ~A~%" (second result))))))
           (mentions-p (log text)
             (and (search text log) t))
           (count-mentions (log text)
             (loop for start = (search text log)
                     then (search text log :start2 (1+ start))
                   while start
                   count t)))
    (unwind-protect
         (progn
           ;; --- the environment reader ---
           (ok "the environment reader returns this process's environment"
               (try (lambda ()
                      (let ((entry (first (sb-ext:posix-environ))))
                        (or (null entry)
                            (and (member entry (bar-process-environ own-pid)
                                         :test #'string=)
                                 t)))))
               t)
           (ok "the environment reader returns NIL for a process that is gone"
               (try (lambda () (bar-process-environ 999999999)))
               nil)
           ;; An environ file whose second entry holds the byte #xFF,
           ;; which is not UTF-8
           (ok "the environment reader reads an environment holding non-UTF-8 bytes"
               (try (lambda ()
                      (let ((path (format nil "~A/environ" scratch)))
                        (with-open-file (s path :direction :output
                                                :if-exists :supersede
                                                :element-type
                                                '(unsigned-byte 8))
                          (write-sequence
                           (concatenate
                            '(vector (unsigned-byte 8))
                            (map 'vector #'char-code "HOME=/home/test")
                            #(0)
                            (map 'vector #'char-code "BYTES=")
                            #(#xff 0)
                            (map 'vector #'char-code
                                 "WAYLAND_DISPLAY=wayland-1")
                            #(0))
                           s))
                        (read-environ-file path))))
               '("HOME=/home/test" "BYTES=?" "WAYLAND_DISPLAY=wayland-1"))

           ;; --- the build identity ---
           (ok "the build identity is a 16-digit hexadecimal string"
               (try (lambda ()
                      (and (= (length *rhizome-build*) 16)
                           (every (lambda (c) (digit-char-p c 16))
                                  *rhizome-build*)
                           t)))
               t)
           (ok "the build identity is the same on every computation"
               (try (lambda () (equal (rhizome-build-identity) *rhizome-build*)))
               t)
           (ok "the build identity covers the system definition and every Lisp component"
               (try (lambda ()
                      (let* ((system (asdf:find-system "rhizome"))
                             (components
                               (remove-if-not
                                (lambda (c) (typep c 'asdf:cl-source-file))
                                (asdf:required-components
                                 system :other-systems nil)))
                             (expected
                               (sort (mapcar (lambda (c)
                                               (namestring
                                                (asdf:component-pathname c)))
                                             components)
                                     #'string<))
                             (files (mapcar #'namestring
                                            (rhizome-source-files))))
                        (and (> (length expected) 1)
                             (equal (first files)
                                    (namestring
                                     (asdf:system-source-file system)))
                             (equal (sort (copy-list (rest files)) #'string<)
                                    expected)
                             t))))
               t)
           (let* ((a (scratch-file "a.lisp" "alpha"))
                  (b (scratch-file "b.lisp" "beta"))
                  (before (identity-over (list a b))))
             (scratch-file "a.lisp" "alphb")
             (ok "a change to one file's contents changes the build identity"
                 (let ((after (identity-over (list a b))))
                   (and (stringp before) (stringp after)
                        (string/= before after)
                        t))
                 t)
             (scratch-file "a.lisp" "ab")
             (scratch-file "b.lisp" "c")
             (let ((split-late (identity-over (list a b))))
               (scratch-file "a.lisp" "a")
               (scratch-file "b.lisp" "bc")
               (ok "moving bytes from one file to the next changes the build identity"
                   (let ((split-early (identity-over (list a b))))
                     (and (stringp split-late) (stringp split-early)
                          (string/= split-late split-early)
                          t))
                   t)))
           (ok "with no readable source file the build identity is unknown"
               (identity-over (list (format nil "~A/missing.lisp" scratch)))
               "unknown")

           ;; --- the build file a bar records ---
           (set-env "XDG_RUNTIME_DIR" scratch)
           (ok "a bar's build file is named for its pid under XDG_RUNTIME_DIR"
               (try (lambda () (bar-build-path 4242)))
               (format nil "~A/rhizome-bar-4242.build" scratch))
           (ok "a bar records its build in its own pid's file"
               (try (lambda ()
                      (record-bar-build)
                      (bar-process-build own-pid)))
               *rhizome-build*)
           (ok "the build file is readable by its owner only"
               (try (lambda ()
                      (logand (sb-posix:stat-mode
                               (sb-posix:stat (bar-build-path own-pid)))
                              #o777)))
               #o600)
           (ok "no temporary file is left beside the build file"
               (try (lambda ()
                      (probe-file (concatenate 'string
                                               (bar-build-path own-pid)
                                               ".tmp"))))
               nil)
           (ok "forgetting a bar's build removes its file"
               (try (lambda ()
                      (forget-bar-build)
                      (list (probe-file (bar-build-path own-pid))
                            (bar-process-build own-pid))))
               '(nil nil))
           (ok "a pid with no build file has no build"
               (try (lambda () (bar-process-build 999999999)))
               nil)
           (set-env "XDG_RUNTIME_DIR" nil)
           (ok "with no XDG_RUNTIME_DIR the build file is under /tmp, named for the user and pid"
               (try (lambda () (bar-build-path 4242)))
               (tmp-build-path 4242))
           (ok "with no XDG_RUNTIME_DIR a bar records and reads its build"
               (try (lambda ()
                      (record-bar-build)
                      (bar-process-build own-pid)))
               *rhizome-build*)
           (ok "with no XDG_RUNTIME_DIR forgetting a bar's build removes its file"
               (try (lambda ()
                      (forget-bar-build)
                      (probe-file (tmp-build-path own-pid))))
               nil)
           (set-env "XDG_RUNTIME_DIR" "")
           (ok "an empty XDG_RUNTIME_DIR counts as unset"
               (try (lambda () (bar-build-path 4242)))
               (tmp-build-path 4242))
           (set-env "XDG_RUNTIME_DIR" saved-runtime)
           (ignore-errors (delete-file (tmp-build-path own-pid)))

           (setf (symbol-function 'uiop:run-program) #'stub-run-program
                 (symbol-function 'uiop:launch-program) #'stub-launch-program
                 (symbol-function 'uiop:process-info-pid)
                 #'stub-process-info-pid
                 (symbol-function 'uiop:process-alive-p)
                 (lambda (process) (declare (ignore process)) nil)
                 (symbol-function 'uiop:terminate-process)
                 (lambda (&rest args) (declare (ignore args)) nil)
                 (symbol-function 'uiop:wait-process)
                 (lambda (&rest args) (declare (ignore args)) nil)
                 (symbol-function 'bar-log-path)
                 (lambda () (pathname log-path))
                 (symbol-function 'bar-process-environ)
                 (lambda (pid) (cdr (assoc pid *stub-environs*)))
                 (symbol-function 'bar-process-build)
                 (lambda (pid) (cdr (assoc pid *stub-builds*))))
           (set-env "WAYLAND_DISPLAY" nil)

           (progv '(*rhizome-build*) '("build-new")
             (let ((*wm-process-mode* t)
                   (*bar-process-mode* nil)
                   (*bar-process* nil)
                   (*adopted-bar-pid* nil)
                   (*bar-starting* nil))

               ;; --- same build: adopted ---
               (let ((log (run-start-bar '(501) '((501 . "build-new")))))
                 (ok "a bar of the same build is adopted"
                     *adopted-bar-pid* 501)
                 (ok "adopting a bar of the same build stops nothing"
                     (list *stub-killed* *stub-pkills*) '(() 0))
                 (ok "adopting a bar of the same build launches nothing"
                     (length *stub-launches*) 0)
                 (ok "adopting a bar of the same build logs the adoption"
                     (mentions-p log "bar adopted (pid 501)") t))

               ;; --- another build: stopped by pid, fresh bar launched ---
               (let ((log (run-start-bar '(502) '((502 . "build-old")))))
                 (ok "a bar of another build is not adopted"
                     *adopted-bar-pid* nil)
                 (ok "a bar of another build is stopped by its pid"
                     *stub-killed* '(502))
                 (ok "replacing a bar stops nothing by name"
                     *stub-pkills* 0)
                 (ok "a fresh bar replaces a bar of another build"
                     (length *stub-launches*) 1)
                 (ok "replacing a bar of another build logs its pid and build"
                     (mentions-p log "bar 502 has another build, replacing it")
                     t))

               ;; --- no build file: replaced, and logged as having none ---
               (let ((log (run-start-bar '(503) '())))
                 (ok "a bar with no build is not adopted"
                     *adopted-bar-pid* nil)
                 (ok "a bar with no build is stopped by its pid"
                     *stub-killed* '(503))
                 (ok "a fresh bar replaces a bar with no build"
                     (length *stub-launches*) 1)
                 (ok "replacing a bar with no build logs that it has none"
                     (list (mentions-p
                            log "bar 503 has no readable build, replacing it")
                           (mentions-p log "another build"))
                     '(t nil)))

               ;; --- unknown matches nothing, not even unknown ---
               (progv '(*rhizome-build*) '("unknown")
                 (run-start-bar '(504) '((504 . "unknown")))
                 (ok "an unknown build never matches an unknown build"
                     (list *adopted-bar-pid* *stub-killed*
                           (length *stub-launches*))
                     '(nil (504) 1)))

               ;; --- no surviving bar: cold start ---
               (let ((log (run-start-bar '() '())))
                 (ok "with no surviving bar a fresh bar is launched"
                     (length *stub-launches*) 1)
                 (ok "with no surviving bar nothing is stopped"
                     (list *stub-killed* *stub-pkills*) '(() 0))
                 (ok "with no surviving bar nothing is adopted"
                     *adopted-bar-pid* nil)
                 (ok "with no surviving bar no replacement is logged"
                     (mentions-p log "replacing") nil))

               ;; --- a bar still loading: its launcher recorded its build ---
               (set-env "XDG_RUNTIME_DIR" scratch)
               (setf *stub-launch-pid* 4711)
               (run-start-bar '() '())
               (ok "launching a bar records this build under the bar's pid"
                   (try (lambda ()
                          (string-trim '(#\Newline)
                                       (uiop:read-file-string
                                        (bar-build-path 4711)))))
                   "build-new")
               (let ((stub-reader (symbol-function 'bar-process-build)))
                 (setf (symbol-function 'bar-process-build)
                       (cdr (assoc 'bar-process-build saved)))
                 (unwind-protect
                      (let ((log (run-start-bar '(4711) '())))
                        (ok "a successor adopts a loading bar its launcher recorded"
                            (list *adopted-bar-pid* *stub-killed*
                                  (length *stub-launches*))
                            '(4711 () 0))
                        (ok "a successor logs no replacement for a loading bar"
                            (mentions-p log "replacing") nil))
                   (setf (symbol-function 'bar-process-build) stub-reader)))
               ;; The launched bar died before recording its own build:
               ;; the next launch removes the file its launcher wrote
               (setf *stub-pgrep-output* ""
                     *stub-launch-pid* 4712
                     *adopted-bar-pid* nil
                     *bar-process* (list :stub-bar-process 4711))
               (with-output-to-string (*standard-output*)
                 (try #'start-bar))
               (ok "relaunching after a launched bar died removes its build file"
                   (list (and (probe-file (bar-build-path 4711)) t)
                         (and (probe-file (bar-build-path 4712)) t))
                   '(nil t))
               (ignore-errors (delete-file (bar-build-path 4711)))
               (ignore-errors (delete-file (bar-build-path 4712)))
               (setf *stub-launch-pid* nil
                     *bar-process* nil)
               (set-env "XDG_RUNTIME_DIR" saved-runtime)

               ;; --- a matching bar among stale ones is the one adopted ---
               (run-start-bar '(505 506)
                              '((505 . "build-old") (506 . "build-new")))
               (ok "the bar of the same build is adopted among others"
                   *adopted-bar-pid* 506)
               (ok "the other bars are stopped and nothing is launched"
                   (list *stub-killed* (length *stub-launches*))
                   '((505) 0))

               ;; --- two stale bars: one log line each, one launch ---
               (let ((log (run-start-bar
                           '(507 508)
                           '((507 . "build-old") (508 . "build-old")))))
                 (ok "every stale bar is stopped by its pid"
                     (sort (copy-list *stub-killed*) #'<) '(507 508))
                 (ok "each replaced bar has its own log line"
                     (count-mentions log "has another build, replacing it") 2)
                 (ok "two stale bars are replaced by one fresh bar"
                     (length *stub-launches*) 1))

               ;; --- another display's bars are never touched ---
               (set-env "WAYLAND_DISPLAY" "wayland-test")
               (let ((environs (list (bar-env 601 "wayland-test")
                                     (bar-env 602 "wayland-other"))))
                 (run-start-bar '(601 602)
                                '((601 . "build-old") (602 . "build-new"))
                                environs)
                 (ok "a same-build bar of another display is not adopted"
                     *adopted-bar-pid* nil)
                 (ok "only this display's stale bar is stopped"
                     (list *stub-killed* *stub-pkills*) '((601) 0))
                 (ok "a fresh bar replaces this display's stale bar"
                     (length *stub-launches*) 1)

                 (setf *stub-killed* '()
                       *stub-pkills* 0
                       *bar-process* nil
                       *adopted-bar-pid* 601)
                 (try #'stop-bar)
                 (ok "stop-bar stops this display's bar by pid only"
                     (list *stub-killed* *stub-pkills*) '((601) 0))
                 (ok "stop-bar clears the adoption"
                     *adopted-bar-pid* nil))

               ;; --- one display, two spellings; one name, two displays ---
               ;; The WM's XDG_RUNTIME_DIR is /run/user/1000 here
               (set-env "XDG_RUNTIME_DIR" "/run/user/1000")
               (flet ((ours-p (wm-display bar-environ)
                        ;; bar-process-ours-p for a bar with BAR-ENVIRON
                        ;; under a WM whose WAYLAND_DISPLAY is WM-DISPLAY
                        (set-env "WAYLAND_DISPLAY" wm-display)
                        (setf *stub-environs* (list (cons 700 bar-environ)))
                        (try (lambda () (and (bar-process-ours-p 700) t)))))
                 (ok "a bar on wayland-1 is ours under /run/user/1000/wayland-1"
                     (ours-p "/run/user/1000/wayland-1"
                             '("WAYLAND_DISPLAY=wayland-1"
                               "XDG_RUNTIME_DIR=/run/user/1000"))
                     t)
                 (ok "a bar on /run/user/1000/wayland-1 is ours under wayland-1"
                     (ours-p "wayland-1"
                             '("WAYLAND_DISPLAY=/run/user/1000/wayland-1"))
                     t)
                 (ok "a bar on wayland-0 is ours with WAYLAND_DISPLAY unset"
                     (ours-p nil '("WAYLAND_DISPLAY=wayland-0"
                                   "XDG_RUNTIME_DIR=/run/user/1000"))
                     t)
                 (ok "a bar with WAYLAND_DISPLAY unset is ours on wayland-0"
                     (ours-p "wayland-0" '("HOME=/home/test"
                                           "XDG_RUNTIME_DIR=/run/user/1000"))
                     t)
                 (ok "an empty WAYLAND_DISPLAY counts as wayland-0"
                     (ours-p "" '("WAYLAND_DISPLAY=wayland-0"
                                  "XDG_RUNTIME_DIR=/run/user/1000"))
                     t)
                 (ok "a trailing slash on a runtime dir names the same socket"
                     (ours-p "wayland-1" '("WAYLAND_DISPLAY=wayland-1"
                                           "XDG_RUNTIME_DIR=/run/user/1000/"))
                     t)
                 (ok "a bar on another display is not ours"
                     (ours-p "/run/user/1000/wayland-1"
                             '("WAYLAND_DISPLAY=wayland-2"
                               "XDG_RUNTIME_DIR=/run/user/1000"))
                     nil)
                 (ok "with WAYLAND_DISPLAY unset a bar on wayland-1 is not ours"
                     (ours-p nil '("WAYLAND_DISPLAY=wayland-1"
                                   "XDG_RUNTIME_DIR=/run/user/1000"))
                     nil)
                 (ok "a bar on wayland-0 under another runtime dir is not ours"
                     (ours-p "wayland-0" '("WAYLAND_DISPLAY=wayland-0"
                                           "XDG_RUNTIME_DIR=/tmp/nest"))
                     nil)
                 (ok "a bar on /tmp/nest/wayland-0 is not ours under wayland-0"
                     (ours-p "wayland-0" '("WAYLAND_DISPLAY=/tmp/nest/wayland-0"
                                           "XDG_RUNTIME_DIR=/run/user/1000"))
                     nil)
                 (ok "under /tmp/nest/wayland-0 the session's wayland-0 bar is not ours"
                     (ours-p "/tmp/nest/wayland-0"
                             '("WAYLAND_DISPLAY=wayland-0"
                               "XDG_RUNTIME_DIR=/run/user/1000"))
                     nil)
                 (ok "a bar on a relative name with no runtime dir is not ours"
                     (ours-p "wayland-0" '("WAYLAND_DISPLAY=wayland-0"))
                     nil)
                 (ok "a bar whose environment cannot be read is not ours"
                     (ours-p nil nil)
                     nil))

               (set-env "WAYLAND_DISPLAY" "/run/user/1000/wayland-1")
               (run-start-bar '(701) '((701 . "build-new"))
                              '((701 "WAYLAND_DISPLAY=wayland-1"
                                 "XDG_RUNTIME_DIR=/run/user/1000")))
               (ok "a same-build bar of this display named the short way is adopted"
                   (list *adopted-bar-pid* *stub-killed*
                         (length *stub-launches*))
                   '(701 () 0))

               ;; A nested WM on /tmp/nest/wayland-0 leaves the live
               ;; session's wayland-0 bar running
               (set-env "WAYLAND_DISPLAY" "/tmp/nest/wayland-0")
               (run-start-bar '(801) '((801 . "build-old"))
                              '((801 "WAYLAND_DISPLAY=wayland-0"
                                 "XDG_RUNTIME_DIR=/run/user/1000")))
               (ok "a nested WM neither adopts nor stops the session's bar"
                   (list *adopted-bar-pid* *stub-killed*
                         (length *stub-launches*))
                   '(nil () 1))
               (set-env "XDG_RUNTIME_DIR" saved-runtime)

               ;; --- stop-bar stops the adopted bar by its own pid ---
               ;; The WM's WAYLAND_DISPLAY changed after the adoption:
               ;; the display sweep no longer finds the adopted bar
               (setf *stub-pgrep-output* (format nil "702~%")
                     *stub-environs* '((702 "WAYLAND_DISPLAY=wayland-9"))
                     *stub-killed* '()
                     *bar-process* nil
                     *adopted-bar-pid* 702)
               (try #'stop-bar)
               (ok "stop-bar stops the adopted bar even when no sweep finds it"
                   *stub-killed* '(702))
               (setf *stub-pgrep-output* ""
                     *stub-killed* '()
                     *adopted-bar-pid* 706)
               (try #'stop-bar)
               (ok "stop-bar signals no adopted pid that is no longer a bar"
                   (list *stub-killed* *adopted-bar-pid*) '(() nil))

               ;; --- a bar stopped by pid loses its build file ---
               (set-env "XDG_RUNTIME_DIR" scratch)
               (set-env "WAYLAND_DISPLAY" "wayland-1")
               (scratch-file "rhizome-bar-703.build" "build-old")
               (run-start-bar '(703) '((703 . "build-old"))
                              (list (bar-env 703 "wayland-1")))
               (ok "replacing a bar removes its build file"
                   (list *stub-killed*
                         (and (probe-file (bar-build-path 703)) t))
                   '((703) nil))
               (scratch-file "rhizome-bar-704.build" "build-new")
               (setf *stub-pgrep-output* (format nil "704~%")
                     *stub-environs* '((704 "WAYLAND_DISPLAY=wayland-9"))
                     *stub-killed* '()
                     *bar-process* nil
                     *adopted-bar-pid* 704)
               (try #'stop-bar)
               (ok "stopping the adopted bar removes its build file"
                   (and (probe-file (bar-build-path 704)) t)
                   nil)
               (scratch-file "rhizome-bar-705.build" "build-old")
               (setf *stub-pgrep-output* (format nil "705~%")
                     *stub-environs* (list (bar-env 705 "wayland-1"))
                     *stub-killed* '()
                     *bar-process* nil
                     *adopted-bar-pid* nil)
               (try #'stop-bar)
               (ok "stop-bar removes the build file of each bar it stops"
                   (list *stub-killed*
                         (and (probe-file (bar-build-path 705)) t))
                   '((705) nil))

               ;; --- stop-bar removes the build file of its own bar ---
               (setf *stub-pgrep-output* ""
                     *stub-launch-pid* 4713
                     *stub-launches* '()
                     *bar-process* nil
                     *adopted-bar-pid* nil
                     *bar-starting* nil)
               (let ((recorded
                       (progn (with-output-to-string (*standard-output*)
                                (try #'start-bar))
                              (and (probe-file (bar-build-path 4713)) t))))
                 (with-output-to-string (*standard-output*)
                   (try #'stop-bar))
                 (ok "stopping a launched bar removes the build file written for it"
                     (list (length *stub-launches*) recorded
                           (and (probe-file (bar-build-path 4713)) t))
                     '(1 t nil)))
               (setf *stub-launch-pid* nil)

               ;; --- a restart for changed settings ---
               ;; bar-apply-config runs stop-bar, then start-bar. The
               ;; adopted bar has its SIGTERM but has not exited when
               ;; start-bar's pgrep runs, and its build file is gone.
               (scratch-file "rhizome-bar-710.build" "build-new")
               (let ((stub-reader (symbol-function 'bar-process-build)))
                 (setf (symbol-function 'bar-process-build)
                       (cdr (assoc 'bar-process-build saved)))
                 (unwind-protect
                      (progn
                        (setf *stub-pgrep-output* (format nil "710~%")
                              *stub-environs* (list (bar-env 710 "wayland-1"))
                              *stub-killed* '()
                              *stub-launches* '()
                              *bar-process* nil
                              *bar-starting* nil
                              *adopted-bar-pid* 710)
                        (let ((log (with-output-to-string (*standard-output*)
                                     (try #'stop-bar)
                                     (try #'start-bar))))
                          (ok "a settings restart signals the stopped bar once and launches one"
                              (list *stub-killed* (length *stub-launches*))
                              '((710) 1))
                          (ok "a settings restart logs no replacement for the bar it stopped"
                              (mentions-p log "replacing") nil)))
                   (setf (symbol-function 'bar-process-build) stub-reader)))
               (set-env "XDG_RUNTIME_DIR" saved-runtime))))

      (loop for (name . function) in saved
            do (if function
                   (setf (symbol-function name) function)
                   (fmakunbound name)))
      (set-env "XDG_RUNTIME_DIR" saved-runtime)
      (set-env "WAYLAND_DISPLAY" saved-display)
      (setf *bar-process* nil
            *adopted-bar-pid* nil
            *stub-launch-pid* nil)
      (ignore-errors (delete-file (tmp-build-path own-pid)))
      (ignore-errors
        (uiop:delete-directory-tree (pathname (format nil "~A/" scratch))
                                    :validate t))))

  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (when (plusp fail)
    (uiop:quit 1)))
