;;; Tests for the output a workspace number switches: with keyboard
;;; focus moved by focus-next-output off the first output, a digit in
;;; the prefix map and MOD with a digit switch the workspace of the
;;; output focus moved to, and leave the first output's workspace
;;; alone. Two fake outputs side by side and one seat; the capture
;;; surface and river requests are stubbed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; The default top map and prefix map, as at startup
(setup-default-keybindings)

;; Never start the bar from a test run; keep geometry exact
(configure '(:bar (:enabled nil)
             :animations (:enabled nil)
             :pointer (:warp-on-switch nil)
             :tiling (:auto-split nil)))

(let ((pass 0) (fail 0))
  (labels ((ok (name actual expected)
             (if (equal actual expected)
                 (progn (incf pass)
                        (format t "~&PASS: ~A~%" name))
                 (progn (incf fail)
                        (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                name actual expected))))
           (try (name thunk expected)
             ;; An error is a failure, not a crash: every case reports
             (ok name
                 (handler-case (funcall thunk)
                   (error (e) (list :error (princ-to-string e))))
                 expected)))

    ;; Record nothing, touch no river object
    (dolist (fn '(propose-window-dimensions set-window-tiled-state
                  make-window-node set-window-borders show-window
                  hide-window message show-message message-hide
                  request-manage-dirty recommend-dimension-bounds
                  set-window-clip-box set-window-position
                  mark-key-grabs-dirty))
      (setf (symbol-function fn) (lambda (&rest args)
                                   (declare (ignore args))
                                   nil)))
    ;; The capture surface opens without river
    (setf (symbol-function 'open-prefix-capture-surface)
          (lambda () (setf *prefix-mode-active* t))
          (symbol-function 'prefix-capture-available-p)
          (lambda () t))

    (let (first-output second-output seat)
      (labels ((reset ()
                 (setf *windows* (make-hash-table)
                       *outputs* (make-hash-table)
                       *seats* (make-hash-table)
                       *output-workspace* (make-hash-table)
                       *window-workspace* (make-hash-table)
                       *minimized-windows* (make-hash-table)
                       *frame-trees* (make-hash-table :test 'equal)
                       *current-frames* (make-hash-table :test 'equal)
                       *pending-focus-requests* nil
                       *pending-autofocus* nil
                       *last-registered-window* nil
                       *selected-output* nil
                       *key-sequence-output* nil
                       *prefix-mode-active* nil
                       *prefix-state* nil)
                 ;; FIRST-OUTPUT registers first, so (first
                 ;; (all-outputs)) names it
                 (setf first-output (make-instance 'rhizome-output
                                                   :proxy :first :x 0 :y 0
                                                   :width 2560 :height 1440
                                                   :wl-output-name "DP-1")
                       second-output (make-instance 'rhizome-output
                                                    :proxy :second :x 2560 :y 0
                                                    :width 1920 :height 1080
                                                    :wl-output-name "HDMI-A-1")
                       seat (make-instance 'rhizome-seat :proxy :seat)
                       (gethash :first *outputs*) first-output
                       (gethash :second *outputs*) second-output
                       (gethash :seat *seats*) seat
                       (gethash first-output *output-workspace*) 1
                       (gethash second-output *output-workspace*) 1))
               (manage-pass ()
                 (maphash (lambda (proxy out)
                            (declare (ignore proxy))
                            (apply-layout-for-output out))
                          *outputs*))
               (open-on (proxy output)
                 ;; A window that opens on OUTPUT and takes focus
                 (let ((win (make-instance 'rhizome-window :proxy proxy
                                           :app-id (string proxy))))
                   (setf (gethash proxy *windows*) win
                         (window-output win) output)
                   (assign-window-workspace win 1)
                   (manage-pass)
                   (focus-window win seat)
                   win))
               (name (output)
                 (cond ((eq output first-output) :first)
                       ((eq output second-output) :second)
                       (t output)))
               (scene ()
                 ;; A window on each output; keyboard focus starts on
                 ;; the first output's window, then focus-next-output
                 ;; moves it to the second output
                 (reset)
                 (open-on :chat second-output)
                 (open-on :term first-output)
                 (focus-next-output))
               (workspaces ()
                 (list (current-workspace first-output)
                       (current-workspace second-output)))
               (prefix-key ()
                 (make-key (car *prefix-key-binding*)
                           (cdr *prefix-key-binding*))))

        ;; --- The scene itself ---

        (scene)
        (try "focus-next-output moves keyboard focus to the second output"
             (lambda () (list (name (first (all-outputs)))
                              (window-app-id (focused-window))
                              (name (current-output))))
             '(:first "CHAT" :second))

        ;; --- A digit in the prefix map ---

        (scene)
        (press-key (prefix-key) seat)
        (prefix-handle-key (char-code #\9))
        (try "a prefix digit switches the workspace of the output focus moved to"
             (lambda () (list *prefix-mode-active* (workspaces)))
             '(nil (1 9)))

        (scene)
        (try "a prefix digit with no workspace names the range of the output focus moved to"
             (lambda ()
               (let ((said '())
                     (stub (symbol-function 'message)))
                 (setf (symbol-function 'message)
                       (lambda (control &rest args)
                         (push (apply #'format nil control args) said)))
                 (unwind-protect
                      (progn (press-key (prefix-key) seat)
                             (prefix-handle-key (char-code #\0)))
                   (setf (symbol-function 'message) stub))
                 (list (workspaces) said)))
             '((1 1) ("no workspace 0: HDMI-A-1 has 1-9")))

        ;; --- MOD with a digit ---

        (scene)
        (press-key (make-key (char-code #\3) *mod*) seat)
        (try "MOD with a digit switches the workspace of the output focus moved to"
             (lambda () (workspaces))
             '(1 3))

        ;; --- No output named ---

        (scene)
        (switch-to-workspace-number 4)
        (try "a workspace number with no output named switches the current output"
             (lambda () (workspaces))
             '(1 4))

        (scene)
        (switch-to-workspace-number 5 first-output)
        (try "a workspace number with an output named switches that output"
             (lambda () (workspaces))
             '(5 1))))

    (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
    (unless (zerop fail) (uiop:quit 1))))

(uiop:quit 0)
