;;; layout-move-workspaces.lisp: per-screen workspace counts across a
;;; layout move. River sends the output manager's new head positions
;;; and the river outputs' new positions separately, so for a moment an
;;; output matches no head and takes no connector name. A count fit in
;;; that moment would use the global :count and move windows off
;;; workspaces the screen's own count allows. The fit waits until every
;;; output is named again, then runs once. River requests and on-screen
;;; messages are stubbed, so nothing here needs a compositor.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))
;; No slide-in animation in a test run
(configure '(:animations (:enabled nil)))

(let ((pass 0) (fail 0))
  (labels ((ok (name thunk expected)
             (let ((actual (handler-case (funcall thunk)
                             (error (e) (list :error (princ-to-string e))))))
               (if (equal actual expected)
                   (progn (incf pass)
                          (format t "~&PASS: ~A~%" name))
                   (progn (incf fail)
                          (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                  name actual expected)))))
           (quietly (thunk)
             (let ((*standard-output* (make-broadcast-stream)))
               (funcall thunk))))

    (setf (symbol-function 'message)
          (lambda (&rest args) (declare (ignore args)) nil)
          (symbol-function 'show-message)
          (lambda (&rest args) (declare (ignore args)) nil)
          (symbol-function 'request-manage-dirty)
          (lambda (&rest args) (declare (ignore args)) nil)
          (symbol-function 'save-window-state)
          (lambda () (error "save-window-state must not run"))
          (symbol-function 'rwm:river-seat-v1.focus-window)
          (lambda (&rest args) (declare (ignore args)) nil)
          (symbol-function 'rwm:river-seat-v1.clear-focus)
          (lambda (&rest args) (declare (ignore args)) nil)
          (symbol-function 'rwm:river-seat-v1.pointer-warp)
          (lambda (&rest args) (declare (ignore args)) nil))

    (labels ((reset ()
               (setf *config* (default-config))
               (configure '(:bar (:enabled nil)))
               (configure '(:animations (:enabled nil)))
               (when (boundp '*workspace-count-overrides*)
                 (clrhash (symbol-value '*workspace-count-overrides*)))
               (when (boundp '*workspace-fit-dones-waited*)
                 (setf (symbol-value '*workspace-fit-dones-waited*) 0))
               (setf *seats* (make-hash-table)
                     *windows* (make-hash-table)
                     *outputs* (make-hash-table)
                     *display-heads* (make-hash-table)
                     *display-modes* (make-hash-table)
                     *output-manager* nil
                     *output-workspace* (make-hash-table)
                     *window-workspace* (make-hash-table)
                     *minimized-windows* (make-hash-table)
                     *marked-windows* (make-hash-table)
                     *frame-trees* (make-hash-table :test 'equal)
                     *current-frames* (make-hash-table :test 'equal)
                     *scroll-states* (make-hash-table :test 'equal)
                     *workspace-last-focus* (make-hash-table :test 'equal)
                     *window-state* (make-hash-table :test 'equal)
                     *pending-focus-requests* nil
                     *pending-pointer-warps* nil
                     *pending-autofocus* nil)
               (quietly
                (lambda ()
                  (configure '(:workspaces
                               (:count 4 :screens (("DVI-D-1" :count 9))))))))
             (mode (width height)
               (let ((mode (make-instance 'wl:wl-proxy)))
                 (setf (gethash mode *display-modes*)
                       (list :width width :height height :refresh 60000))
                 mode))
             (head (name x width height)
               (let ((head (make-instance 'wl:wl-proxy)))
                 (setf (gethash head *display-heads*)
                       (list :head head :name name :enabled t
                             :current-mode (mode width height)
                             :position (cons x 0) :scale 1))
                 head))
             (move-head (head x)
               (display-head-put head :position (cons x 0)))
             (output (proxy x width height wl-name)
               (let ((out (make-instance 'rhizome-output :proxy proxy
                                         :x x :y 0
                                         :width width :height height
                                         :wl-output-name wl-name)))
                 (setf (gethash proxy *outputs*) out
                       (gethash out *output-workspace*) 1)
                 out))
             (win (proxy output workspace)
               (let ((w (make-instance 'rhizome-window :proxy proxy)))
                 (setf (gethash proxy *windows*) w
                       (window-output w) output)
                 (assign-window-workspace w workspace)
                 w))
             (ghost ()
               ;; DVI-D-1 1920x1200 at 0, HDMI-A-1 1920x1080 at 1920;
               ;; (values dvi-head hdmi-head dvi hdmi)
               (values (head "DVI-D-1" 0 1920 1200)
                       (head "HDMI-A-1" 1920 1920 1080)
                       (output :dvi 0 1920 1200 59)
                       (output :hdmi 1920 1920 1080 60)))
             (outputs-arrive (dvi hdmi)
               ;; River's output positions after the swap
               (quietly
                (lambda ()
                  (handle-output-event hdmi :position 0 0)
                  (handle-output-event dvi :position 1920 0))))
             (heads-arrive (dvi-head hdmi-head serial)
               ;; The manager's head positions after the swap, then done
               (move-head hdmi-head 0)
               (move-head dvi-head 1920)
               (quietly (lambda () (display-manager-event :done serial))))
             (workspaces (&rest wins)
               (mapcar #'window-workspace wins)))

      ;; --- Heads move first, then the outputs ---

      (reset)
      (multiple-value-bind (dvi-head hdmi-head dvi hdmi) (ghost)
        (let ((w2 (win :w2 dvi 2)) (w5 (win :w5 dvi 5))
              (w7 (win :w7 dvi 7)) (w9 (win :w9 dvi 9)))
          (switch-workspace 7 dvi)
          (heads-arrive dvi-head hdmi-head 2)
          (ok "a done mid-move moves no window off DVI-D-1's workspaces"
              (lambda () (workspaces w2 w5 w7 w9))
              '(2 5 7 9))
          (ok "a done mid-move keeps DVI-D-1's stored workspace"
              (lambda () (gethash dvi *output-workspace*))
              7)
          (quietly
           (lambda ()
             (configure '(:workspaces (:screens (("DVI-D-1" :count 9)))))))
          (ok "a config reload mid-move moves no window"
              (lambda () (workspaces w2 w5 w7 w9))
              '(2 5 7 9))
          (outputs-arrive dvi hdmi)
          (ok "once the outputs arrive, DVI-D-1 keeps its own count"
              (lambda () (list (output-connector-name dvi)
                               (workspace-count dvi)
                               (workspaces w2 w5 w7 w9)
                               (current-workspace dvi)))
              '("DVI-D-1" 9 (2 5 7 9) 7))))

      ;; --- Outputs move first, then the heads ---

      (reset)
      (multiple-value-bind (dvi-head hdmi-head dvi hdmi) (ghost)
        (let ((w5 (win :w5 dvi 5)) (w9 (win :w9 dvi 9)))
          (outputs-arrive dvi hdmi)
          (ok "outputs moving ahead of their heads move no window"
              (lambda () (workspaces w5 w9))
              '(5 9))
          (heads-arrive dvi-head hdmi-head 2)
          (ok "the done that names the moved outputs moves no window"
              (lambda () (workspaces w5 w9))
              '(5 9))))

      ;; --- A fit deferred mid-move runs once names settle ---

      (reset)
      (multiple-value-bind (dvi-head hdmi-head dvi hdmi) (ghost)
        (let ((w5 (win :w5 dvi 5)) (w7 (win :w7 dvi 7)) (w9 (win :w9 dvi 9)))
          (move-head hdmi-head 0)
          (move-head dvi-head 1920)
          (quietly
           (lambda ()
             (configure '(:workspaces (:screens (("DVI-D-1" :count 6)))))))
          (ok "a lower count configured mid-move waits for the names"
              (lambda () (workspaces w5 w7 w9))
              '(5 7 9))
          (outputs-arrive dvi hdmi)
          (ok "the waiting fit runs once every output is named"
              (lambda () (workspaces w5 w7 w9))
              '(5 6 6))))

      ;; --- An unplug whose done arrives before the output's removal ---

      (reset)
      (multiple-value-bind (dvi-head hdmi-head dvi hdmi) (ghost)
        (declare (ignore dvi-head))
        (quietly
         (lambda ()
           (configure '(:workspaces (:screens (("DVI-D-1" :count 3)
                                               ("HDMI-A-1" :count 9)))))))
        (let ((w7 (win :w7 hdmi 7)))
          (remhash hdmi-head *display-heads*)
          (quietly (lambda () (display-manager-event :done 2)))
          (ok "an unplug's done defers the fit while the output remains"
              (lambda () (window-workspace w7))
              7)
          (quietly (lambda () (handle-output-event hdmi :removed)))
          (ok "the output's removal runs the deferred fit"
              (lambda () (list (eq (window-output w7) dvi)
                               (window-workspace w7)))
              '(t 3))))

      ;; --- A fit waiting on a name that never comes ---

      (reset)
      (multiple-value-bind (dvi-head hdmi-head dvi hdmi) (ghost)
        (declare (ignore dvi-head hdmi-head hdmi))
        ;; No head sits at 5000, so this output never takes a name
        (let* ((lost (output :lost 5000 1280 1024 61))
               (w7 (win :w7 dvi 7))
               (g6 (win :g6 lost 6)))
          (quietly (lambda () (display-manager-event :done 2)))
          (quietly (lambda () (display-manager-event :done 3)))
          (ok "a fit waits through two dones for an output's name"
              (lambda () (workspaces w7 g6))
              '(7 6))
          (ok "the third done runs the fit anyway and logs it"
              (lambda ()
                (let ((log (with-output-to-string (*standard-output*)
                             (display-manager-event :done 4))))
                  (list (workspaces w7 g6)
                        (and (search "stopped waiting for output names" log) t))))
              '((7 4) t))))

      ;; --- Without output management the raw names stand ---

      (reset)
      (let* ((a (output :a 0 1920 1080 41))
             (w7 (win :w7 a 7)))
        (quietly (lambda () (configure '(:workspaces (:count 5)))))
        (ok "with no heads at all, a lower count still fits at once"
            (lambda () (window-workspace w7))
            5)))

    (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
    (uiop:quit (if (zerop fail) 0 1))))
