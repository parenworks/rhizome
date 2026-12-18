;;; connector-match.lisp: which output-management head names a river
;;; output. A head names an output when it is enabled, sits at the
;;; output's position, and, where both sizes are known, has the
;;; output's logical size; an output whose geometry has not arrived
;;; takes no head's name. The move cases stand between a layout apply
;;; and the last geometry event: one side has its new positions and the
;;; other still has the old, so a match by position alone gives each
;;; output the other's connector name. Nothing here needs a compositor.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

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
           (reset (&rest workspaces-config)
             (setf *config* (default-config))
             (configure '(:bar (:enabled nil)))
             (when workspaces-config
               (configure (list :workspaces workspaces-config)))
             (setf *outputs* (make-hash-table)
                   *display-heads* (make-hash-table)
                   *display-modes* (make-hash-table)))
           (mode (width height)
             (let ((mode (make-instance 'wl:wl-proxy)))
               (setf (gethash mode *display-modes*)
                     (list :width width :height height :refresh 60000))
               mode))
           (head (name x y &key mode (scale 1) (enabled t) transform)
             (let ((head (make-instance 'wl:wl-proxy)))
               (setf (gethash head *display-heads*)
                     (list :head head :name name :enabled enabled
                           :modes (and mode (list mode))
                           :current-mode mode
                           :position (cons x y) :scale scale
                           :transform transform))
               head))
           (output (x y width height wl-name &key pending)
             (let* ((proxy (make-instance 'wl:wl-proxy))
                    (out (make-instance 'rhizome-output
                                        :proxy proxy :x x :y y
                                        :width width :height height
                                        :wl-output-name wl-name
                                        :geometry-pending pending)))
               (setf (gethash proxy *outputs*) out)
               out))
           (ghost-heads (&key (hdmi-x 1920) (dvi-x 0))
             ;; DVI-D-1 1920x1200, HDMI-A-1 1920x1080
             (head "DVI-D-1" dvi-x 0 :mode (mode 1920 1200))
             (head "HDMI-A-1" hdmi-x 0 :mode (mode 1920 1080)))
           (ghost-outputs (&key (hdmi-x 1920) (dvi-x 0))
             ;; (values dvi hdmi)
             (values (output dvi-x 0 1920 1200 59)
                     (output hdmi-x 0 1920 1080 60))))

    ;; --- Settled: heads and outputs agree ---

    (reset)
    (ghost-heads)
    (multiple-value-bind (dvi hdmi) (ghost-outputs)
      (ok "a settled output takes its head's connector name"
          (lambda () (list (output-connector-name dvi)
                           (output-connector-name hdmi)))
          '("DVI-D-1" "HDMI-A-1"))
      (ok "a connector name finds its settled output"
          (lambda () (list (eq (find-output-by-connector "DVI-D-1") dvi)
                           (eq (find-output-by-connector "HDMI-A-1") hdmi)))
          '(t t))
      (ok "no connector name is pending once every output is named"
          (lambda () (output-names-pending-p))
          nil))

    ;; --- Mid-move: heads at the new layout, outputs at the old ---

    (reset)
    (ghost-heads :hdmi-x 0 :dvi-x 1920)
    (multiple-value-bind (dvi hdmi) (ghost-outputs)
      (ok "mid-move, an output at a head of another size takes no head name"
          (lambda () (list (output-head-name dvi) (output-head-name hdmi)))
          '(nil nil))
      (ok "mid-move, an output keeps its raw name, not the other connector"
          (lambda () (list (output-connector-name dvi)
                           (output-connector-name hdmi)))
          '("59" "60"))
      (ok "mid-move, a connector name finds no output"
          (lambda () (list (find-output-by-connector "DVI-D-1")
                           (find-output-by-connector "HDMI-A-1")))
          '(nil nil))
      (ok "mid-move, connector names are pending"
          (lambda () (and (output-names-pending-p) t))
          t))

    ;; --- Mid-move: outputs at the new layout, heads at the old ---

    (reset)
    (ghost-heads)
    (multiple-value-bind (dvi hdmi) (ghost-outputs :hdmi-x 0 :dvi-x 1920)
      (ok "mid-move with outputs ahead of heads, no output takes a head name"
          (lambda () (list (output-head-name dvi) (output-head-name hdmi)))
          '(nil nil))
      (ok "mid-move with outputs ahead of heads, connector names are pending"
          (lambda () (and (output-names-pending-p) t))
          t))

    ;; --- Mid-move: per-screen workspace counts keyed by connector ---

    (reset :count 9
           :screens '(("DVI-D-1" :count 6) ("HDMI-A-1" :count 4)))
    (ghost-heads :hdmi-x 0 :dvi-x 1920)
    (multiple-value-bind (dvi hdmi) (ghost-outputs)
      (ok "mid-move, an output does not take the other screen's count"
          (lambda () (list (workspace-count dvi) (workspace-count hdmi)))
          '(9 9)))
    (reset :count 9
           :screens '(("DVI-D-1" :count 6) ("HDMI-A-1" :count 4)))
    (ghost-heads :hdmi-x 0 :dvi-x 1920)
    (multiple-value-bind (dvi hdmi) (ghost-outputs :hdmi-x 0 :dvi-x 1920)
      (ok "after the move settles, each output takes its own screen's count"
          (lambda () (list (workspace-count dvi) (workspace-count hdmi)))
          '(6 4)))

    ;; --- Sizes the match ignores or adjusts ---

    (reset)
    (head "DVI-D-1" 0 0)
    (let ((out (output 0 0 1920 1200 59)))
      (ok "a head with no known mode size matches by position"
          (lambda () (output-connector-name out))
          "DVI-D-1"))

    (reset)
    (head "DVI-D-1" 0 0 :mode (mode 1920 1200) :scale 2)
    (let ((out (output 0 0 960 600 59)))
      (ok "a scaled head matches an output of its logical size"
          (lambda () (output-connector-name out))
          "DVI-D-1"))

    (reset)
    (head "eDP-1" 0 0 :mode (mode 2560 1600) :scale 1.5)
    (let ((out (output 0 0 1707 1067 59)))
      (ok "a fractional scale matches within a pixel of the truncated size"
          (lambda () (output-connector-name out))
          "eDP-1"))

    (reset)
    (head "DVI-D-1" 0 0 :mode (mode 1920 1200) :transform 1)
    (head "DP-1" 1200 0 :mode (mode 1920 1200) :transform :|270|)
    (let ((left (output 0 0 1200 1920 59))
          (right (output 1200 0 1200 1920 60)))
      (ok "a head turned a quarter matches an output of its turned size"
          (lambda () (list (output-connector-name left)
                           (output-connector-name right)))
          '("DVI-D-1" "DP-1")))

    ;; --- Outputs the match never names ---

    (reset)
    (head "DVI-D-1" 0 0 :mode (mode 1920 1200) :enabled nil)
    (let ((out (output 0 0 1920 1200 59)))
      (ok "a disabled head names no output"
          (lambda () (output-head-name out))
          nil))

    (reset)
    (ghost-heads)
    (let ((out (output 0 0 0 0 61 :pending (list :position :dimensions))))
      (ok "an output whose geometry has not arrived takes no head name"
          (lambda () (list (output-head-name out) (output-connector-name out)))
          '(nil "61"))))

  (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
  (uiop:quit (if (zerop fail) 0 1)))
