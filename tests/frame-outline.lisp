;;; Tests for the focused-frame outline (frame-outline.lisp): which
;;; frame and output carry the outline, when it hides, the theme
;;; settings, the ring pixels, and the render pass's surface
;;; lifecycle. River requests are stubbed and recorded; the shm buffer
;;; path runs for real.
(ql:quickload :rhizome)

(in-package #:rhizome)

(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0) (calls '()))
  (labels ((ok (name actual expected)
             (if (equal actual expected)
                 (progn (incf pass)
                        (format t "~&PASS: ~A~%" name))
                 (progn (incf fail)
                        (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                name actual expected))))
           (record (op)
             (lambda (&rest args) (push (cons op args) calls) op))
           (calls-of (op)
             (remove-if-not (lambda (c) (eq (car c) op)) calls))
           (stub-protocol ()
             (dolist (spec '((wl:wl-compositor.create-surface :surface)
                             (wl:wl-compositor.create-region :region)
                             (wl:wl-surface.set-input-region :input-region)
                             (wl:wl-region.destroy :region-destroy)
                             (rwm:river-window-manager-v1.get-shell-surface :shell)
                             (rwm:river-shell-surface-v1.get-node :node)
                             (rwm:river-shell-surface-v1.sync-next-commit :sync)
                             (rwm:river-shell-surface-v1.destroy :shell-destroy)
                             (rwm:river-node-v1.set-position :position)
                             (rwm:river-node-v1.place-bottom :bottom)
                             (rwm:river-node-v1.destroy :node-destroy)
                             (wl:wl-surface.attach :attach)
                             (wl:wl-surface.damage :damage)
                             (wl:wl-surface.commit :commit)
                             (wl:wl-surface.destroy :surface-destroy)
                             (wl:wl-shm.create-pool :pool)
                             (wl:wl-shm-pool.create-buffer :buffer)
                             (wl:wl-shm-pool.destroy :pool-destroy)
                             (wl:wl-buffer.destroy :buffer-destroy)))
               (setf (symbol-function (first spec)) (record (second spec))))
             (dolist (fn '(message request-manage-dirty))
               (setf (symbol-function fn)
                     (lambda (&rest args) (declare (ignore args)) nil)))
             (setf *compositor* :fake-compositor
                   *shm* :fake-shm
                   *wm-proxy* :fake-wm))
           (target ()
             (multiple-value-list (frame-outline-target)))
           (rect ()
             (rest (rest (target))))
           (fresh-world ()
             (setf *windows* (make-hash-table)
                   *outputs* (make-hash-table)
                   *output-workspace* (make-hash-table)
                   *window-workspace* (make-hash-table)
                   *minimized-windows* (make-hash-table)
                   *frame-trees* (make-hash-table :test 'equal)
                   *current-frames* (make-hash-table :test 'equal)
                   *scroll-states* (make-hash-table :test 'equal))
             (clrhash *frame-outlines*)
             (setf calls '())))
    (macrolet ((check (name actual expected)
                 `(handler-case (ok ,name ,actual ,expected)
                    (error (e)
                      (incf fail)
                      (format t "~&FAIL: ~A (error ~A)~%" ,name e)))))

      ;; --- theme settings ---
      (configure '(:theme (:focused-border "#7aa2f7")))
      (check "default: on, focused-border colour, width 2"
             (multiple-value-list (frame-outline-style))
             '(#x7a #xa2 #xf7 2))
      (configure '(:theme (:frame-outline "#00ffff" :frame-outline-width 3)))
      (check "configured colour and width"
             (multiple-value-list (frame-outline-style))
             '(0 255 255 3))
      (check "configure keeps the sibling theme keys"
             (config-getf '(:theme) :focused-border)
             "#7aa2f7")
      (configure '(:theme (:frame-outline nil)))
      (check ":frame-outline nil switches it off"
             (multiple-value-list (frame-outline-style))
             '(nil))
      (configure '(:theme (:frame-outline t :frame-outline-width 0)))
      (check "width 0 switches off the ring around a frame with a window"
             (multiple-value-list (frame-outline-style))
             '(nil))
      (configure '(:theme (:frame-outline t :frame-outline-width 2)))
      (check ":frame-outline t uses the focused-border colour"
             (multiple-value-list (frame-outline-style))
             '(#x7a #xa2 #xf7 2))

      ;; --- empty focused frame colour ---
      (check "the default config declares the empty-frame colour"
             (config-getf '(:theme) :frame-outline-empty :default :absent)
             "#ff9e64")
      (check "the default config declares the empty-frame width"
             (config-getf '(:theme) :frame-outline-empty-width :default :absent)
             1)
      (check "empty frame: orange, 1 px by default"
             (multiple-value-list (frame-outline-style t))
             '(#xff #x9e #x64 1))
      (check "occupied frame: the normal outline colour and width"
             (multiple-value-list (frame-outline-style nil))
             '(#x7a #xa2 #xf7 2))
      (configure '(:theme (:frame-outline-empty "#00ff00")))
      (check "configured empty-frame colour"
             (multiple-value-list (frame-outline-style t))
             '(0 255 0 1))
      (configure '(:theme (:frame-outline-empty-width 3)))
      (check "configured empty-frame width"
             (multiple-value-list (frame-outline-style t))
             '(0 255 0 3))
      (check "configured empty-frame width: occupied keeps its width"
             (multiple-value-list (frame-outline-style nil))
             '(#x7a #xa2 #xf7 2))
      (configure '(:theme (:frame-outline-empty-width nil)))
      (check ":frame-outline-empty-width nil: the :frame-outline-width"
             (multiple-value-list (frame-outline-style t))
             '(0 255 0 2))
      (configure '(:theme (:frame-outline-empty-width 1)))
      (configure '(:theme (:frame-outline-empty nil)))
      (check ":frame-outline-empty nil: the focused-border colour"
             (multiple-value-list (frame-outline-style t))
             '(#x7a #xa2 #xf7 1))
      (configure '(:theme (:frame-outline "#00ffff")))
      (check ":frame-outline-empty nil: the :frame-outline colour"
             (multiple-value-list (frame-outline-style t))
             '(0 255 255 1))
      (configure '(:theme (:frame-outline nil :frame-outline-empty "#ff9e64")))
      (check "outline off: off for empty frames too"
             (multiple-value-list (frame-outline-style t))
             '(nil))
      (configure '(:theme (:frame-outline t)))

      ;; --- which frame and output ---
      (fresh-world)
      (stub-protocol)
      (let* ((out1 (make-instance 'rhizome-output :proxy :fo-out1
                                                  :x 0 :y 0
                                                  :width 1920 :height 1080))
             (out2 (make-instance 'rhizome-output :proxy :fo-out2
                                                  :x 1920 :y 0
                                                  :width 1280 :height 800))
             (t1 (make-instance 'rhizome-window :proxy :fo-t1))
             (t2 (make-instance 'rhizome-window :proxy :fo-t2)))
        (setf (gethash :fo-out1 *outputs*) out1
              (gethash :fo-out2 *outputs*) out2
              (gethash :fo-t1 *windows*) t1
              (gethash :fo-t2 *windows*) t2)
        (let ((head (frame-outline-output)))
          (check "outline output is the output frame commands act on"
                 (eq head (first (all-outputs)))
                 t)
          (check "empty single frame: outline frames the whole content area"
                 (rect)
                 (list (output-x head) (output-y head)
                       (output-width head) (output-height head)))
          (check "target output is the commands' output"
                 (eq (first (target)) head)
                 t))
        ;; Two frames on out1, t1 left, t2 right, t2 focused
        (dolist (win (list t1 t2))
          (setf (window-output win) out1)
          (assign-window-workspace win 1))
        (setf *outputs* (make-hash-table))
        (setf (gethash :fo-out1 *outputs*) out1
              (gethash :fo-out2 *outputs*) out2)
        (set-workspace-tree out1 1 '((0 0 960 1080) (960 0 960 1080))
                            (list t1 t2))
        (setf (window-focused-p t2) t)
        (check "occupied focused frame: the focused window's frame"
               (rect) '(960 0 960 1080))
        (check "target frame is current-frame-for"
               (eq (second (target)) (current-frame-for out1 1))
               t)
        ;; Frame focus moves left (the fnext/fother analogue)
        (focus-frame-direction out1 1 :left)
        (setf (window-focused-p t2) nil
              (window-focused-p t1) t)
        (check "after frame focus moves: the left frame"
               (rect) '(0 0 960 1080))
        ;; Split the current (left) frame: focus stays on the
        ;; original half; frame focus then moves to the new, empty half
        (setf (window-focused-p t1) nil)
        (split-current-frame out1 1 :vertical)
        (check "after split: the original half"
               (rect) '(0 0 960 540))
        (focus-frame-direction out1 1 :down)
        (check "frame focus down: the new empty frame"
               (rect) '(0 540 960 540))
        (check "the new frame is empty"
               (frame-windows (second (target))) nil)
        ;; Remove that split: the sibling takes the parent's rect
        (remove-current-split out1 1)
        (check "after remove: the merged frame"
               (rect) '(0 0 960 1080))
        ;; Output offset: a frame on the second output
        (dolist (win (list t1 t2))
          (setf (window-output win) out2))
        (setf *outputs* (make-hash-table))
        (setf (gethash :fo-out2 *outputs*) out2
              (gethash :fo-out1 *outputs*) out1)
        (set-workspace-tree out2 1 '((0 0 640 800) (640 0 640 800))
                            (list t1 t2))
        (setf (window-focused-p t2) t)
        (check "frame on an output at x 1920: global coordinates"
               (rect) '(2560 0 640 800))
        (setf (window-focused-p t2) nil)
        ;; Bar reservation shifts the frame down
        (configure '(:bar (:enabled t :height 20 :margin 8)))
        (check "bar reservation offsets y"
               (rect) (list 1920 36 640 800))
        (configure '(:bar (:enabled nil)))
        ;; Fullscreen hides it
        (setf (window-fullscreen-p t2) t)
        (check "fullscreen window on the output hides the outline"
               (target) '(nil))
        (setf (window-fullscreen-p t2) nil)
        ;; A minimized fullscreen window does not
        (setf (window-fullscreen-p t1) t
              (window-minimized-p t1) t)
        (check "minimized fullscreen window does not hide it"
               (not (null (first (target)))) t)
        (setf (window-fullscreen-p t1) nil
              (window-minimized-p t1) nil)
        ;; A fullscreen window on another workspace does not
        (assign-window-workspace t1 2)
        (setf (window-fullscreen-p t1) t)
        (check "fullscreen window on another workspace does not hide it"
               (not (null (first (target)))) t)
        (setf (window-fullscreen-p t1) nil)
        (assign-window-workspace t1 1)
        ;; Scroll ribbon: frames do not apply
        (scroll-enter out2 1)
        (check "scroll workspace hides the outline" (target) '(nil))
        (scroll-exit out2 1)
        (set-workspace-tree out2 1 '((0 0 640 800) (640 0 640 800))
                            (list t1 t2))
        (check "back to frames: outline returns"
               (not (null (first (target)))) t)
        ;; Floating workspace: frames do not apply
        (setf (gethash (frame-key out2 1) *workspace-types*) :floating)
        (check "floating workspace hides the outline" (target) '(nil))
        (remhash (frame-key out2 1) *workspace-types*)
        ;; Switched off
        (configure '(:theme (:frame-outline nil)))
        (check "switched off: no target" (target) '(nil))
        (configure '(:theme (:frame-outline t)))

        ;; --- ring pixels ---
        (let ((state (frame-outline-draw (list) 10 8 2 0 255 255)))
          (flet ((px (x y) (get-pixel-argb (getf state :ptr) 10 8 x y)))
            (check "ring: top-left corner in colour" (px 0 0) #xff00ffff)
            (check "ring: inner edge of the band" (px 1 4) #xff00ffff)
            (check "ring: bottom-right corner" (px 9 7) #xff00ffff)
            (check "ring: just inside the band is clear" (px 2 2) 0)
            (check "ring: centre is clear" (px 5 4) 0))
          ;; Same area, new shape: a fresh buffer with the new stride
          (setf calls '())
          (setf state (frame-outline-draw state 8 10 2 0 255 255))
          (check "reshape at equal area: a new buffer"
                 (length (calls-of :buffer)) 1)
          (check "reshape: the buffer has the new width and stride"
                 (rest (rest (rest (first (calls-of :buffer)))))
                 '(8 10 32 :argb8888))
          (check "reshape: bottom-right corner in colour"
                 (get-pixel-argb (getf state :ptr) 8 10 7 9) #xff00ffff)
          (frame-outline-free state))

        ;; --- render pass ---
        (setf calls '())
        (clrhash *frame-outlines*)
        (setf (window-focused-p t2) t)
        (frame-outline-render-pass)
        (check "a shell surface only for the outlined output"
               (length (calls-of :shell)) 1)
        (check "the surface takes an empty input region"
               (length (calls-of :input-region)) 1)
        (check "one mapped outline: one buffer attached"
               (count-if #'third (calls-of :attach)) 1)
        (check "the outline sits at the bottom of the render list"
               (length (calls-of :bottom)) 1)
        (check "positioned at the focused frame"
               (rest (rest (first (calls-of :position))))
               (subseq (rect) 0 2))
        (check "commits are synced to the render sequence"
               (length (calls-of :sync)) (length (calls-of :commit)))
        (check "only the focused output's outline is mapped"
               (list (getf (gethash out2 *frame-outlines*) :mapped)
                     (gethash out1 *frame-outlines*))
               '(t nil))
        ;; An unchanged pass draws nothing
        (setf calls '())
        (frame-outline-render-pass)
        (check "unchanged pass: no new buffer or commit"
               (list (length (calls-of :buffer)) (length (calls-of :commit)))
               '(0 0))
        ;; Same size, new place: moved, not redrawn
        (setf (window-focused-p t2) nil
              (window-focused-p t1) t)
        (setf calls '())
        (frame-outline-render-pass)
        (check "focus to a same-size frame: moved without a redraw"
               (list (length (calls-of :commit))
                     (rest (rest (first (calls-of :position)))))
               (list 0 (subseq (rect) 0 2)))
        (check "the two frames differ in position"
               (equal (subseq (rect) 0 2)
                      (list (frame-x (window-frame t2))
                            (frame-y (window-frame t2))))
               nil)
        ;; Colour change redraws
        (configure '(:theme (:frame-outline "#ff0000")))
        (setf calls '())
        (frame-outline-render-pass)
        (check "colour change: one redraw"
               (length (calls-of :commit)) 1)
        (check "colour change: same size reuses the buffer"
               (length (calls-of :buffer)) 0)
        ;; Fullscreen unmaps (null buffer attach)
        (setf (window-fullscreen-p t1) t)
        (setf calls '())
        (frame-outline-render-pass)
        (check "fullscreen: outline unmapped with a null buffer"
               (mapcar #'third (calls-of :attach)) '(nil))
        (setf (window-fullscreen-p t1) nil)
        (setf calls '())
        (frame-outline-render-pass)
        (check "fullscreen ends: outline mapped again"
               (count-if #'third (calls-of :attach)) 1)
        ;; Output removal destroys that output's outline
        (remhash :fo-out2 *outputs*)
        (setf calls '())
        (frame-outline-render-pass)
        (check "removed output: its shell surface destroyed"
               (length (calls-of :shell-destroy)) 1)
        (check "removed output: state dropped"
               (gethash out2 *frame-outlines*) nil)
        (check "the outline moves to the remaining output"
               (getf (gethash out1 *frame-outlines*) :mapped) t))

      ;; --- empty/occupied transition in the render pass ---
      (fresh-world)
      (stub-protocol)
      (configure '(:theme (:frame-outline t :focused-border "#7aa2f7"
                           :frame-outline-empty "#ff9e64")))
      (let ((out (make-instance 'rhizome-output :proxy :fe-out
                                                :x 0 :y 0
                                                :width 800 :height 600))
            (win (make-instance 'rhizome-window :proxy :fe-win)))
        (setf (gethash :fe-out *outputs*) out)
        (flet ((ring-pixel ()
                 (let ((state (gethash out *frame-outlines*)))
                   (get-pixel-argb (getf state :ptr) (getf state :w)
                                   (getf state :h) 0 0)))
               (ring-width ()
                 ;; Width as drawn, and the first pixel inside the ring
                 ;; left clear
                 (let ((state (gethash out *frame-outlines*)))
                   (list (car (last (getf state :drawn)))
                         (get-pixel-argb (getf state :ptr) (getf state :w)
                                         (getf state :h) 1 1))))
               (frame ()
                 (current-frame-for out (current-workspace out))))
          (check "a frame with no window is empty"
                 (frame-outline-empty-p (frame)) t)
          (frame-outline-render-pass)
          (check "empty focused frame: the ring is the empty colour"
                 (ring-pixel) #xffff9e64)
          (check "empty focused frame: the ring is 1 px wide"
                 (ring-width) '(1 0))
          ;; A window arrives in the focused frame
          (setf (gethash :fe-win *windows*) win
                (window-output win) out)
          (assign-window-workspace win (current-workspace out))
          (frame-push-window win (frame))
          (check "a frame holding a window is not empty"
                 (frame-outline-empty-p (frame)) nil)
          (setf calls '())
          (frame-outline-render-pass)
          (check "window arrives: one redraw"
                 (length (calls-of :commit)) 1)
          (check "window arrives: the ring is the normal colour"
                 (ring-pixel) #xff7aa2f7)
          (check "window arrives: the ring is the normal width"
                 (ring-width) '(2 #xff7aa2f7))
          ;; Minimized, the window leaves the frame showing nothing
          (setf (window-minimized-p win) t)
          (check "a frame holding only a minimized window is empty"
                 (frame-outline-empty-p (frame)) t)
          (setf (window-minimized-p win) nil)
          ;; The window leaves the focused frame
          (frame-remove-window win)
          (setf calls '())
          (frame-outline-render-pass)
          (check "window leaves: one redraw"
                 (length (calls-of :commit)) 1)
          (check "window leaves: the ring is the empty colour again"
                 (ring-pixel) #xffff9e64)
          (check "window leaves: the ring is 1 px again"
                 (ring-width) '(1 0))
          (setf calls '())
          (frame-outline-render-pass)
          (check "unchanged empty frame: no redraw"
                 (length (calls-of :commit)) 0))))

    (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
    (unless (zerop fail)
      (uiop:quit 1))))
