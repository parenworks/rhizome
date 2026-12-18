;;; Tests for the active-screen bar (bar.lisp): under (:bar
;;; :active-screen t) with more than one output, the bar of the output
;;; holding keyboard focus takes the :bar-background-active body and a
;;; 1.5 px :bar-outline-active outline, with no 2 px underline strip.
;;; With (:bar :active-glow t) as well, it takes a glow outside the
;;; body on a padded surface. Every other bar, every bar with the
;;; setting off, and the bar of a single output take the inactive
;;; background and the 1 px :bar-border hairline, with no glow. Also
;;; covers:
;;;   - the theme elements and the outline widths;
;;;   - the surface padding: inside the band the bar reserves, pointer
;;;     input limited to the body, and pointer events mapped to body
;;;     coordinates;
;;;   - the unpadded path, whose surface requests and paint match the
;;;     plain rounded or full-strip bar, with transparent corners
;;;     whatever the static cache held;
;;;   - the cache of the static layers;
;;;   - the glow off by default, and the underline strip drawn only
;;;     with the active screen off.
;;; The outline widths, the two bodies, the cache, and the underline
;;; strip each carry a control check. Text drawing, surface requests,
;;; and the snapshot are stubbed; pixels are drawn into private
;;; buffers. No compositor and no bar process.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Bar off first: the configure calls below must never spawn a bar process.
(configure '(:bar (:enabled nil)))

(defvar *as-pass* 0)
(defvar *as-fail* 0)

(defun as-ok (name actual expected)
  (if (equal actual expected)
      (progn (incf *as-pass*) (format t "~&PASS: ~A~%" name))
      (progn (incf *as-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%" name actual expected))))

(defmacro as-case (name &body body)
  "Run BODY; an error in it is recorded as a failure of NAME."
  `(handler-case (progn ,@body)
     (error (e)
       (incf *as-fail*)
       (format t "~&FAIL: ~A (error: ~A)~%" ,name e))))

(defparameter *as-bar*
  '(:enabled nil :height 34 :margin 8 :corner-radius 10 :opacity 1.0
    :modules (:left (:workspaces) :center () :right ()))
  "The :bar group every case starts from: opaque, so a pixel's colour
is the element's colour unscaled.")

(defun as-config (&optional bar-overrides other-groups)
  "Set *config* to the defaults with *as-bar* and BAR-OVERRIDES merged
into :bar and the plist OTHER-GROUPS over the rest."
  (setf *config* (merge-plist (default-config)
                              (merge-plist
                               (list :bar (merge-plist *as-bar* bar-overrides))
                               other-groups)))
  (clear-theme-cache))

(defun as-rgb-list (element)
  "ELEMENT's colour as the list (R G B)."
  (multiple-value-list (theme-rgb element)))

(defun as-pixel (ptr width x y)
  "The ARGB pixel (X Y) of a WIDTH-wide buffer."
  (cffi:mem-aref ptr :uint32 (+ x (* y width))))

(defun as-alpha (ptr width x y)
  "The alpha byte of pixel (X Y) in a WIDTH-wide buffer."
  (ldb (byte 8 24) (as-pixel ptr width x y)))

(defun as-rgb (ptr width x y)
  "The premultiplied (R G B) of pixel (X Y) in a WIDTH-wide buffer."
  (let ((p (as-pixel ptr width x y)))
    (list (ldb (byte 8 16) p) (ldb (byte 8 8) p) (ldb (byte 8 0) p))))

(defun as-buffers-equal-p (a b count)
  "True when the first COUNT pixels of buffers A and B are equal."
  (loop for i below count
        always (= (cffi:mem-aref a :uint32 i) (cffi:mem-aref b :uint32 i))))

(defmacro with-as-stubs ((&rest bindings) &body body)
  "Run BODY with each (NAME FUNCTION) of BINDINGS installed as NAME's
function, restoring the previous definitions afterwards."
  (let ((saved (gensym "SAVED")))
    `(let ((,saved (list ,@(loop for (name) in bindings
                                 collect `(cons ',name
                                                (symbol-function ',name))))))
       (unwind-protect
            (progn
              ,@(loop for (name function) in bindings
                      collect `(setf (symbol-function ',name) ,function))
              ,@body)
         (loop for (name . function) in ,saved
               do (setf (symbol-function name) function))))))

;;; --- Stubs ---

(defparameter *as-two-heads*
  '(:workspace 1 :workspace-count 3 :occupied (1)
    :focused-output 10 :output-workspaces ((10 . 1) (11 . 1)))
  "Two outputs, registry names 10 and 11; 10 holds keyboard focus.")

(defparameter *as-one-head*
  '(:workspace 1 :workspace-count 3 :occupied (1)
    :focused-output 10 :output-workspaces ((10 . 1)))
  "One output, registry name 10, holding keyboard focus.")

(defvar *as-snapshot* *as-two-heads*
  "What the stubbed bar-snapshot returns.")

(defvar *as-commands* nil
  "Shell commands the bar ran, newest first.")

(setf (symbol-function 'bar-run-command)
      (lambda (command) (push command *as-commands*)))

(setf (symbol-function 'bar-snapshot) (lambda () *as-snapshot*)
      (symbol-function 'bar-draw-text)
      (lambda (&rest args) (declare (ignore args)) nil)
      (symbol-function 'bar-text-width)
      (lambda (text &key bold) (declare (ignore bold)) (* 8 (length text)))
      (symbol-function 'font-line-height) (lambda () 16))
(dolist (name '(wl:wl-surface.attach wl:wl-surface.damage
                wl:wl-surface.commit))
  (setf (symbol-function name)
        (lambda (&rest args) (declare (ignore args)) nil)))

;;; --- Bars, as bar-open-surface sets them up ---

(defconstant +as-width+ 400)
(defconstant +as-height+ 34)

(defun as-ostate (registry-name pad)
  "A mapped bar state for the output with REGISTRY-NAME: a +as-width+
wide surface padded by PAD around a +as-height+ px body, with a zeroed
pixel buffer."
  (let ((ostate (make-hash-table))
        (width (+ +as-width+ (* 2 pad)))
        (height (+ +as-height+ (* 2 pad))))
    (setf (gethash :registry-name ostate) registry-name
          (gethash :surface ostate) registry-name
          (gethash :pad ostate) pad
          (gethash :width ostate) width
          (gethash :height ostate) height
          (gethash :shm-ptr ostate)
          (cffi:foreign-alloc :uint32 :count (* width height)
                                      :initial-element 0)
          (gethash :mapped ostate) t)
    ostate))

(defun as-free (ostate)
  "Release OSTATE's buffers."
  (when (fboundp 'bar-free-static)
    (funcall 'bar-free-static ostate))
  (cffi:foreign-free (gethash :shm-ptr ostate)))

(defun as-spec (ostate key)
  "KEY of the static spec OSTATE's bar was last painted from."
  (getf (gethash :static-spec ostate) key '%none))

(defun as-pad-lit-p (ostate)
  "True when any pixel outside OSTATE's body, in its pad, is not
transparent."
  (let* ((pad (gethash :pad ostate))
         (w (gethash :width ostate))
         (h (gethash :height ostate))
         (ptr (gethash :shm-ptr ostate)))
    (loop for y below h
          thereis (loop for x below w
                        thereis (and (or (< x pad) (>= x (- w pad))
                                         (< y pad) (>= y (- h pad)))
                                     (plusp (as-alpha ptr w x y)))))))

(defun as-body-rgb (ostate)
  "The colour of OSTATE's body midway down, near its right end, where
no module draws."
  (let ((pad (gethash :pad ostate)))
    (as-rgb (gethash :shm-ptr ostate) (gethash :width ostate)
            (+ pad +as-width+ -40) (+ pad (floor +as-height+ 2)))))

(defun as-pad-alpha-sum (ostate)
  "The sum of the alpha bytes of OSTATE's pad pixels."
  (let* ((pad (gethash :pad ostate))
         (w (gethash :width ostate))
         (h (gethash :height ostate))
         (ptr (gethash :shm-ptr ostate)))
    (loop for y below h
          sum (loop for x below w
                    when (or (< x pad) (>= x (- w pad))
                             (< y pad) (>= y (- h pad)))
                      sum (as-alpha ptr w x y)))))

(defun as-window-top (margin height)
  "The first row of the window area under a bar of HEIGHT with MARGIN:
the margin above the bar, the bar, and the margin below it."
  (+ (* 2 margin) height))

;;; --- Theme elements ---

(as-case "elements"
  (as-config)
  (as-ok "the active bar background is tokyo-night's #392e7a"
         (theme-color :bar-background-active) "#392e7a")
  (as-ok "the inactive bar background follows :bar-background"
         (theme-color :bar-background-inactive) (theme-color :bar-background))
  (as-ok ":screen-active-edge follows :border-focused"
         (theme-color :screen-active-edge) (theme-color :border-focused))
  (as-ok ":bar-outline-active follows :screen-active-edge"
         (theme-color :bar-outline-active) (theme-color :screen-active-edge))
  (as-config nil '(:theme (:elements (:bar-background-active "#444444"
                                      :bar-background-inactive "#111111"))))
  (as-ok "a theme element sets the active background"
         (theme-color :bar-background-active) "#444444")
  (as-ok "a theme element sets the inactive background"
         (theme-color :bar-background-inactive) "#111111")
  (as-config '(:background-active "#444444" :background-inactive "#111111"))
  (as-ok "(:bar :background-active) and (:bar :background-inactive) set nothing"
         (list (theme-color :bar-background-active)
               (theme-color :bar-background-inactive))
         (list "#392e7a" (theme-color :bar-background)))
  (as-ok "neither is reported as a colour key"
         (deprecated-colour-keys-in
          '(:bar (:background-active "#444444"
                  :background-inactive "#111111")))
         nil)
  (as-config '(:background "#222222"))
  (as-ok "the inactive background takes (:bar :background)"
         (theme-color :bar-background-inactive) "#222222")
  (as-config nil '(:theme (:elements (:screen-active-edge "#00ff00"))))
  (as-ok "a theme element sets :screen-active-edge and the outline follows it"
         (list (theme-color :screen-active-edge)
               (theme-color :bar-outline-active))
         '("#00ff00" "#00ff00"))
  (as-config nil '(:theme (:elements (:bar-outline-active "#ffcc00"))))
  (as-ok "a theme element sets :bar-outline-active"
         (theme-color :bar-outline-active) "#ffcc00"))

;;; --- Outline widths ---

(as-case "outline widths"
  (as-config '(:active-screen t))
  (as-ok "the active bar takes a 1.5 px outline and the inactive 1 px"
         (list (getf (bar-static-spec 400 34 0 t) :outline-width)
               (getf (bar-static-spec 400 34 0 nil) :outline-width))
         '(1.5 1))
  (as-config '(:active-screen t :corner-radius 0))
  (as-ok "control: with no corner radius only the active bar has an outline"
         (list (getf (bar-static-spec 400 34 0 t) :outline-width)
               (getf (bar-static-spec 400 34 0 nil) :outline-width))
         '(1.5 0))
  (as-config))

;;; --- Which bar is active ---

(as-case "predicate"
  (flet ((active-on (registry-name)
           (let ((*bar-render-registry-name* registry-name))
             (bar-ostate-active-p))))
    (as-config '(:active-screen t))
    (setf *as-snapshot* *as-two-heads*)
    (as-ok "two outputs: the focused output's bar is active"
           (active-on 10) t)
    (as-ok "two outputs: the other bar is inactive" (active-on 11) nil)
    (setf *as-snapshot* *as-one-head*)
    (as-ok "one output: its bar is inactive" (active-on 10) nil)
    (setf *as-snapshot* *as-two-heads*)
    (as-config)
    (as-ok "unset: the focused output's bar is inactive" (active-on 10) nil)
    (as-config '(:active-screen nil))
    (as-ok "NIL: the focused output's bar is inactive" (active-on 10) nil)))

;;; --- Surface padding ---

(as-case "padding"
  (as-config)
  (as-ok "unset: no padding" (bar-glow-pad) 0)
  (as-config '(:active-screen t :active-glow t))
  (as-ok "margin 8: a 7 px glow on a surface padded by 8"
         (list (bar-glow-radius) (bar-glow-pad)) '(7 8))
  (as-config '(:active-screen t :active-glow t :margin 20))
  (as-ok "margin 20: the default 8 px glow, padded by 9"
         (list (bar-glow-radius) (bar-glow-pad)) '(8 9))
  (as-config '(:active-screen t :active-glow t :margin 20
               :active-glow-radius 30))
  (as-ok "the radius is clamped to 12" (bar-glow-radius) 12)
  (as-config '(:active-screen t :active-glow t :margin 20
               :active-glow-radius 1))
  (as-ok "and to 4" (bar-glow-radius) 4)
  (as-config '(:active-screen t :active-glow t :margin 4
               :active-glow-radius 12))
  (as-ok "margin 4: the radius is clamped to 3, the pad to the margin"
         (list (bar-glow-radius) (bar-glow-pad)) '(3 4))
  (as-config '(:active-screen t :active-glow t :margin 1))
  (as-ok "margin 1: no glow and no padding"
         (list (bar-glow-radius) (bar-glow-pad)) '(0 0))
  (as-config '(:active-screen t :active-glow t :margin 0))
  (as-ok "margin 0: no glow and no padding"
         (list (bar-glow-radius) (bar-glow-pad)) '(0 0))
  (as-config '(:active-screen t :active-glow nil))
  (as-ok "(:bar :active-glow nil) turns the glow and its padding off"
         (bar-glow-pad) 0)
  (multiple-value-bind (side surface-height zone)
      (bar-surface-geometry 34 8 8)
    (as-ok "the surface grows by the pad on every side" surface-height 50)
    (as-ok "the body keeps its place: side margin + pad = margin"
           (+ side 8) 8)
    (as-ok "the reserved area is unchanged: top margin + zone = 3 margins + height"
           (+ side zone) (+ (* 3 8) 34)))
  (multiple-value-bind (side surface-height zone)
      (bar-surface-geometry 34 8 0)
    (as-ok "unpadded: side margin 8, height 34, zone 50"
           (list side surface-height zone) (list 8 34 (+ 16 34))))
  (let ((ostate (make-hash-table)))
    (setf (gethash :pad ostate) 9)
    (as-ok "a pointer at surface x 20 is body x 11" (bar-body-x ostate 20) 11)))

(as-case "padding stays in the band"
  (dolist (case '((nil 8 "the default margin and radius")
                  ((:active-glow-radius 12) 8 "radius 12, margin 8")
                  ((:active-glow-radius 12 :margin 4) 4 "radius 12, margin 4")
                  ((:margin 0) 0 "margin 0")))
    (destructuring-bind (overrides margin label) case
      (as-config (append '(:active-screen t :active-glow t) overrides))
      (multiple-value-bind (side surface-height zone)
          (bar-surface-geometry 34 margin (bar-glow-pad))
        (declare (ignore zone))
        (as-ok (format nil "~A: the surface ends above the window area" label)
               (<= (+ side surface-height) (as-window-top margin 34))
               t)
        (as-ok (format nil "~A: no margin is negative" label)
               (>= side 0)
               t)))))

(as-case "configure and input region"
  (let ((ostate (make-hash-table))
        (regions '())
        (input nil))
    (setf (gethash :pad ostate) 8
          (gethash :surface ostate) :bar-surface
          (gethash :compositor ostate) :compositor)
    (as-config '(:active-screen t))
    (with-as-stubs
        ((rwm:zwlr-layer-surface-v1.ack-configure
          (lambda (&rest args) (declare (ignore args)) nil))
         (bar-ensure-shm (lambda (&rest args) (declare (ignore args)) t))
         (bar-render (lambda (&rest args) (declare (ignore args)) nil))
         (wl:wl-compositor.create-region
          (lambda (compositor) (declare (ignore compositor)) :region))
         (wl:wl-region.add
          (lambda (region x y w h)
            (declare (ignore region))
            (push (list x y w h) regions)))
         (wl:wl-surface.set-input-region
          (lambda (surface region) (setf input (list surface region))))
         (wl:wl-region.destroy
          (lambda (region) (declare (ignore region)) nil)))
      (bar-layer-surface-handler ostate :layer :configure (list 1 1920 0)))
    (as-ok "a configure sizes the surface as the body plus its pad"
           (list (gethash :width ostate) (gethash :height ostate))
           '(1920 50))
    (as-ok "the pointer input region is the body only"
           regions '((8 8 1904 34)))
    (as-ok "and it is set on the bar's surface"
           input '(:bar-surface :region))))

(as-case "surface requests"
  (let ((margins nil) (zone nil) (size nil))
    (flet ((open-one ()
             (let ((state (make-hash-table))
                   (output (make-symbol "OUTPUT")))
               (setf (gethash :compositor state) :compositor
                     (gethash :layer-shell state) :layer-shell
                     (gethash :shm state) :shm)
               (let ((ostate (bar-open-surface state output)))
                 (remhash output *bar-output-states*)
                 (remhash (gethash :surface ostate) *bar-surface-states*)
                 ostate))))
      (with-as-stubs
          ((wl:wl-compositor.create-surface
            (lambda (&rest args) (declare (ignore args))
              (make-symbol "SURFACE")))
           (rwm:zwlr-layer-shell-v1.get-layer-surface
            (lambda (&rest args) (declare (ignore args))
              (make-instance 'wl:wl-proxy)))
           (rwm:zwlr-layer-surface-v1.set-anchor
            (lambda (&rest args) (declare (ignore args)) nil))
           (rwm:zwlr-layer-surface-v1.set-keyboard-interactivity
            (lambda (&rest args) (declare (ignore args)) nil))
           (rwm:zwlr-layer-surface-v1.set-margin
            (lambda (surface top right bottom left)
              (declare (ignore surface))
              (setf margins (list top right bottom left))))
           (rwm:zwlr-layer-surface-v1.set-exclusive-zone
            (lambda (surface value) (declare (ignore surface))
              (setf zone value)))
           (rwm:zwlr-layer-surface-v1.set-size
            (lambda (surface w h) (declare (ignore surface))
              (setf size (list w h)))))
        (as-config '(:active-screen nil))
        (let ((ostate (open-one)))
          (as-ok "active screen off: the unpadded requests"
                 (list margins zone size (gethash :pad ostate)
                       (gethash :height ostate))
                 '((8 8 0 8) 50 (0 34) 0 34)))
        (as-config '(:active-screen t))
        (let ((ostate (open-one)))
          (as-ok "active screen on, glow unset: the unpadded requests"
                 (list margins zone size (gethash :pad ostate)
                       (gethash :height ostate))
                 '((8 8 0 8) 50 (0 34) 0 34)))
        (as-config '(:active-screen t :active-glow t))
        (let ((ostate (open-one)))
          (as-ok "active screen and glow on: the body keeps its place, the zone its end"
                 (list margins zone size (gethash :pad ostate)
                       (gethash :height ostate))
                 '((0 0 0 0) 58 (0 50) 8 50)))))))

;;; --- The unpadded path ---

(as-case "active screen off paints the unpadded bar"
  (dolist (radius '(10 0))
    (as-config (list :active-screen nil :corner-radius radius :opacity 0.9))
    (let* ((w 400) (h 34)
           (static (cffi:foreign-alloc :uint32 :count (* w h)
                                               :initial-element 0))
           (classic (cffi:foreign-alloc :uint32 :count (* w h)
                                                :initial-element 0)))
      (unwind-protect
           (progn
             (bar-paint-static static (bar-static-spec w h 0 nil))
             (multiple-value-bind (r g b) (theme-rgb :bar-background)
               (if (plusp radius)
                   (multiple-value-bind (br bg bb) (theme-rgb :bar-border)
                     (paint-rounded-surface classic w h r g b
                                            :alpha (bar-surface-alpha)
                                            :radius radius
                                            :border-r br :border-g bg
                                            :border-b bb))
                   (bar-clear classic w h r g b)))
             (as-ok (format nil "radius ~D: the static paint equals the ~A"
                            radius (if (plusp radius)
                                       "rounded surface paint"
                                       "full-strip clear"))
                    (as-buffers-equal-p static classic (* w h))
                    t))
        (cffi:foreign-free static)
        (cffi:foreign-free classic))))
  (as-config))

(as-case "the static paint clears the corners"
  ;; The cache can hold any bytes when it is painted: a reallocated
  ;; buffer holds the heap's old contents. Every pixel outside the
  ;; rounded body must still come out transparent.
  (as-config '(:active-screen nil))
  (setf *as-snapshot* *as-two-heads*)
  (let* ((bar (as-ostate 10 0))
         (w (gethash :width bar))
         (size (* w (gethash :height bar))))
    (unwind-protect
         (progn
           (setf (gethash :static-ptr bar)
                 (cffi:foreign-alloc :uint32 :count size
                                             :initial-element #xFFFFFFFF)
                 (gethash :static-size bar) size)
           (bar-render bar)
           ;; The top corners: the underline strip covers the bottom row
           (as-ok "option off: the corner pixels outside the body are transparent"
                  (list (as-pixel (gethash :shm-ptr bar) w 0 0)
                        (as-pixel (gethash :shm-ptr bar) w (1- w) 0))
                  '(0 0))
           (as-ok "control: the body midway down is painted"
                  (as-body-rgb bar) (as-rgb-list :bar-background-inactive)))
      (as-free bar)))
  (as-config))

;;; --- Rendered bars ---

(defun as-render-pair (bar-overrides snapshot)
  "Render the bars of outputs 10 and 11 under BAR-OVERRIDES and
SNAPSHOT, each padded as bar-open-surface pads it; return them as
(FOCUSED OTHER). The caller frees them."
  (as-config bar-overrides)
  (setf *as-snapshot* snapshot)
  (let ((pad (bar-glow-pad)))
    (let ((focused (as-ostate 10 pad))
          (other (as-ostate 11 pad)))
      (bar-render focused)
      (bar-render other)
      (list focused other))))

(as-case "two outputs, active screen and glow on"
  (destructuring-bind (focused other)
      (as-render-pair '(:active-screen t :active-glow t) *as-two-heads*)
    (unwind-protect
         (progn
           (as-ok "the focused bar's body takes :bar-background-active"
                  (as-spec focused :background)
                  (as-rgb-list :bar-background-active))
           (as-ok "and its pixels show it"
                  (as-body-rgb focused) (as-rgb-list :bar-background-active))
           (as-ok "the focused bar's outline takes :bar-outline-active"
                  (as-spec focused :outline) (as-rgb-list :bar-outline-active))
           (as-ok "the focused bar's outline is 1.5 px wide"
                  (as-spec focused :outline-width) 1.5)
           (as-ok "the focused bar has a glow"
                  (and (as-spec focused :glow) t) t)
           (as-ok "and it lights the pad" (as-pad-lit-p focused) t)
           (as-ok "the other bar's body takes :bar-background-inactive"
                  (as-spec other :background)
                  (as-rgb-list :bar-background-inactive))
           (as-ok "and its pixels show it"
                  (as-body-rgb other) (as-rgb-list :bar-background-inactive))
           (as-ok "the other bar's outline is the :bar-border hairline"
                  (list (as-spec other :outline) (as-spec other :outline-width))
                  (list (as-rgb-list :bar-border) 1))
           (as-ok "the other bar has no glow" (as-spec other :glow) nil)
           (as-ok "and its pad stays clear" (as-pad-lit-p other) nil)
           (as-ok "control: the two bodies differ"
                  (equal (as-body-rgb focused) (as-body-rgb other)) nil)
           (let* ((pad (gethash :pad focused))
                  (w (gethash :width focused))
                  (y (+ pad +as-height+ -1)))
             (as-ok "the focused body's bottom row is its active outline"
                    (as-pixel (gethash :shm-ptr focused) w
                              (+ pad +as-width+ -40) y)
                    (apply #'make-argb (as-rgb-list :bar-outline-active)))))
      (as-free focused)
      (as-free other))))

(as-case "two outputs, active screen off"
  (destructuring-bind (focused other)
      (as-render-pair nil *as-two-heads*)
    (unwind-protect
         (progn
           (as-ok "unset: the surfaces carry no pad"
                  (gethash :pad focused) 0)
           (as-ok "unset: both bodies take :bar-background-inactive"
                  (list (as-spec focused :background)
                        (as-spec other :background))
                  (list (as-rgb-list :bar-background-inactive)
                        (as-rgb-list :bar-background-inactive)))
           (as-ok "unset: both outlines are the :bar-border hairline"
                  (list (as-spec focused :outline-width)
                        (as-spec other :outline-width))
                  '(1 1))
           (as-ok "unset: no glow" (list (as-spec focused :glow)
                                         (as-spec other :glow))
                  '(nil nil)))
      (as-free focused)
      (as-free other))))

(as-case "one output"
  (destructuring-bind (focused other)
      (as-render-pair '(:active-screen t) *as-one-head*)
    (unwind-protect
         (progn
           (as-ok "one output: its bar takes :bar-background-inactive"
                  (as-spec focused :background)
                  (as-rgb-list :bar-background-inactive))
           (as-ok "one output: the hairline outline"
                  (as-spec focused :outline-width) 1)
           (as-ok "one output: no glow, and the pad stays clear"
                  (list (as-spec focused :glow) (as-pad-lit-p focused))
                  '(nil nil)))
      (as-free focused)
      (as-free other))))

(as-case "a bar with no buffer"
  (let ((ostate (make-hash-table)))
    (setf (gethash :registry-name ostate) 10)
    (as-ok "renders nothing and signals nothing before its first configure"
           (handler-case (progn (bar-render ostate) :rendered-nothing)
             (error (e) (princ-to-string e)))
           :rendered-nothing)))

;;; --- Pointer on a padded bar ---

(as-case "pointer on a padded bar"
  (as-config '(:active-screen t :active-glow t
               :modules (:left (:workspaces) :center () :right (:clock)))
             '(:modules (:clock (:format "%Y" :on-click "clock-click"))))
  (setf *as-snapshot* *as-two-heads*)
  (let* ((pad (bar-glow-pad))
         (padded (as-ostate 10 pad))
         (plain (as-ostate 10 0)))
    (unwind-protect
         (progn
           (bar-render plain)
           (bar-render padded)
           (as-ok "the padded bar has a pad" (plusp pad) t)
           (as-ok "padded and unpadded bars give the same hitboxes"
                  (equal (gethash :hitboxes padded) (gethash :hitboxes plain))
                  t)
           (let* ((clock (find :clock (gethash :hitboxes padded) :key #'first))
                  (last-x (1- (third clock))))
             (as-ok "the clock's hitbox ends inside the body"
                    (<= (third clock) +as-width+) t)
             (setf (gethash 10 *bar-surface-states*) padded)
             ;; surface x of the clock's last body column: a hit only
             ;; when the pad is subtracted
             (bar-pointer-event :enter (list 1 10 (+ pad last-x) 20))
             (as-ok "entering over the clock's last column finds the clock"
                    (list *bar-pointer-x* (bar-module-at *bar-pointer-x*))
                    (list last-x :clock))
             (bar-pointer-event :motion (list 2 (+ pad last-x 0.4) 20))
             (as-ok "motion maps to the same body column"
                    (bar-module-at *bar-pointer-x*) :clock)
             (bar-render padded)
             (as-ok "the hover veil is keyed to the clock on that bar"
                    (bar-hover-key) (list padded :clock))
             (setf *as-commands* nil)
             (bar-pointer-event :button (list 3 4 272 :pressed))
             (as-ok "a click there runs the clock's command"
                    *as-commands* '("clock-click"))
             (let ((first-x (reduce #'min (gethash :hitboxes padded)
                                    :key #'second)))
               (as-ok "the first module starts at least a pad into the body"
                      (>= first-x pad) t)
               ;; surface x FIRST-X is body x FIRST-X - PAD, in the body's
               ;; left padding: a hit only when the pad is not subtracted
               (bar-pointer-event :motion (list 5 first-x 20))
               (setf *as-commands* nil)
               (bar-pointer-event :button (list 6 7 272 :pressed))
               (as-ok "a click a pad short of the first module runs nothing"
                      (list (bar-module-at *bar-pointer-x*) *as-commands*)
                      '(nil nil)))))
      (remhash 10 *bar-surface-states*)
      (setf *bar-pointer-ostate* nil
            *bar-pointer-x* nil)
      (as-free padded)
      (as-free plain))))

;;; --- Glow shape ---

(as-case "glow shape"
  (as-config '(:active-screen t :active-glow t :margin 20))
  (let* ((pad (bar-glow-pad))
         (w (+ 200 (* 2 pad))) (h (+ 34 (* 2 pad)))
         (ptr (cffi:foreign-alloc :uint32 :count (* w h) :initial-element 0)))
    (unwind-protect
         (let ((*bar-render-registry-name* 10))
           (setf *as-snapshot* *as-two-heads*)
           (bar-paint-static ptr (bar-static-spec w h pad t))
           (let ((above (loop for y from (1- pad) downto 0
                              collect (as-alpha ptr w (floor w 2) y)))
                 (side (loop for x from (1- pad) downto 0
                             collect (as-alpha ptr w x (floor h 2)))))
             (as-ok (format nil "the glow lights the pad above the body faintly (~S)"
                            above)
                    (< 0 (first above) 50) t)
             (as-ok (format nil "and beside it (~S)" side)
                    (< 0 (first side) 50) t)
             (as-ok "both fall off monotonically"
                    (loop for ramp in (list above side)
                          always (loop for (a b) on ramp while b always (>= a b)))
                    t))
           (as-ok "nothing is clipped at the padded edge: the outer ring is empty"
                  (+ (loop for i below w
                           sum (+ (as-alpha ptr w i 0)
                                  (as-alpha ptr w i (1- h))))
                     (loop for j below h
                           sum (+ (as-alpha ptr w 0 j)
                                  (as-alpha ptr w (1- w) j))))
                  0)
           (as-ok "the glow reaches round the bottom corner"
                  (plusp (as-alpha ptr w (- pad 2) (+ (- h pad) 1))) t)
           (as-ok "brighter there than round the top corner"
                  (> (as-alpha ptr w (- pad 2) (+ (- h pad) 1))
                     (as-alpha ptr w (- pad 2) (- pad 2)))
                  t))
      (cffi:foreign-free ptr))))

(as-case "backlit glow"
  ;; a lit 400x34 body at the default 8 px glow
  (as-config '(:active-screen t :active-glow t :margin 20))
  (setf *as-snapshot* *as-two-heads*)
  (let* ((pad (bar-glow-pad))
         (w (+ +as-width+ (* 2 pad))) (h (+ +as-height+ (* 2 pad)))
         (ptr (cffi:foreign-alloc :uint32 :count (* w h) :initial-element 0)))
    (unwind-protect
         (let ((*bar-render-registry-name* 10))
           (bar-paint-static ptr (bar-static-spec w h pad t))
           (flet ((rows-sum (from below)
                    (loop for y from from below below
                          sum (loop for x below w sum (as-alpha ptr w x y)))))
             (let ((above (rows-sum 0 pad))
                   (under (rows-sum (+ pad +as-height+) h))
                   (x (floor w 2)))
               (as-ok (format nil "the glow under the body is at least 3 times the glow above it (~D, ~D)"
                              under above)
                      (>= under (* 3 above)) t)
               (as-ok "the row under the body is more than twice as bright as the row over it"
                      (> (as-alpha ptr w x (+ pad +as-height+))
                         (* 2 (as-alpha ptr w x (1- pad))))
                      t)))
           (let* ((x (floor w 2))
                  (ramp (loop for y from (+ pad +as-height+) below h
                              collect (as-alpha ptr w x y)))
                  (steps (loop for (a b) on ramp while b collect (- a b))))
             (as-ok (format nil "under the centre the glow falls monotonically (~S)" ramp)
                    (every (lambda (s) (>= s 0)) steps) t)
             (as-ok "no step between adjacent rows under the body exceeds 30"
                    (every (lambda (s) (<= s 30)) steps) t)
             (as-ok "the steps shrink outward, so the fade has no edge"
                    (loop for (s next) on steps while next
                          always (<= next (1+ s)))
                    t)
             (as-ok "the glow reaches 0 at the surface's last row"
                    (car (last ramp)) 0)
             (as-ok "its last lit row is faint"
                    (<= (find-if #'plusp ramp :from-end t) 4) t)))
      (cffi:foreign-free ptr)))
  (as-config))

(as-case "thin active ring"
  (as-config '(:active-screen t :active-glow t :margin 20))
  (setf *as-snapshot* *as-two-heads*)
  (let* ((pad (bar-glow-pad))
         (w (+ +as-width+ (* 2 pad))) (h (+ +as-height+ (* 2 pad)))
         (ptr (cffi:foreign-alloc :uint32 :count (* w h) :initial-element 0)))
    (unwind-protect
         (let ((*bar-render-registry-name* 10)
               (x (floor w 2))
               (bottom (+ pad +as-height+ -1)))
           (bar-paint-static ptr (bar-static-spec w h pad t))
           (let ((edge (as-pixel ptr w x bottom))
                 (inner (as-pixel ptr w x (1- bottom)))
                 (body (as-pixel ptr w x (+ pad (floor +as-height+ 2)))))
             (as-ok "the body's bottom row is full ring"
                    (as-rgb ptr w x bottom) (as-rgb-list :bar-outline-active))
             (as-ok "the row over it is part ring, part body"
                    (list (= inner edge) (= inner body)) '(nil nil))))
      (cffi:foreign-free ptr)))
  (as-config))

(as-case "a glow of radius 0"
  (as-ok "has alpha 0 inside the body's edge"
         (bar-glow-alpha -1.0 0.0 102.0) 0.0)
  (as-ok "and at the edge" (bar-glow-alpha 0.0 0.0 102.0) 0.0))

(as-case "glow work does not grow with the bar's width"
  (as-config '(:active-screen t :active-glow t))
  (setf *as-snapshot* *as-two-heads*)
  (flet ((glow-evaluations (width)
           ;; bar-glow-alpha calls for one static paint of a WIDTH x 34
           ;; lit body on the glow-padded surface
           (let* ((pad (bar-glow-pad))
                  (w (+ width (* 2 pad))) (h (+ 34 (* 2 pad)))
                  (ptr (cffi:foreign-alloc :uint32 :count (* w h)))
                  (real (symbol-function 'bar-glow-alpha))
                  (calls 0))
             (unwind-protect
                  (with-as-stubs ((bar-glow-alpha
                                   (lambda (&rest args)
                                     (incf calls)
                                     (apply real args))))
                    (let ((*bar-render-registry-name* 10))
                      (bar-paint-static ptr (bar-static-spec w h pad t))))
               (cffi:foreign-free ptr))
             calls)))
    (let ((narrow (glow-evaluations 400))
          (wide (glow-evaluations 1600)))
      (as-ok "control: a lit bar evaluates the glow"
             (plusp narrow) t)
      (as-ok (format nil "a 1600 px bar evaluates the glow as often as a 400 px bar (~D, ~D)"
                     narrow wide)
             (= narrow wide) t))))

(defun as-paint-static-every-pixel (ptr spec)
  "Paint SPEC into the buffer at PTR as bar-paint-static does, but
compute the coverage and the glow, with its weighting under the body,
afresh for every pixel. The reference for the reuse in
bar-paint-static."
  (destructuring-bind (&key width height pad radius alpha background outline
                         outline-width glow glow-radius glow-strength
                         &allow-other-keys)
      spec
    (destructuring-bind (br bg bb) background
      (destructuring-bind (orr og ob) outline
        (let ((bw (float (- width (* 2 pad)) 1.0))
              (bh (float (- height (* 2 pad)) 1.0))
              (rad (float radius 1.0))
              (ow (float outline-width 1.0))
              (fpad (float pad 1.0))
              (grad (float glow-radius 1.0))
              (peak (* 255.0 (float (or glow-strength *bar-glow-strength*)
                                    1.0)))
              (body (rounded-surface-pixel 255 0 br bg bb orr og ob alpha))
              (edge (rounded-surface-pixel 255 255 br bg bb orr og ob alpha)))
          (dotimes (y height)
            (let ((cy (- (+ (float y 1.0) 0.5) fpad)))
              (dotimes (x width)
                (let* ((d (rounded-rect-distance
                           (- (+ (float x 1.0) 0.5) fpad) cy bw bh rad))
                       (f (edge-coverage d))
                       (fi (round (* 255 f)))
                       (si (if (plusp ow)
                               (round (* 255 (- f (edge-coverage (+ d ow)))))
                               0))
                       (pixel (cond ((zerop fi) 0)
                                    ((and (= fi 255) (zerop si)) body)
                                    ((and (= fi 255) (= si 255)) edge)
                                    (t (rounded-surface-pixel
                                        fi si br bg bb orr og ob alpha)))))
                  (when (and glow (< fi 255))
                    (let ((ga (min (- 255 (ldb (byte 8 24) pixel))
                                   (round (* (bar-glow-alpha
                                              d grad peak
                                              (bar-glow-below
                                               cy d bh
                                               (max 0.0 (min rad (* 0.5 bw)
                                                             (* 0.5 bh)))))
                                             (- 1.0 f))))))
                      (when (plusp ga)
                        (destructuring-bind (gr gg gb) glow
                          (setf pixel (+ pixel
                                         (make-argb gr gg gb :alpha ga)))))))
                  (put-pixel-argb ptr width height x y pixel))))))))))

(as-case "reused glow pixels match a per-pixel paint"
  (as-config '(:active-screen t :active-glow t))
  (setf *as-snapshot* *as-two-heads*)
  (let ((pad (bar-glow-pad)))
    (as-ok "control: the bar is padded for the glow" (plusp pad) t)
    (dolist (width '(400 1600))
      (dolist (radius '(10 20))
        ;; radius 20 is more than half the 34 px body
        (let* ((w (+ width (* 2 pad))) (h (+ 34 (* 2 pad)))
               (spec (list* :radius radius
                            (let ((*bar-render-registry-name* 10))
                              (bar-static-spec w h pad t))))
               (fast (cffi:foreign-alloc :uint32 :count (* w h)
                                                 :initial-element 0))
               (slow (cffi:foreign-alloc :uint32 :count (* w h)
                                                 :initial-element #xFFFFFFFF)))
          (unwind-protect
               (progn
                 (as-ok (format nil "control: the ~D px, radius ~D spec has a glow"
                                width radius)
                        (and (getf spec :glow) t) t)
                 (bar-paint-static fast spec)
                 (as-paint-static-every-pixel slow spec)
                 (as-ok (format nil "~D px bar, radius ~D: reused pixels match a per-pixel paint"
                                width radius)
                        (as-buffers-equal-p fast slow (* w h)) t))
            (cffi:foreign-free fast)
            (cffi:foreign-free slow)))))))

;;; --- The static cache ---

(as-case "static cache"
  (as-config '(:active-screen t :active-glow t))
  (setf *as-snapshot* *as-two-heads*)
  (let* ((pad (bar-glow-pad))
         (bar (as-ostate 10 pad)))
    (unwind-protect
         (progn
           (bar-render bar)
           (let ((layers (gethash :static-ptr bar))
                 (spec (gethash :static-spec bar))
                 (before *rounded-rect-distance-calls*))
             (bar-render bar)
             (as-ok "the same spec gives the same layers"
                    (list (eq layers (gethash :static-ptr bar))
                          (equal spec (gethash :static-spec bar)))
                    '(t t))
             (as-ok "a redraw with the cache leaves the distance field alone"
                    (- *rounded-rect-distance-calls* before) 0)
             (as-ok "bar-static-layer returns the cached layers for an equal spec"
                    (eq (bar-static-layer bar (copy-tree spec)) layers) t))
           ;; a stronger glow
           (let ((dim (as-pad-alpha-sum bar))
                 (before *rounded-rect-distance-calls*))
             (let ((*bar-glow-strength* 0.8))
               (bar-render bar))
             (as-ok "a glow strength change repaints a stronger glow"
                    (list (> (- *rounded-rect-distance-calls* before) 0)
                          (> (as-pad-alpha-sum bar) dim))
                    '(t t))
             (bar-render bar))
           ;; focus moves to the other output
           (setf *as-snapshot* (list* :focused-output 11 *as-two-heads*))
           (let ((before *rounded-rect-distance-calls*))
             (bar-render bar)
             (as-ok "a focus change repaints the static layers"
                    (> (- *rounded-rect-distance-calls* before) 0) t)
             (as-ok "and the bar now takes the inactive body, without a glow"
                    (list (as-spec bar :background) (as-spec bar :glow)
                          (as-body-rgb bar) (as-pad-lit-p bar))
                    (list (as-rgb-list :bar-background-inactive) nil
                          (as-rgb-list :bar-background-inactive) nil)))
           (let ((*bar-static-cache-enabled* nil)
                 (before *rounded-rect-distance-calls*))
             (bar-render bar)
             (as-ok "control: without the cache a redraw computes the field"
                    (>= (- *rounded-rect-distance-calls* before)
                        (* (gethash :width bar) (gethash :height bar)))
                    t)))
      (setf *as-snapshot* *as-two-heads*)
      (as-free bar))))

;;; --- Glow and underline defaults ---

(as-case "the glow is opt-in"
  (as-config '(:active-screen t))
  (as-ok "active screen on, glow unset: no glow and no padding"
         (list (bar-glow-radius) (bar-glow-pad)) '(0 0))
  (as-config '(:active-screen t :active-glow t :margin 20))
  (as-ok "(:bar :active-glow t): the glow is drawn at radius 8 when it fits"
         (list (bar-glow-radius) (bar-glow-pad)) '(8 9))
  (destructuring-bind (focused other)
      (as-render-pair '(:active-screen t) *as-two-heads*)
    (unwind-protect
         (as-ok "glow unset: the focused bar is lit, unpadded, and has no glow"
                (list (as-spec focused :background) (gethash :pad focused)
                      (as-spec focused :glow))
                (list (as-rgb-list :bar-background-active) 0 nil))
      (as-free focused)
      (as-free other)))
  (destructuring-bind (focused other)
      (as-render-pair '(:active-screen t :active-glow t) *as-two-heads*)
    (unwind-protect
         (as-ok "(:bar :active-glow t): the focused bar has a glow that lights the pad"
                (list (and (as-spec focused :glow) t) (as-pad-lit-p focused))
                '(t t))
      (as-free focused)
      (as-free other))))

(defun as-underline-pixels (ostate)
  "The number of pixels at body columns 0 and 1 of OSTATE's bottom 2
rows that carry the :bar-active-underline colour. The rounded cap
leaves those pixels outside the outline, so only the straight strip
reaches them."
  (let ((pad (gethash :pad ostate))
        (w (gethash :width ostate))
        (argb (multiple-value-bind (r g b) (theme-rgb :bar-active-underline)
                (make-argb r g b))))
    (loop for y from (+ pad +as-height+ -2) below (+ pad +as-height+)
          sum (loop for x from pad below (+ pad 2)
                    count (= (as-pixel (gethash :shm-ptr ostate) w x y) argb)))))

(as-case "the lit bar draws no underline strip"
  (dolist (case '(((:active-screen t) "glow unset")
                  ((:active-screen t :active-glow t) "glow on")))
    (destructuring-bind (overrides label) case
      (destructuring-bind (focused other)
          (as-render-pair overrides *as-two-heads*)
        (unwind-protect
             (as-ok (format nil "active screen on, ~A: no underline strip on either bar"
                            label)
                    (list (as-underline-pixels focused)
                          (as-underline-pixels other))
                    '(0 0))
          (as-free focused)
          (as-free other)))))
  (destructuring-bind (focused other)
      (as-render-pair nil *as-two-heads*)
    (unwind-protect
         (progn
           (as-ok "active screen off: the focused bar carries the underline strip"
                  (as-underline-pixels focused) 4)
           (as-ok "active screen off: the other bar carries none"
                  (as-underline-pixels other) 0))
      (as-free focused)
      (as-free other)))
  (destructuring-bind (focused other)
      (as-render-pair '(:active-underline nil) *as-two-heads*)
    (unwind-protect
         (as-ok "control: (:bar :active-underline nil) draws no strip"
                (as-underline-pixels focused) 0)
      (as-free focused)
      (as-free other))))

(format t "~&=== ~D passed, ~D failed ===~%" *as-pass* *as-fail*)
(uiop:quit (if (zerop *as-fail*) 0 1))
