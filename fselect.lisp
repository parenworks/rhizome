;;; fselect: pick a frame by its label (StumpWM's fselect, C-t f)
;;;
;;; C-t f puts a label on every frame of every visible output that
;;; holds a window, numbered across outputs from left to right and
;;; through each frame tree in layout order, with the characters of
;;; *frame-number-map*. Typing a label focuses that frame and its
;;; window, on whichever output it sits. C-g, Escape, any other key,
;;; and the selection timeout cancel without a change. The timeout is
;;; (:fselect :timeout) seconds, 20 by default; NIL waits for a key.
;;; Empty frames carry a label only under (:frames (:focus-empty t));
;;; picking one clears keyboard focus, so the next new window opens
;;; there.
;;;
;;; Each label sits in the corner of its frame furthest from where the
;;; message window appears on that output, and the hint text is shown
;;; in the bar (*bar-echo*), not in the message window.
;;;
;;; Keys arrive through the prefix capture surface, as in expose and
;;; iresize. Each label is a small river_shell_surface_v1 placed at
;;; the top of the render list, transparent to input, created and
;;; destroyed only in fselect-labels-render-pass (render sequence),
;;; with the same protocol discipline as frame-outline.lisp. The pass
;;; derives the labels from live state, so every exit path, and the
;;; removal of an output, leaves no label behind after the next
;;; render sequence.
;;;
;;; Colours: the fill is (:theme :frame-outline) when it is a colour,
;;; else the focused border colour; the text is the bar background on
;;; a light fill and the bar foreground on a dark one.

(in-package #:rhizome)

(defparameter *frame-number-map* "0123456789abcdefghijklmnopqrstuvwxyz"
  "Label characters, in frame order (StumpWM's *frame-number-map*).
Frames past the end of the string carry no label.")

(defparameter *fselect-label-inset* 8
  "Pixels between a label and the corner of its frame.")

(defparameter *fselect-label-padding* 6
  "Pixels between a label's edges and its text.")

(defvar *fselect-labels* (make-hash-table :test #'eq)
  "FRAME -> label state plist (:surface :shell :node :ptr :fd :size
:pool :buffer :w :h :drawn :mapped :position).")

(defparameter *fselect-hint* "fselect: type a frame label; C-g cancels"
  "Text the bar shows while fselect waits for a label.")

(defparameter *fselect-default-timeout* 20
  "Seconds fselect waits for a label when (:fselect :timeout) is unset.")

(defun fselect-timeout ()
  "Seconds fselect waits for a label: (:fselect :timeout), a positive
number, or NIL to wait until a key arrives. Any other value reads as
*fselect-default-timeout*."
  (let ((value (config-getf '(:fselect) :timeout
                            :default *fselect-default-timeout*)))
    (cond ((null value) nil)
          ((and (realp value) (plusp value)) (ceiling value))
          (t *fselect-default-timeout*))))

;;; --- Which frames ---

(defun fselect-frame-window (frame)
  "The window picking FRAME focuses (frame-focus-window)."
  (frame-focus-window frame))

(defun fselect-targets ()
  "The labelled frames as a list of (CHAR OUTPUT WORKSPACE FRAME):
outputs left to right, each current workspace's leaves in layout
order, skipping outputs that show no frames, and frames without an
unminimized window unless (:frames (:focus-empty t)). At most
(length *frame-number-map*) entries."
  (let ((chars (coerce *frame-number-map* 'list))
        (empty-ok (frames-focus-empty-p))
        (targets '()))
    (dolist (output (all-outputs-sorted))
      (let ((workspace (current-workspace output)))
        (unless (frame-outline-hidden-p output workspace)
          (dolist (frame (frame-leaves (frame-tree-for output workspace)))
            (when (and chars
                       (plusp (frame-width frame))
                       (plusp (frame-height frame))
                       (or empty-ok (fselect-frame-window frame)))
              (push (list (pop chars) output workspace frame) targets))))))
    (nreverse targets)))

(defun fselect-key-target (key)
  "The target of (fselect-targets) whose label KEY types, or NIL.
Modifiers are ignored, so a Control still held from C-t matches."
  (let* ((keysym (key-keysym key))
         (char (and (< 32 keysym 127) (code-char keysym))))
    (and char
         (find char (fselect-targets) :key #'first))))

(defun fselect-cancel-key-p (key)
  "True when KEY is C-g or Escape."
  (let ((keysym (key-keysym key)))
    (or (= keysym 65307)
        (and (= keysym 103)
             (member :control (key-modifiers key))
             t))))

;;; --- Picking ---

(defun fselect-pick (target)
  "Focus TARGET's frame on its output and workspace (focus-frame): its
window takes keyboard focus on every seat, or, for an empty frame,
keyboard focus clears."
  (destructuring-bind (char output workspace frame) target
    (declare (ignore char))
    (focus-frame output workspace frame)))

(defun enter-fselect ()
  "C-t f: label the frames and wait for one key (StumpWM's fselect).
The hint goes to the bar, not the message window, and the capture
expires after (fselect-timeout) seconds, or never when that is NIL.
Does nothing but report when no frame can be picked."
  (unless *fselect-active*
    (if (null (fselect-targets))
        (message "no frame to select")
        (progn
          (enter-prefix-mode)
          (when *prefix-mode-active*
            (let ((timeout (fselect-timeout)))
              (setf *fselect-active* t
                    *prefix-expiry* (if timeout
                                        (+ (get-universal-time) timeout)
                                        0)
                    *bar-echo* *fselect-hint*))
            ;; The which-key list would sit over the labels
            (message-hide)
            (request-manage-dirty))))))

(defun fselect-handle-key (key)
  "Handle KEY while fselect waits: a label picks its frame; C-g and
any other key cancel. Every path ends the capture. Returns T."
  (let ((target (and (not (fselect-cancel-key-p key))
                     (fselect-key-target key))))
    (exit-prefix-mode)
    (when target
      (fselect-pick target)))
  t)

;;; --- Label pixels ---

(defun fselect-label-colours ()
  "Fill and text colours as (VALUES FR FG FB TR TG TB)."
  (let ((colour (config-getf '(:theme) :frame-outline :default t)))
    (multiple-value-bind (fr fg fb)
        (if (stringp colour)
            (parse-hex-color colour)
            (theme-border-rgb t))
      (multiple-value-bind (tr tg tb)
          (parse-hex-color
           (if (> (+ (* 299 fr) (* 587 fg) (* 114 fb)) 140000)
               (config-getf '(:bar) :background :default "#1a1b26")
               (config-getf '(:bar) :foreground :default "#c0caf5")))
        (values fr fg fb tr tg tb)))))

(defun fselect-label-size (text)
  "Label width and height in px for TEXT as (VALUES W H)."
  (values (+ (font-text-width text) (* 2 *fselect-label-padding*))
          (+ (font-line-height) (* 2 *fselect-label-padding*))))

(defun fselect-message-rect (output)
  "The message window's box on OUTPUT as (VALUES X Y W H), in the
coordinates of OUTPUT's frames: the window's width on OUTPUT (see
MESSAGE-WIDTH-FOR) by *message-height*, centred in the area below the
bar, where river places the unanchored message layer surface."
  (let ((w (message-width-for output))
        (h *message-height*))
    (values (floor (- (output-width output) w) 2)
            (floor (- (output-height output) (bar-reserved-height) h) 2)
            w h)))

(defun fselect-label-corner (output frame)
  "The corner of FRAME furthest from the centre of the message window
on OUTPUT: :top-left, :top-right, :bottom-left or :bottom-right. Ties
go to the first in that order. The message window is centred below
the bar, so its centre is that area's exact centre for any message
size."
  (let* ((cx (/ (output-width output) 2))
         (cy (/ (- (output-height output) (bar-reserved-height)) 2))
         (left (frame-x frame))
         (top (frame-y frame))
         (right (+ left (frame-width frame)))
         (bottom (+ top (frame-height frame)))
         (best nil)
         (best-distance -1))
    (loop for (corner x y) in `((:top-left ,left ,top)
                                (:top-right ,right ,top)
                                (:bottom-left ,left ,bottom)
                                (:bottom-right ,right ,bottom))
          for distance = (+ (expt (- x cx) 2) (expt (- y cy) 2))
          when (> distance best-distance)
            do (setf best corner best-distance distance))
    best))

(defun fselect-label-position (output frame w h)
  "Global X and Y of a W x H label for FRAME on OUTPUT, inset from the
corner fselect-label-corner names, as (VALUES X Y)."
  (let* ((corner (fselect-label-corner output frame))
         (x (if (member corner '(:top-left :bottom-left))
                (+ (frame-x frame) *fselect-label-inset*)
                (- (+ (frame-x frame) (frame-width frame))
                   *fselect-label-inset* w)))
         (y (if (member corner '(:top-left :top-right))
                (+ (frame-y frame) *fselect-label-inset*)
                (- (+ (frame-y frame) (frame-height frame))
                   *fselect-label-inset* h))))
    (values (+ (output-x output) x)
            (+ (output-y output) (bar-reserved-height) y))))

(defun fselect-label-draw (state text w h fr fg fb tr tg tb)
  "Fill a W x H box in FR FG FB and write TEXT on it in TR TG TB, into
STATE's shm buffer, reallocated when W or H changes. Returns the
updated STATE, or NIL when no buffer could be allocated."
  (unless (and (eql (getf state :w) w) (eql (getf state :h) h))
    ;; decoration-shm keeps a buffer of equal byte size, whose stride
    ;; would be wrong for a box of the same area and a new shape
    (frame-outline-free state)
    (setf (getf state :ptr) nil (getf state :buffer) nil
          (getf state :pool) nil (getf state :fd) nil
          (getf state :size) nil (getf state :w) nil (getf state :h) nil))
  (let ((state (decoration-shm state w h)))
    (when state
      (setf (getf state :w) w (getf state :h) h)
      (let ((ptr (getf state :ptr))
            (pixel (make-argb fr fg fb)))
        (dotimes (y h)
          (dotimes (x w)
            (put-pixel-argb ptr w h x y pixel)))
        (font-draw-text ptr w h text *fselect-label-padding*
                        (max 0 (floor (- h (font-line-height)) 2))
                        tr tg tb))
      state)))

;;; --- Label surfaces ---

(defun fselect-label-show (state text x y)
  "Map STATE as the label TEXT at global X Y, on top of the render
list. Redraws only when the text, size, or colours changed. Returns
the updated STATE."
  (font-ensure-initialized)
  (multiple-value-bind (w h) (fselect-label-size text)
    (multiple-value-bind (fr fg fb tr tg tb) (fselect-label-colours)
      (let ((key (list text w h fr fg fb tr tg tb)))
        (unless (and (getf state :mapped) (equal key (getf state :drawn)))
          (let ((drawn (fselect-label-draw state text w h
                                           fr fg fb tr tg tb)))
            (when drawn
              (setf state drawn
                    (getf state :drawn) key
                    (getf state :mapped) t)
              (frame-outline-commit state (getf state :buffer) w h))))
        (when (getf state :mapped)
          (unless (equal (getf state :position) (list x y))
            (rwm:river-node-v1.set-position (getf state :node) x y)
            (setf (getf state :position) (list x y)))
          (rwm:river-node-v1.place-top (getf state :node)))
        state))))

(defun fselect-labels-render-pass ()
  "Keep the label surfaces in step with fselect: one per target while
it waits, none otherwise. Render sequence only. Returns NIL."
  (handler-case
      (let ((targets (and *fselect-active* (fselect-targets))))
        (loop for frame being the hash-keys of *fselect-labels*
                using (hash-value state)
              unless (find frame targets :key #'fourth :test #'eq)
                do (frame-outline-destroy state)
                   (remhash frame *fselect-labels*))
        (dolist (target targets)
          (destructuring-bind (char output workspace frame) target
            (declare (ignore workspace))
            (let ((state (or (gethash frame *fselect-labels*)
                             (frame-outline-create))))
              (when state
                (font-ensure-initialized)
                (multiple-value-bind (w h) (fselect-label-size (string char))
                  (multiple-value-bind (x y)
                      (fselect-label-position output frame w h)
                    (setf (gethash frame *fselect-labels*)
                          (fselect-label-show state (string char) x y)))))))))
    (error (e)
      (format t "~&; Rhizome: fselect label error: ~A~%" e)))
  nil)

(define-command :fselect (output args)
  "Label the frames and focus the one whose label is typed next."
  (declare (ignore output args))
  (enter-fselect))
