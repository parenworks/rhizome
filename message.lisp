;;; Transient on-screen messages for Rhizome
;;;
;;; The StumpWM message-window equivalent: show text briefly on
;;; screen, auto-hide after a timeout. Expiry is drained by the WM's
;;; main poll loop — no threads, no timers.

(in-package #:rhizome)

(defparameter *message-state* nil
  "Surface state hash for the visible message.")
(defparameter *message-expiry* 0
  "Universal time when the current message hides.")
(defparameter *message-width* 700)
(defparameter *message-height* 22)
(defparameter *last-message* nil
  "The most recently shown message text (lastmsg, copy-last-message).")

(defun message-lines (text)
  "TEXT split into its display lines."
  (cl-ppcre:split "\\n" text))

(defun message-line-height ()
  "Row height for one message line: the font's line height plus a
4px gap (was a fixed 20 for the 8x16 bitmap font)."
  (+ 4 (font-line-height)))

(defparameter *message-output-margin* 16
  "Pixels kept clear between the message window and each side of its
output.")

(defvar *message-surface-width* nil
  "Width in pixels of the visible message window, or NIL before one
shows.")

(defparameter *message-top-margin* 60
  "Pixels of layer surface margin above the message window.")

(defparameter *message-cut-marker* "..."
  "The last line of a message window too short for its text.")

(defun message-width-for (output)
  "Width in pixels of the message window on OUTPUT: *MESSAGE-WIDTH*,
capped to OUTPUT's width less *MESSAGE-OUTPUT-MARGIN* on each side and
never below 1. OUTPUT NIL, or one with no width yet, gives
*MESSAGE-WIDTH*."
  (let ((room (and output
                   (plusp (output-width output))
                   (- (output-width output) (* 2 *message-output-margin*)))))
    (if room
        (max 1 (min *message-width* room))
        *message-width*)))

(defun message-max-lines (output)
  "The most text lines the message window shows on OUTPUT: as many as
fit in OUTPUT's height less *MESSAGE-TOP-MARGIN* and
*MESSAGE-OUTPUT-MARGIN* above and below, and at least one. NIL when
OUTPUT is NIL or has no height yet."
  (and output
       (plusp (output-height output))
       (max 1 (floor (- (output-height output)
                        *message-top-margin*
                        (* 2 *message-output-margin*)
                        4)
                     (message-line-height)))))

(defun message-lines-fitting (height)
  "How many text lines a message window HEIGHT pixels tall holds; at
least one."
  (max 1 (floor (- height 4) (message-line-height))))

(defun message-wrap-line (line width)
  "LINE as a list of lines no wider than WIDTH pixels in the configured
font. A line breaks at the last space that fits; a word wider than
WIDTH breaks at the last character that fits. Spaces at a break are
dropped. An empty LINE is one empty line."
  (let ((pieces nil))
    (loop
      (when (<= (font-text-width line) width)
        (push line pieces)
        (return))
      (let* ((fit (max 1 (loop with used = 0
                               for i from 0 below (length line)
                               do (incf used (font-text-width
                                               (string (char line i))))
                               when (> used width) return i
                               finally (return (length line)))))
             (space (position #\Space line :end fit :from-end t))
             (cut (if (and space (plusp space)) space fit)))
        (push (string-right-trim " " (subseq line 0 cut)) pieces)
        (setf line (string-left-trim " " (subseq line cut)))
        (when (zerop (length line))
          (return))))
    (nreverse pieces)))

(defun message-display-lines (text width &optional max-lines)
  "TEXT's lines as drawn in a message window WIDTH pixels wide: each
line of TEXT, wrapped where it is wider than the window's text area.
With MAX-LINES, text beyond that many lines is cut and
*MESSAGE-CUT-MARKER* takes the last line."
  (let* ((room (max 1 (- width 16)))
         (lines (loop for line in (message-lines text)
                      append (message-wrap-line line room))))
    (if (and max-lines (> (length lines) max-lines))
        (append (subseq lines 0 (1- max-lines))
                (list *message-cut-marker*))
        lines)))

(defun message-height-for (text &optional width max-lines)
  "Surface height needed to display TEXT (all of its lines). With
WIDTH, TEXT is counted as MESSAGE-DISPLAY-LINES wraps it in a window
WIDTH pixels wide, at most MAX-LINES lines when that is given."
  (max 22 (+ 4 (* (length (if width
                              (message-display-lines text width max-lines)
                              (message-lines text)))
                  (message-line-height)))))

(defvar *message-serial* 0
  "Number of messages shown so far; show-message increments it.")

(defvar *message-color* nil
  "Text colour of the visible message as a \"#rrggbb\" string, or NIL
for the bar's :accent.")

(defvar *message-text-builder* nil
  "A function of one argument, the width in pixels of the message
window's text area, that returns the visible message's text set out
for that width, or NIL for a message whose text is fixed. SHOW-MESSAGE
sets it to NIL.")

(defun show-message (text &optional (seconds 3) color)
  "Show TEXT on the current output for SECONDS (default 3), drawn in
COLOR (a \"#rrggbb\" string; NIL for the bar's :accent). If a message
is already showing, replace it. Newlines start new lines, and a line
wider than the window wraps."
  (incf *message-serial*)
  (setf *last-message* text
        *message-color* color
        *message-text-builder* nil)
  (unless (and *compositor* *shm* *layer-shell*)
    (format t "~&; Rhizome: ~A~%" text)
    (return-from show-message))
  (message-show-surface text (+ (get-universal-time) seconds)))

(defun message-show-surface (text expiry)
  "Put TEXT in the message window on the current output, to hide at
universal time EXPIRY. A message window on another output, or one the
compositor closed, is destroyed and a new one opens on the current
output. One already there is redrawn, or resized when the size
differs: the width comes from the output, and the height from TEXT,
cut to what the output's height allows (see MESSAGE-MAX-LINES)."
  (let* ((output (current-output))
         (wl-output (layer-surface-output output))
         (width (message-width-for output))
         (height (message-height-for text width (message-max-lines output))))
    (when (and *message-state*
               (or (gethash :closed *message-state*)
                   (not (eq (gethash :wl-output *message-state*) wl-output))))
      (message-hide))
    (setf *message-expiry* expiry)
    (if *message-state*
        (if (and (gethash :shm-ptr *message-state*)
                 (= height *message-height*)
                 (eql width *message-surface-width*))
            (progn
              (setf (gethash :text *message-state*) text)
              (message-render text))
            ;; Not configured yet, or a different size: keep the one
            ;; surface, drop any buffer and resize; the configure that
            ;; follows creates the buffer at the new size and renders
            ;; :text
            (progn
              (setf *message-height* height
                    *message-surface-width* width
                    (gethash :text *message-state*) text)
              (bar-destroy-shm *message-state*)
              (rwm:zwlr-layer-surface-v1.set-size
                (gethash :layer-surface *message-state*)
                width height)
              (wl:wl-surface.commit (gethash :surface *message-state*))))
        (let ((state (make-hash-table)))
          (setf *message-state* state
                *message-height* height
                *message-surface-width* width)
          ;; The render helpers expect the global wl_shm in the state hash
          (setf (gethash :shm state) *shm*
                (gethash :wl-output state) wl-output)
          (let ((surface (wl:wl-compositor.create-surface *compositor*)))
            (setf (gethash :surface state) surface)
            (let ((layer-surface
                    (rwm:zwlr-layer-shell-v1.get-layer-surface
                      *layer-shell* surface wl-output :top "rhizome-message")))
              (setf (gethash :layer-surface state) layer-surface)
              (push (lambda (event-name &rest args)
                      (case event-name
                        (:configure
                         (destructuring-bind (serial width height) args
                           (message-configure-handler
                             state layer-surface serial width height)))
                        (:closed
                         ;; The compositor closed the window, often
                         ;; because its output went away. The message
                         ;; is kept, and MESSAGE-DRAIN opens it again
                         ;; once the current output or its size changes.
                         (bar-destroy-shm state)
                         (setf (gethash :closed state) t))))
                    (wl:wl-proxy-hooks layer-surface))
              (rwm:zwlr-layer-surface-v1.set-anchor layer-surface nil)
              (rwm:zwlr-layer-surface-v1.set-size layer-surface width height)
              (rwm:zwlr-layer-surface-v1.set-keyboard-interactivity
                layer-surface :none)
              (rwm:zwlr-layer-surface-v1.set-margin
                layer-surface *message-top-margin* 0 0 0)
              ;; Store the text for the first render (configure will
              ;; create the buffer)
              (setf (gethash :text state) text)
              (wl:wl-surface.commit surface)))))
    (setf (gethash :output-size *message-state*)
          (message-output-size output))))

(defun message-render (text)
  "Render TEXT into the message surface, one line per newline and
wrapped to the surface width. Text beyond the lines the surface height
holds is cut, and *MESSAGE-CUT-MARKER* takes the last line."
  (let ((state *message-state*))
    (when state
      (let ((ptr (gethash :shm-ptr state)))
        (when (and ptr (not (cffi:null-pointer-p ptr)))
          (let ((width (gethash :width state))
                (height (gethash :height state)))

            (multiple-value-bind (br bg bb) (theme-rgb :message-background)
              (rhizome-rounded-clear ptr width height br bg bb
                                     :border :message-border))
            (multiple-value-bind (ar ag ab) (theme-rgb :message-text)
              (loop for line in (message-display-lines
                                  text width (message-lines-fitting height))
                    for i from 0
                    do (bar-draw-text ptr width height line
                                      8 (+ 2 (* i (message-line-height)))
                                      ar ag ab)))
            (wl:wl-surface.attach (gethash :surface state)
                                  (gethash :wl-buffer state) 0 0)
            (wl:wl-surface.damage (gethash :surface state) 0 0 width height)
            (wl:wl-surface.commit (gethash :surface state))))))))

(defun message-configure-handler (state layer-surface serial width height)
  "Acknowledge the layer surface configure and render the pending text."
  (declare (ignore width height))
  (setf (gethash :width state) (or *message-surface-width* *message-width*)
        (gethash :height state) *message-height*)
  (rwm:zwlr-layer-surface-v1.ack-configure layer-surface serial)
  (bar-ensure-shm state)
  (message-render (gethash :text state "")))

(defun message-hide ()
  "Hide the on-screen message."
  (let ((state *message-state*))
    (setf *message-state* nil
          *message-expiry* 0)
    (when state
      (handler-case
          (progn
            (when (gethash :layer-surface state)
              (rwm:zwlr-layer-surface-v1.destroy
                (gethash :layer-surface state)))
            (when (gethash :surface state)
              (wl:wl-surface.destroy (gethash :surface state)))
            (bar-destroy-shm state))
        (error (e)
          (format t "~&; Rhizome: error hiding message: ~A~%" e))))))

(defun message-output-size (output)
  "OUTPUT's size as (WIDTH . HEIGHT), or NIL when OUTPUT is NIL."
  (and output (cons (output-width output) (output-height output))))

(defun message-text-for (output)
  "The visible message's text for its window on OUTPUT: the text
*MESSAGE-TEXT-BUILDER* sets out for that window's text area when it is
set, else the text shown."
  (if *message-text-builder*
      (funcall *message-text-builder*
               (- (message-width-for output) 16))
      (gethash :text *message-state* (or *last-message* ""))))

(defun message-follow-current-output ()
  "Open the visible message again on the current output when its window
is on another output, and resize it when the size of its output has
changed, keeping its expiry; the text is MESSAGE-TEXT-FOR's. A window
the compositor closed opens again once the current output or its size
differs from the one it was on. The message serial is unchanged: the
message on screen is the same one. On an error, log it and hide the
message."
  (let ((state *message-state*))
    (when (and state *compositor* *shm* *layer-shell*)
      (handler-case
          (let ((output (current-output)))
            (unless (and (eq (layer-surface-output output)
                             (gethash :wl-output state))
                         (equal (message-output-size output)
                                (gethash :output-size state)))
              (message-show-surface (message-text-for output)
                                    *message-expiry*)))
        (error (e)
          (format t "~&; Rhizome: error moving message: ~A~%" e)
          (message-hide))))))

(defun message-drain ()
  "Hide the message when its expiry passes, else move it to the current
output when it shows on another, or resize it when its output's size
changed (see MESSAGE-FOLLOW-CURRENT-OUTPUT). Called from the main
loop."
  (when *message-state*
    (if (>= (get-universal-time) *message-expiry*)
        (message-hide)
        (message-follow-current-output))))

(defun message (format-string &rest args)
  "Show a formatted message on screen (like StumpWM's message)."
  (show-message (apply #'format nil format-string args)))

(defun show-command-reply (reply serial &optional (seconds 3))
  "Show REPLY for SECONDS unless it is empty or a message has been shown
since *message-serial* was SERIAL; a command's own message stays on
screen. Return REPLY."
  (when (and (stringp reply)
             (plusp (length reply))
             (= serial *message-serial*))
    (show-message reply seconds))
  reply)

(defun lastmsg ()
  "Redisplay the most recent message (StumpWM's C-t m)."
  (if *last-message*
      (show-message *last-message*)
      (message "no previous message")))

(defun time-message ()
  "Show the current date and time (StumpWM's C-t a)."
  (multiple-value-bind (sec min hour day month year dow)
      (decode-universal-time (get-universal-time))
    (declare (ignore sec year))
    (let ((days #("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
          (months #("Jan" "Feb" "Mar" "Apr" "May" "Jun"
                    "Jul" "Aug" "Sep" "Oct" "Nov" "Dec")))
      (message "~A ~A ~2,'0D  ~2,'0D:~2,'0D"
               (aref days (mod dow 7))
               (aref months (1- month))
               day hour min))))

(defun rhizome-rounded-clear (ptr width height r g b
                              &key (border :prompt-border))
  "The shared surface treatment for message window and prompts:
rounded corners with a hairline border in the colour of the theme
element BORDER, routed through paint-rounded-surface (surface.lisp)."
  (multiple-value-bind (ar ag ab) (theme-rgb border)
    (paint-rounded-surface ptr width height r g b
                           :alpha (bar-surface-alpha)
                           :radius (config-getf '(:bar) :corner-radius
                                     :default 8)
                           :border-r ar :border-g ag :border-b ab)))
