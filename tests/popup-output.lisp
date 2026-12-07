;;; popup-output.lisp: which output the keyboard popups open on. The
;;; prefix capture, the message window, the prompt, and the eval prompt
;;; ask for their layer surface on the wl_output of the current output,
;;; and on no output (river places them) when there is no current output
;;; or it has no bound wl_output. A message showing on another output
;;; moves to the current output when that changes, and resizes when a
;;; mode change resizes its own output. A live message whose window the
;;; compositor closes opens again there, and an error while a message
;;; moves hides it. The message window fits a narrow or short output
;;; with every line inside it. The which-key help keeps each entry
;;; narrower than the window on one line, after a move too; only an
;;; entry wider than the window wraps.
;;;
;;; Stubbed: the Wayland requests, text drawing and the window clear,
;;; and the manage and focus requests. The compositor, wl_shm, and layer
;;; shell globals hold placeholder values.
(ql:quickload :rhizome)

(in-package #:rhizome)

(configure '(:bar (:enabled nil)))

(defmacro check (form)
  "FORM's value, or :ERROR when evaluating it signals an error."
  `(handler-case ,form
     (error (e)
       (format t "~&;   (error: ~A)~%" e)
       :error)))

(defvar *requests* nil
  "Layer surfaces asked for, newest first, as (NAMESPACE OUTPUT PROXY).")
(defvar *sizes* nil
  "Sizes asked of layer surfaces, newest first, as (PROXY WIDTH HEIGHT).")
(defvar *destroyed* nil
  "Layer surfaces destroyed, newest first.")
(defvar *drawn* nil
  "Text lines drawn into a buffer, newest first.")

(setf *compositor* :fake-compositor
      *shm* :fake-shm
      *layer-shell* :fake-layer-shell)
(setf (symbol-function 'wl:wl-compositor.create-surface)
      (lambda (&rest a) (declare (ignore a)) :fake-surface)
      (symbol-function 'rwm:zwlr-layer-shell-v1.get-layer-surface)
      (lambda (layer-shell surface output layer namespace)
        (declare (ignore layer-shell surface layer))
        (let ((proxy (make-instance 'wl:wl-proxy)))
          (push (list namespace output proxy) *requests*)
          proxy))
      (symbol-function 'rwm:zwlr-layer-surface-v1.set-size)
      (lambda (proxy width height)
        (push (list proxy width height) *sizes*)
        nil)
      (symbol-function 'rwm:zwlr-layer-surface-v1.destroy)
      (lambda (proxy)
        (push proxy *destroyed*)
        nil)
      (symbol-function 'bar-draw-text)
      (lambda (ptr width height text &rest args)
        (declare (ignore ptr width height args))
        (push text *drawn*)
        nil))
(dolist (fn '(rwm:zwlr-layer-surface-v1.set-anchor
              rwm:zwlr-layer-surface-v1.set-keyboard-interactivity
              rwm:zwlr-layer-surface-v1.set-margin
              rwm:zwlr-layer-surface-v1.ack-configure
              wl:wl-surface.attach
              wl:wl-surface.damage
              wl:wl-surface.commit
              wl:wl-surface.destroy
              rhizome-rounded-clear
              request-manage-dirty
              reassert-seat-focus))
  (setf (symbol-function fn)
        (lambda (&rest a) (declare (ignore a)) nil)))

(defun make-output (name wl-name width &optional (height 1080))
  "Register an output called NAME, WIDTH by HEIGHT, with wl-output name
WL-NAME, and return it."
  (setf (gethash name *outputs*)
        (make-instance 'rhizome-output :proxy name :width width :height height
                                       :wl-output-name wl-name)))

(defun reset-outputs ()
  "No seats, no windows, no outputs, and no bound wl_outputs."
  (setf *seats* (make-hash-table)
        *windows* (make-hash-table)
        *outputs* (make-hash-table)
        *selected-output* nil
        *key-sequence-output* nil
        *wl-output-proxies* nil))

(defun select (output)
  "Make OUTPUT the current output."
  (setf *selected-output* output))

(defun request-output (namespace)
  "The output of the newest layer surface asked for under NAMESPACE, or
:NONE when there is none."
  (let ((entry (find namespace *requests* :key #'first :test #'string=)))
    (if entry (second entry) :none)))

(defun requests-under (namespace)
  "How many layer surfaces were asked for under NAMESPACE."
  (count namespace *requests* :key #'first :test #'string=))

(defun message-size ()
  "The newest (WIDTH HEIGHT) asked of the message window's layer surface."
  (let* ((proxy (third (find "rhizome-message" *requests*
                             :key #'first :test #'string=)))
         (entry (find proxy *sizes* :key #'first)))
    (and entry (rest entry))))

(defun draw-message ()
  "Configure the message window at the size it asked for, draw it into
a scratch buffer, and return the lines drawn."
  (let ((state *message-state*))
    (destructuring-bind (width height) (message-size)
      (setf (gethash :width state) width
            (gethash :height state) height
            *drawn* nil)
      (let ((ptr (cffi:foreign-alloc :uint32 :count 1 :initial-element 0)))
        (setf (gethash :shm-ptr state) ptr)
        (unwind-protect (message-render (gethash :text state ""))
          (remhash :shm-ptr state)
          (cffi:foreign-free ptr)))
      (reverse *drawn*))))

(defun clear-message ()
  "Hide any message and forget the requests so far."
  (message-hide)
  (setf *requests* nil *sizes* nil *destroyed* nil))

(defun help-entries (map)
  "MAP's which-key entries, each a key and its description, built from
the keymap rather than from the help text."
  (loop for k in (keymap-keys map)
        collect (string-right-trim
                  " " (format nil "~A ~A" (key-description k)
                              (or (keymap-binding-doc map k) "")))))

(defun fits-window-p (lines width)
  "True when LINES is a non-empty list and each line, with the 8-pixel
margin on each side, is at most WIDTH pixels wide."
  (and (consp lines)
       (every (lambda (line) (<= (+ 16 (font-text-width line)) width))
              lines)))

(defun entries-whole-p (entries lines width)
  "True when each of ENTRIES narrower than a WIDTH-pixel window's text
area appears whole within one of LINES."
  (every (lambda (entry)
           (or (> (+ 16 (font-text-width entry)) width)
               (some (lambda (line) (search entry line)) lines)))
         entries))

(defun close-from-compositor (proxy)
  "Deliver the layer surface closed event to PROXY's hooks."
  (dolist (hook (wl:wl-proxy-hooks proxy))
    (funcall hook :closed)))

(defparameter *long-line*
  (format nil "~{~A~^   ~}"
          (loop for i from 1 to 12 collect (format nil "C-t ~D command-~D" i i)))
  "One line wider than the default message window.")

(let ((pass 0) (fail 0))
  (flet ((report (name actual expected)
           (if (equal actual expected)
               (progn (incf pass)
                      (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected)))))
    (macrolet ((ok (name actual expected)
                 `(report ,name (check ,actual) ,expected)))
      (font-ensure-initialized)

      ;; --- The wl_output for a popup ---

      (reset-outputs)
      (let ((left (make-output :left 41 2560))
            (right (make-output :right 42 1920)))
        (setf *wl-output-proxies* '((:wl-right . 42) (:wl-left . 41)))
        (select left)
        (ok "a popup opens on the current output's wl_output"
            (layer-surface-output) :wl-left)
        (select right)
        (ok "a popup follows the current output to another wl_output"
            (layer-surface-output) :wl-right))

      (reset-outputs)
      (setf *wl-output-proxies* '((:wl-left . 41)))
      (ok "with no output, a popup names no wl_output"
          (layer-surface-output) nil)

      (reset-outputs)
      (setf *wl-output-proxies* '((:wl-left . 41)))
      (select (make-output :nameless nil 1920))
      (ok "an output with no wl_output name gives no wl_output"
          (layer-surface-output) nil)

      (reset-outputs)
      (setf *wl-output-proxies* '((:wl-left . 41)))
      (select (make-output :unbound 99 1920))
      (ok "an output with no bound wl_output gives no wl_output"
          (layer-surface-output) nil)

      ;; --- Each popup asks for its surface there ---

      (reset-outputs)
      (make-output :left 41 2560)
      (select (make-output :right 42 1920))
      (setf *wl-output-proxies* '((:wl-right . 42) (:wl-left . 41))
            *requests* nil)

      (setf *prefix-state* nil)
      (check (open-prefix-capture-surface))
      (ok "the prefix capture opens on the current output"
          (request-output "rhizome-prefix") :wl-right)
      (check (exit-prefix-mode))

      (setf *message-state* nil)
      (check (show-message "hello" 3))
      (ok "a message opens on the current output"
          (request-output "rhizome-message") :wl-right)
      (clear-message)

      (setf *prompt-active* nil *prompt-state* nil)
      (check (prompt-open "Run:" :on-complete #'identity))
      (ok "the prompt opens on the current output"
          (request-output "rhizome-prompt") :wl-right)
      (check (prompt-close))

      (setf *eval-prompt-active* nil *eval-prompt-state* nil)
      (check (show-eval-prompt))
      (ok "the eval prompt opens on the current output"
          (request-output "rhizome-eval") :wl-right)
      (check (hide-eval-prompt))

      (reset-outputs)
      (setf *requests* nil *message-state* nil)
      (check (show-message "nowhere" 3))
      (ok "with no output, a message leaves its placement to river"
          (request-output "rhizome-message") nil)
      (clear-message)

      ;; --- A message follows the current output ---

      (reset-outputs)
      (let ((left (make-output :left 41 2560))
            (right (make-output :right 42 1920)))
        (setf *wl-output-proxies* '((:wl-right . 42) (:wl-left . 41)))
        (select left)
        (clear-message)
        (check (show-message "follow me" 30))
        (let ((first-surface (third (first *requests*)))
              (serial *message-serial*)
              (expiry *message-expiry*))
          (check (message-drain))
          (ok "a message stays put while the current output holds"
              (requests-under "rhizome-message") 1)
          (select right)
          (check (message-drain))
          (ok "a message moves to the output that becomes current"
              (request-output "rhizome-message") :wl-right)
          (ok "the moved message leaves the output it was on"
              (and (member first-surface *destroyed*) t) t)
          (ok "the moved message keeps its text"
              (and *message-state* (gethash :text *message-state*)) "follow me")
          (ok "the moved message keeps its time on screen"
              *message-expiry* expiry)
          (ok "moving a message is not a new message"
              *message-serial* serial)
          (check (message-drain))
          (check (message-drain))
          (ok "draining after the move opens no further message window"
              (requests-under "rhizome-message") 2)
          (check (show-message "here now" 30))
          (ok "a message shown after the move stays on the current output"
              (list (requests-under "rhizome-message")
                    (request-output "rhizome-message"))
              '(2 :wl-right))))
      (clear-message)

      ;; --- The message window fits its output ---

      (reset-outputs)
      (select (make-output :narrow 43 400))
      (setf *wl-output-proxies* '((:wl-narrow . 43)))
      (check (show-message *long-line* 3))
      (let ((size (message-size)))
        (ok "the message window is narrower than a 400-pixel output"
            (and size (< 0 (first size) 400)) t)
        (ok "a line too wide for the window wraps onto more lines"
            (and size (> (second size) (message-height-for "one line"))) t)
        (let ((lines (check (draw-message))))
          (ok "every line drawn fits inside the narrow message window"
              (and (listp lines) lines
                   (every (lambda (line)
                            (<= (+ 16 (font-text-width line)) (first size)))
                          lines))
              t)
          (ok "wrapping keeps every word of the message"
              (and (listp lines)
                   (string= (remove #\Space (apply #'concatenate 'string lines))
                            (remove #\Space *long-line*)))
              t)))
      (clear-message)

      (reset-outputs)
      (select (make-output :wide 44 1920))
      (setf *wl-output-proxies* '((:wl-wide . 44)))
      (check (show-message (format nil "keys:~%~A" *long-line*) 3))
      (let ((size (message-size)))
        (ok "on a wide output the message window keeps its usual width"
            (and size (first size)) *message-width*)
        (let ((lines (check (draw-message))))
          (ok "a help line wider than the window wraps instead of running off its right edge"
              (and (listp lines)
                   (< 2 (length lines))
                   (every (lambda (line)
                            (<= (+ 16 (font-text-width line)) (first size)))
                          lines))
              t)))
      (clear-message)

      ;; A message moved to a narrower output resizes to fit it
      (reset-outputs)
      (let ((wide (make-output :wide 44 1920))
            (narrow (make-output :narrow 43 400)))
        (setf *wl-output-proxies* '((:wl-wide . 44) (:wl-narrow . 43)))
        (select wide)
        (check (show-message *long-line* 30))
        (select narrow)
        (check (message-drain))
        (let ((size (message-size)))
          (ok "a message moved from a wide output to a narrow one fits the narrow one"
              (and size (< 0 (first size) 400)) t)
          (ok "every line of the moved message fits its window"
              (and size (fits-window-p (check (draw-message)) (first size)))
              t)))
      (clear-message)

      ;; The narrowest output keeps a margin at each side
      (reset-outputs)
      (ok "the message window on an 80-pixel output keeps both margins"
          (check (message-width-for (make-output :tiny 45 80)))
          (- 80 (* 2 *message-output-margin*)))

      ;; --- The message window fits a short output ---

      (reset-outputs)
      (select (make-output :short 46 400 200))
      (setf *wl-output-proxies* '((:wl-short . 46)))
      (check (show-message (format nil "~{line ~D~^~%~}"
                                   (loop for i from 1 to 30 collect i))
                           3))
      (let ((size (message-size)))
        (ok "the message window is no taller than a short output allows"
            (and size (<= (+ (second size) 60 (* 2 *message-output-margin*)) 200))
            t)
        (let ((lines (check (draw-message))))
          (ok "text cut to fit a short output ends in a marker line"
              (and (consp lines) (car (last lines)))
              "...")
          (ok "every line drawn on a short output lies inside the window"
              (and (consp lines) size
                   (<= (+ 4 (* (length lines) (message-line-height)))
                       (second size)))
              t)))
      (clear-message)

      ;; --- The which-key help for the default keymap ---

      (clear-keymap *prefix-map*)
      (setup-default-prefix-bindings)
      (setf *prompt-active* nil *eval-prompt-active* nil *launcher-active* nil)
      (let ((entries (help-entries *prefix-map*)))
        (dolist (spec '((:help-wide 47 1920) (:help-narrow 48 400)))
          (destructuring-bind (name wl-name width) spec
            (reset-outputs)
            (select (make-output name wl-name width))
            (setf *wl-output-proxies* (list (cons :wl-help wl-name))
                  *requests* nil
                  *sizes* nil)
            (check (enter-prefix-mode))
            (let* ((size (message-size))
                   (lines (and size (check (draw-message)))))
              (ok (format nil "the which-key help on a ~D-pixel output fits its window"
                          width)
                  (and size (fits-window-p lines (first size)))
                  t)
              (ok (format nil "the which-key help on a ~D-pixel output keeps each entry that fits on one line"
                          width)
                  (and size (listp lines) (entries-whole-p entries lines (first size)))
                  t)
              (when (= width 1920)
                (ok "the which-key help on a wide output sets several entries on a line"
                    (and (listp lines)
                         (< 1 (count-if (lambda (entry) (search entry (second lines)))
                                        entries)))
                    t)))
            (check (exit-prefix-mode)))))
      (clear-message)

      ;; --- A message whose window the compositor closes ---

      (reset-outputs)
      (let ((left (make-output :left 41 2560)))
        (make-output :right 42 1920)
        (setf *wl-output-proxies* '((:wl-right . 42) (:wl-left . 41)))
        (select left)
        (clear-message)
        (check (show-message "stays" 30))
        (let ((closed (third (first *requests*)))
              (serial *message-serial*)
              (expiry *message-expiry*))
          (check (close-from-compositor closed))
          ;; Its output goes away, and the other output becomes current
          (remhash :left *outputs*)
          (setf *wl-output-proxies* '((:wl-right . 42)))
          (select (gethash :right *outputs*))
          (check (message-drain))
          (ok "a live message the compositor closed opens again on the current output"
              (request-output "rhizome-message") :wl-right)
          (ok "the message opened again keeps its text"
              (and *message-state* (gethash :text *message-state*))
              "stays")
          (ok "the message opened again is the same message, keeping its expiry"
              (list *message-serial* *message-expiry*)
              (list serial expiry))
          (ok "the window the compositor closed is destroyed"
              (and (member closed *destroyed*) t)
              t)))
      (clear-message)

      ;; --- An error while a message moves ---

      (reset-outputs)
      (let ((create (symbol-function 'wl:wl-compositor.create-surface)))
        (select (make-output :left 41 2560))
        (let ((right (make-output :right 42 1920)))
          (setf *wl-output-proxies* '((:wl-right . 42) (:wl-left . 41)))
          (clear-message)
          (check (show-message "moving" 30))
          (select right))
        (setf (symbol-function 'wl:wl-compositor.create-surface)
              (lambda (&rest a)
                (declare (ignore a))
                (error "create-surface refused in test")))
        (let ((log (check (with-output-to-string (*standard-output*)
                            (message-drain)))))
          (setf (symbol-function 'wl:wl-compositor.create-surface) create)
          (ok "an error while a message moves returns from the drain"
              (stringp log)
              t)
          (ok "an error while a message moves hides the message"
              *message-state*
              nil)
          (ok "an error while a message moves is logged"
              (and (stringp log) (search "create-surface refused in test" log) t)
              t)))
      (clear-message)

      ;; --- The which-key help moved to a narrower output ---

      (reset-outputs)
      (let ((wide (make-output :help-wide 47 1920))
            (narrow (make-output :help-narrow 48 400))
            (entries (help-entries *prefix-map*)))
        (setf *wl-output-proxies* '((:wl-wide . 47) (:wl-narrow . 48))
              *requests* nil
              *sizes* nil)
        (select wide)
        (check (enter-prefix-mode))
        (select narrow)
        (check (message-drain))
        (let* ((size (message-size))
               (lines (and size (check (draw-message)))))
          (ok "the which-key help moves to the narrow output that becomes current"
              (request-output "rhizome-message")
              :wl-narrow)
          (ok "the which-key help moved to a narrow output fits its window"
              (and size (fits-window-p lines (first size)))
              t)
          (ok "the which-key help moved to a narrow output keeps each entry that fits on one line"
              (and size (listp lines) (entries-whole-p entries lines (first size)))
              t))
        (check (exit-prefix-mode)))
      (clear-message)

      ;; --- A mode change on the message's output ---

      (reset-outputs)
      (let ((out (make-output :resized 49 1920)))
        (setf *wl-output-proxies* '((:wl-resized . 49)))
        (select out)
        (clear-message)
        (check (show-message *long-line* 60))
        (setf (output-width out) 400)
        (check (message-drain))
        (let ((size (message-size)))
          (ok "a message narrows when a mode change narrows its output"
              (and size (< 0 (first size) 400))
              t)
          (ok "every line of a message narrowed by a mode change fits its window"
              (and size (fits-window-p (check (draw-message)) (first size)))
              t)
          (ok "a message resized by a mode change keeps its window"
              (requests-under "rhizome-message")
              1)))
      (clear-message)

      (reset-outputs)
      (let ((out (make-output :shortened 50 1920 1080)))
        (setf *wl-output-proxies* '((:wl-shortened . 50)))
        (select out)
        (clear-message)
        (check (show-message (format nil "~{line ~D~^~%~}"
                                     (loop for i from 1 to 30 collect i))
                             60))
        (setf (output-height out) 200)
        (check (message-drain))
        (let ((size (message-size)))
          (ok "a message shortens when a mode change shortens its output"
              (and size (<= (+ (second size) 60 (* 2 *message-output-margin*)) 200))
              t)))
      (clear-message)

      ;; --- A wl_output global going away ---

      (reset-outputs)
      (let ((gone (make-instance 'wl:wl-output :version 3))
            (kept (make-instance 'wl:wl-output :version 3))
            (released nil))
        (setf (symbol-function 'wl:wl-output.release)
              (lambda (proxy)
                (push proxy released)
                nil))
        (select (make-output :left 41 2560))
        (make-output :right 42 1920)
        (setf *wl-output-proxies* (list (cons kept 42) (cons gone 41))
              (gethash gone *wl-output-modes*) '(2560 . 1440)
              (gethash gone *wl-output-positions*) '(0 . 0))
        (check (show-message "on the left" 30))
        (check (with-output-to-string (*standard-output*)
                 (handle-registry-event :registry :global-remove 41)))
        (ok "a removed wl_output global is no longer bound"
            (mapcar #'cdr *wl-output-proxies*)
            '(42))
        (ok "a removed wl_output's mode and position are forgotten"
            (list (gethash gone *wl-output-modes*)
                  (gethash gone *wl-output-positions*))
            '(nil nil))
        (ok "a removed wl_output is released"
            (and (equal released (list gone)) t)
            t)
        (ok "a popup on the removed wl_output's output names no wl_output"
            (null (layer-surface-output))
            t)
        (check (message-drain))
        (ok "a message on the removed wl_output opens again for river to place"
            (list (requests-under "rhizome-message")
                  (null (request-output "rhizome-message")))
            '(2 t))
        (check (with-output-to-string (*standard-output*)
                 (handle-registry-event :registry :global-remove 99)))
        (ok "removing another global leaves the bound wl_outputs alone"
            (list (mapcar #'cdr *wl-output-proxies*) (length released))
            '((42) 1)))
      (clear-message))

    (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
    (unless (zerop fail) (uiop:quit 1))))

(uiop:quit 0)
