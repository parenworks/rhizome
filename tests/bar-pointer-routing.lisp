;;; Tests pointer routing across per-output bars: a left click acts on
;;; the module or workspace cell drawn under the pointer on the bar the
;;; pointer is over, and on no other bar's when that bar has none; the
;;; hover veil is drawn only on that bar; and moving the pointer to
;;; another bar over a module of the same name counts as a hover
;;; change. Two bars render for real into foreign buffers; text
;;; drawing, surface commits, the snapshot and commands are stubbed. No
;;; compositor and no bar process.
(ql:quickload :rhizome)

(in-package #:rhizome)

(configure '(:bar (:enabled nil :modules (:left (:workspaces :clock)
                                          :center () :right ()))
             :modules (:clock (:on-click "clock-click"))))

(defvar *br-pass* 0)
(defvar *br-fail* 0)

(defun br-ok (name actual expected)
  (if (equal actual expected)
      (progn (incf *br-pass*) (format t "~&PASS: ~A~%" name))
      (progn (incf *br-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%" name actual expected))))

(defmacro br-case (name &body body)
  "Run BODY; an error in it is recorded as a failure of NAME."
  `(handler-case (progn ,@body)
     (error (e)
       (incf *br-fail*)
       (format t "~&FAIL: ~A (error: ~A)~%" ,name e))))

;;; --- Stubs ---

(defvar *br-commands* nil "Shell commands the bar ran, newest first.")
(defvar *br-veils* nil "Registry names of bars a hover veil was drawn on.")

(defun br-connector (output)
  "The connector name of the fake OUTPUT a bar is drawn for."
  (ecase output
    (:hdmi-output "HDMI-A-1")
    (:dvi-output "DVI-D-1")))

(setf (symbol-function 'bar-run-command)
      (lambda (command) (push command *br-commands*))
      (symbol-function 'bar-snapshot)
      (lambda () '(:workspace 3 :workspace-count 9))
      (symbol-function 'bar-module-parts)
      (lambda (module)
        (ecase module
          ;; one workspace cell, "3", on the connector of the bar being
          ;; drawn
          (:workspaces (list (list "3" nil
                                   :cell (list 3 (br-connector
                                                  *bar-render-output*))
                                   :gap 8)))
          (:clock (list (list "12:00")))))
      (symbol-function 'bar-draw-text)
      (lambda (&rest args) (declare (ignore args)) nil)
      (symbol-function 'bar-text-width)
      (lambda (text &key bold) (declare (ignore bold)) (* 8 (length text)))
      (symbol-function 'font-line-height) (lambda () 16)
      (symbol-function 'wl:wl-surface.attach)
      (lambda (&rest args) (declare (ignore args)) nil)
      (symbol-function 'wl:wl-surface.damage)
      (lambda (&rest args) (declare (ignore args)) nil)
      (symbol-function 'wl:wl-surface.commit)
      (lambda (&rest args) (declare (ignore args)) nil))

;; The hover veil is the one rounded rect at y 2, height - 4, alpha 35
(let ((real (symbol-function 'blend-rounded-rect)))
  (setf (symbol-function 'blend-rounded-rect)
        (lambda (ptr width height x y w h r g b &rest keys)
          (when (and (= y 2) (= h (- height 4)) (eql (getf keys :alpha) 35))
            (push *bar-render-registry-name* *br-veils*))
          (apply real ptr width height x y w h r g b keys))))

;;; --- Two bars, as the bar process holds them ---

(defconstant +br-width+ 400)
(defconstant +br-height+ 28)

(defun br-ostate (output surface registry-name)
  "A mapped bar state for OUTPUT with a real pixel buffer."
  (let ((ostate (make-hash-table)))
    (setf (gethash :output ostate) output
          (gethash :surface ostate) surface
          (gethash :wl-buffer ostate) :buffer
          (gethash :registry-name ostate) registry-name
          (gethash :width ostate) +br-width+
          (gethash :height ostate) +br-height+
          (gethash :shm-ptr ostate)
          (cffi:foreign-alloc :uint8 :count (* 4 +br-width+ +br-height+))
          (gethash :mapped ostate) t
          (gethash output *bar-output-states*) ostate
          (gethash surface *bar-surface-states*) ostate)
    ostate))

(clrhash *bar-output-states*)
(clrhash *bar-surface-states*)
(setf *bar-hitboxes* nil
      *bar-pointer-ostate* nil
      *bar-pointer-x* nil)

(defvar *br-hdmi* (br-ostate :hdmi-output :hdmi-surface 10))
(defvar *br-dvi* (br-ostate :dvi-output :dvi-surface 11))

(defun br-render ()
  "Render both bars; return the registry names a veil was drawn on."
  (setf *br-veils* nil)
  (bar-render-all)
  (sort (copy-list *br-veils*) #'<))

(defun br-click (surface x)
  "Enter SURFACE at X and press the left button; the command it ran."
  (setf *br-commands* nil)
  (bar-pointer-event :enter (list 7 surface x 5))
  (bar-pointer-event :button (list 8 9 272 :pressed))
  (first *br-commands*))

(defun br-module-x (ostate module)
  "A point inside MODULE's hitbox on OSTATE's bar."
  (let ((hb (find module (gethash :hitboxes ostate) :key #'first :test #'equal)))
    (and hb (floor (+ (second hb) (third hb)) 2))))

(defun br-cell-x (ostate)
  "A point inside the workspace cell's hitbox on OSTATE's bar."
  (let ((hb (find-if (lambda (hb) (and (consp (first hb))
                                       (eq (first (first hb)) :workspace-cell)))
                     (gethash :hitboxes ostate))))
    (and hb (floor (+ (second hb) (third hb)) 2))))

;;; --- Left clicks ---

(br-case "left clicks"
  (br-render)
  (br-ok "each bar keeps its own hitboxes after a render"
         (list (and (gethash :hitboxes *br-hdmi*) t)
               (and (gethash :hitboxes *br-dvi*) t))
         '(t t))
  (br-ok "the two bars draw the same cell at the same x"
         (eql (br-cell-x *br-hdmi*) (br-cell-x *br-dvi*))
         t)
  (br-ok "a left click on the second bar's workspace cell names the second bar's connector"
         (br-click :dvi-surface (br-cell-x *br-dvi*))
         "rhizome-cmd switch-workspace 3 DVI-D-1")
  (br-ok "a left click on the first bar's workspace cell names the first bar's connector"
         (br-click :hdmi-surface (br-cell-x *br-hdmi*))
         "rhizome-cmd switch-workspace 3 HDMI-A-1")
  (br-ok "a left click on a module runs its :on-click command"
         (br-click :hdmi-surface (br-module-x *br-hdmi* :clock))
         "clock-click")
  (br-ok "a left click past every module runs nothing"
         (br-click :hdmi-surface (- +br-width+ 2))
         nil)
  (bar-pointer-event :leave (list :hdmi-surface)))

(br-case "a bar with no hitboxes"
  (br-render)
  ;; The first bar has not rendered since mapping; the second bar has
  ;; a workspace cell at X
  (let ((x (br-cell-x *br-dvi*)))
    (setf (gethash :hitboxes *br-hdmi*) nil)
    (br-ok "a left click on a bar with no hitboxes runs nothing"
           (br-click :hdmi-surface x)
           nil)
    (bar-pointer-event :leave (list :hdmi-surface))
    (br-ok "a left click on a surface that is no bar's runs nothing"
           (br-click :unknown-surface x)
           nil)
    (bar-pointer-event :leave (list :unknown-surface))
    (br-render)))

;;; --- The hover veil ---

(br-case "hover veil"
  (let ((clock-x (br-module-x *br-hdmi* :clock)))
    (bar-pointer-event :enter (list 1 :hdmi-surface clock-x 5))
    (br-ok "the veil is drawn only on the bar under the pointer"
           (br-render) '(10))
    (br-ok "right after a render the hover has not moved"
           (bar-hover-moved-p) nil)
    (bar-pointer-event :leave (list :hdmi-surface))
    (bar-pointer-event :enter (list 2 :dvi-surface clock-x 5))
    (br-ok "the same module on another bar is a hover change"
           (bar-hover-moved-p) t)
    (br-ok "the veil moves to the bar the pointer entered"
           (br-render) '(11))
    (bar-pointer-event :leave (list :dvi-surface))
    (br-ok "leaving every bar is a hover change" (bar-hover-moved-p) t)
    (br-ok "off every bar: no veil anywhere" (br-render) nil)))

(format t "~&=== ~A passed, ~A failed ===~%" *br-pass* *br-fail*)
(uiop:quit (if (zerop *br-fail*) 0 1))
