;;; float-stacking.lisp: floats render above every tile. The tiles
;;; carry no stacking order, so the tile rendered last can sit below
;;; the others; a float stacked against it would be hidden behind
;;; them. River's place requests are replaced by a model of the render
;;; list, so nothing here needs a compositor.
(ql:quickload :rhizome)

(in-package #:rhizome)

(configure '(:bar (:enabled nil) :theme (:titlebar nil)))

(defvar *fs-pass* 0)
(defvar *fs-fail* 0)

(defvar *render-list* nil
  "The model of river's render list, bottom first.")

(setf (symbol-function 'rwm:river-node-v1.place-top)
      (lambda (node)
        (setf *render-list*
              (append (remove node *render-list*) (list node)))
        nil)
      (symbol-function 'rwm:river-node-v1.place-above)
      (lambda (node other)
        (let* ((rest (remove node *render-list*))
               (at (1+ (position other rest))))
          (setf *render-list*
                (append (subseq rest 0 at) (list node) (subseq rest at))))
        nil))

(setf (symbol-function 'make-window-node)
      (lambda (win)
        (unless (window-node win)
          (setf (window-node win) (window-proxy win)))))

(dolist (fn '(set-window-position set-window-borders show-window
              hide-window message request-manage-dirty
              propose-window-dimensions recommend-dimension-bounds))
  (setf (symbol-function fn) (lambda (&rest args)
                               (declare (ignore args))
                               nil)))

(defun ok (name actual expected)
  "Count and print one check: ACTUAL is EQUAL to EXPECTED."
  (if (equal actual expected)
      (progn (incf *fs-pass*)
             (format t "~&PASS: ~A~%" name))
      (progn (incf *fs-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                     name actual expected))))

(defun fresh ()
  "Empty every table the checks touch."
  (setf *windows* (make-hash-table)
        *outputs* (make-hash-table)
        *seats* (make-hash-table)
        *output-workspace* (make-hash-table)
        *window-workspace* (make-hash-table)
        *minimized-windows* (make-hash-table)
        *raised-window* nil
        *render-list* nil))

(defun mk-out (proxy)
  "A registered 1920x1080 output showing workspace 1."
  (let ((out (make-instance 'rhizome-output :proxy proxy
                            :width 1920 :height 1080)))
    (setf (gethash proxy *outputs*) out
          (gethash out *output-workspace*) 1)
    out))

(defun mk-win (proxy out &key float)
  "A window on OUT's workspace 1 whose node is PROXY; floating at
800,80 with FLOAT."
  (let ((win (make-instance 'rhizome-window :proxy proxy)))
    (setf (gethash proxy *windows*) win
          (window-output win) out
          (window-width win) 300
          (window-height win) 300
          (window-node win) proxy)
    (assign-window-workspace win 1)
    (when float
      (setf (window-floating-p win) t
            (window-float-x win) 800
            (window-float-y win) 80
            (window-float-width win) 300
            (window-float-height win) 300))
    win))

(defun above-all-p (node others)
  "True when NODE sits above every node in OTHERS in the render list."
  (let ((at (position node *render-list*)))
    (and at
         (every (lambda (other)
                  (< (or (position other *render-list*) -1) at))
                others))))

(defun check-float-above-every-tile ()
  (fresh)
  (let* ((out (mk-out :fs-out))
         (left (mk-win :fs-left out))
         (top-right (mk-win :fs-top-right out))
         (bottom-right (mk-win :fs-bottom-right out))
         (float (mk-win :fs-float out :float t)))
    (declare (ignore float))
    ;; Render list, bottom first: the oldest tile, which the frame
    ;; tree renders last, is the lowest
    (setf *render-list* '(:fs-bottom-right :fs-left :fs-top-right :fs-float))
    (float-render-decisions out (list left top-right bottom-right))
    (ok "a float stacks above every tile, not only the last one rendered"
        (above-all-p :fs-float '(:fs-left :fs-top-right :fs-bottom-right))
        t)))

(defun check-raised-float-on-top ()
  (fresh)
  (let* ((out (mk-out :fs-out))
         (tile (mk-win :fs-tile out))
         (a (mk-win :fs-a out :float t))
         (b (mk-win :fs-b out :float t)))
    (declare (ignore b))
    (setf *render-list* '(:fs-a :fs-b :fs-tile)
          (window-focused-p a) t
          *raised-window* a)
    (float-render-decisions out (list tile))
    (ok "the raised float stacks above the other floats and the tiles"
        (above-all-p :fs-a '(:fs-b :fs-tile))
        t)
    (ok "every float stacks above the tiles"
        (above-all-p :fs-b '(:fs-tile))
        t)))

(dolist (check '(check-float-above-every-tile
                 check-raised-float-on-top))
  (handler-case (funcall check)
    (error (e)
      (ok (format nil "~(~A~) runs without error" check)
          (princ-to-string e) nil))))

(format t "~&=== ~A passed, ~A failed ===~%" *fs-pass* *fs-fail*)
(uiop:quit (if (zerop *fs-fail*) 0 1))
