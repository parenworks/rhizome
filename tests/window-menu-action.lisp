;;; window-menu-action.lisp: a window-menu action chosen with Enter or
;;; with a left click receives the window the menu was opened for. The
;;; menu's Restore entry restores a minimized window on both paths.
;;; Each Move to workspace entry moves the window to the workspace it
;;; names. No action runs for a window closed while its menu is open.
;;;
;;; Stubbed: the Wayland surface, layer-surface, pointer, and commit
;;; requests, the menu redraw (no shm buffer is made), and the manage
;;; and focus requests. The compositor, wl_shm, and layer shell globals
;;; hold placeholder values.
(ql:quickload :rhizome)

(in-package #:rhizome)

(configure '(:bar (:enabled nil)))

(defvar *menu-layer-proxy* nil
  "The layer surface the newest menu asked for.")

(setf *compositor* :fake-compositor
      *shm* :fake-shm
      *layer-shell* :fake-layer-shell)
(setf (symbol-function 'wl:wl-compositor.create-surface)
      (lambda (&rest a) (declare (ignore a)) :fake-surface)
      (symbol-function 'rwm:zwlr-layer-shell-v1.get-layer-surface)
      (lambda (&rest a)
        (declare (ignore a))
        (setf *menu-layer-proxy* (make-instance 'wl:wl-proxy)))
      (symbol-function 'wl:wl-seat.get-pointer)
      (lambda (&rest a)
        (declare (ignore a))
        (make-instance 'wl:wl-proxy)))
(dolist (fn '(rwm:zwlr-layer-surface-v1.set-size
              rwm:zwlr-layer-surface-v1.set-anchor
              rwm:zwlr-layer-surface-v1.set-keyboard-interactivity
              rwm:zwlr-layer-surface-v1.set-margin
              rwm:zwlr-layer-surface-v1.ack-configure
              rwm:zwlr-layer-surface-v1.destroy
              wl:wl-surface.commit
              wl:wl-surface.destroy
              wl:wl-pointer.release
              menu-redraw
              request-manage-dirty
              reassert-seat-focus))
  (setf (symbol-function fn)
        (lambda (&rest a) (declare (ignore a)) nil)))

(defun deliver (proxy &rest event)
  "Deliver EVENT to each of PROXY's hooks."
  (dolist (hook (wl:wl-proxy-hooks proxy))
    (apply hook event)))

(defun open-menu-for (win)
  "Open the window menu for WIN with a pointer and configure it.
Return the menu's wl_pointer proxy."
  (let ((seat (make-instance 'rhizome-seat :proxy :wma-seat
                                           :wl-seat-proxy :wma-wl-seat)))
    (menu-open win seat)
    (deliver *menu-layer-proxy* :configure 1 240 200)
    *menu-pointer*))

(defun make-minimized-window (proxy)
  "Register a minimized window called PROXY on a 1920x1080 output."
  (let ((out (make-instance 'rhizome-output :proxy :wma-out
                                            :width 1920 :height 1080)))
    (setf *windows* (make-hash-table)
          *outputs* (make-hash-table)
          (gethash :wma-out *outputs*) out)
    (let ((win (make-instance 'rhizome-window :proxy proxy :output out)))
      (setf (window-minimized-p win) t
            (gethash proxy *windows*) win)
      win)))

(defun recording-action (sink)
  "An action that pushes the window it receives onto the cons SINK."
  (lambda (w) (push w (car sink))))

(defun make-workspace-window (proxy workspace)
  "Register a window called PROXY, not minimized, on WORKSPACE."
  (let ((win (make-minimized-window proxy)))
    (setf (window-minimized-p win) nil)
    (assign-window-workspace win workspace)
    win))

(defun move-label (win n)
  "The label of the open menu's entry that moves WIN to workspace N."
  (format nil "Move to workspace ~A" (workspace-label (window-output win) n)))

(defun choose-entry (label)
  "Hover the open menu's entry named LABEL. Return its index, or NIL."
  (let ((idx (position label *menu-items* :key #'first :test #'equal)))
    (setf *menu-hover* (or idx -1))
    idx))

(defun forget-window (win)
  "Drop WIN from *WINDOWS*, *WINDOW-WORKSPACE*, and *MINIMIZED-WINDOWS*.
A subset of the :closed handler's cleanup, enough to fail the menu's
liveness check."
  (remhash (window-proxy win) *windows*)
  (remhash win *window-workspace*)
  (remhash win *minimized-windows*))

(defmacro check (form)
  "FORM's value, or :ERROR when evaluating it signals an error."
  `(handler-case ,form
     (error (e)
       (format t "~&;   (error: ~A)~%" e)
       :error)))

(let ((pass 0) (fail 0))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass) (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected)))))

    ;; --- Enter ---

    (let* ((win (make-minimized-window :wma-enter))
           (sink (list nil)))
      (open-menu-for win)
      (ok "Enter: the menu's first entry is Restore"
          (first (first *menu-items*)) "Restore")
      (setf (rest (first *menu-items*)) (recording-action sink)
            *menu-hover* 0)
      (check (menu-handle-key 65293))
      (ok "Enter: the chosen action receives the menu's window"
          (and (eq (first (car sink)) win) t) t)
      (ok "Enter: closing the menu clears its window"
          *menu-window* nil))

    (let ((win (make-minimized-window :wma-enter-restore)))
      (open-menu-for win)
      (setf *menu-hover* 0)
      (check (menu-handle-key 65293))
      (ok "Enter: Restore restores the minimized window"
          (window-minimized-p win) nil))

    ;; --- Left click ---

    (let* ((win (make-minimized-window :wma-click))
           (sink (list nil))
           (pointer (open-menu-for win)))
      (ok "click: the menu has a pointer with a hook"
          (and pointer (wl:wl-proxy-hooks pointer) t) t)
      (setf (rest (first *menu-items*)) (recording-action sink)
            *menu-hover* 0)
      (check (deliver pointer :button 1 0 272 :pressed))
      (ok "click: the chosen action receives the menu's window"
          (and (eq (first (car sink)) win) t) t)
      (ok "click: closing the menu clears its window"
          *menu-window* nil))

    (let* ((win (make-minimized-window :wma-click-restore))
           (pointer (open-menu-for win)))
      (setf *menu-hover* 0)
      (check (deliver pointer :button 1 0 272 :pressed))
      (ok "click: Restore restores the minimized window"
          (window-minimized-p win) nil))

    ;; --- Move to workspace ---

    (let ((win (make-workspace-window :wma-move-enter 1)))
      (open-menu-for win)
      (ok "Enter: the menu offers Move to workspace 2"
          (and (choose-entry (move-label win 2)) t) t)
      (check (menu-handle-key 65293))
      (ok "Enter: Move to workspace 2 puts the window on workspace 2"
          (window-workspace win) 2))

    (let* ((win (make-workspace-window :wma-move-click 1))
           (pointer (open-menu-for win)))
      (ok "click: the menu offers Move to workspace 3"
          (and (choose-entry (move-label win 3)) t) t)
      (check (deliver pointer :button 1 0 272 :pressed))
      (ok "click: Move to workspace 3 puts the window on workspace 3"
          (window-workspace win) 3))

    ;; --- A window closed while its menu is open ---

    (let* ((win (make-workspace-window :wma-closed-enter 1))
           (sink (list nil)))
      (open-menu-for win)
      (forget-window win)
      (setf (rest (first *menu-items*)) (recording-action sink)
            *menu-hover* 0)
      (check (menu-handle-key 65293))
      (ok "Enter: no action runs for a window closed while its menu is open"
          (car sink) nil))

    (let* ((win (make-workspace-window :wma-closed-click 1))
           (sink (list nil))
           (pointer (open-menu-for win)))
      (forget-window win)
      (setf (rest (first *menu-items*)) (recording-action sink)
            *menu-hover* 0)
      (check (deliver pointer :button 1 0 272 :pressed))
      (ok "click: no action runs for a window closed while its menu is open"
          (car sink) nil))

    (let ((win (make-workspace-window :wma-closed-move 1)))
      (open-menu-for win)
      (choose-entry (move-label win 2))
      (forget-window win)
      (check (menu-handle-key 65293))
      (ok "Enter: Move leaves a closed window out of the workspace table"
          (nth-value 1 (gethash win *window-workspace*)) nil)))

  (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
  (uiop:quit (if (zerop fail) 0 1)))
