;;; Tests ? in the prefix map: under the default prefix key and after
;;; set-prefix-key moves it, ? shows the same bindings listing as
;;; C-t h b, it adds no top-level grab, and a user binding or unbind of
;;; ? overrides the default and holds through a rebuild of the
;;; defaults and a move of the prefix key. One section presses the
;;; prefix key through its river grab, then ? on the capture surface as
;;; river delivers it: evdev 53 with Shift in the depressed mask. River
;;; requests and surfaces are stubbed; message records what it would
;;; show.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0)
      (shown '())
      (question (make-key 63)))
  (labels ((ok (name actual expected)
             (if (equal actual expected)
                 (progn (incf pass)
                        (format t "~&PASS: ~A~%" name))
                 (progn (incf fail)
                        (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                name actual expected))))
           (effective (keys)
             ;; The binding KEYS reach from *top-map*, or NIL when a key
             ;; on the way is unbound or :undefined
             (let ((map *top-map*))
               (loop for (key . more) on keys
                     for binding = (keymap-lookup map key)
                     do (cond ((or (null binding) (undefined-binding-p binding))
                               (return nil))
                              ((null more)
                               (return binding))
                              (t
                               (setf map (binding-keymap binding))
                               (unless map (return nil)))))))
           (press (spec)
             ;; The message the command at SPEC shows, or NIL when SPEC
             ;; reaches no command
             (let* ((keys (kbd spec))
                    (binding (effective keys)))
               (setf shown '())
               (when (and binding (null (binding-keymap binding)))
                 (call-binding binding (make-key-event (car (last keys)))))
               (first shown)))
           (press-grab (spec)
             ;; River's grab of SPEC's key firing :pressed, through the
             ;; hook grab-key installs
             (let ((grab (grab-key :seat-proxy (first (kbd spec)) nil)))
               (dolist (hook (wl:wl-proxy-hooks grab))
                 (funcall hook :pressed))))
           (keyboard-event (keyboard &rest event)
             ;; One wl_keyboard EVENT through the hooks
             ;; setup-keyboard-handler installs on KEYBOARD
             (dolist (hook (wl:wl-proxy-hooks keyboard))
               (apply hook event)))
           (listing ()
             ;; The message describe-prefix-bindings shows
             (setf shown '())
             (describe-prefix-bindings)
             (first shown)))

    ;; River-touching stubs; message records its text
    (dolist (fn '(show-message message-hide request-manage-dirty))
      (setf (symbol-function fn)
            (lambda (&rest args) (declare (ignore args)) nil)))
    (setf (symbol-function 'message)
          (lambda (fmt &rest args)
            (push (apply #'format nil fmt args) shown)
            nil))
    (setf (symbol-function 'rwm:river-xkb-bindings-v1.get-xkb-binding)
          (lambda (&rest args)
            (declare (ignore args))
            (make-instance 'wl:wl-proxy))
          (symbol-function 'rwm:river-xkb-binding-v1.enable)
          (lambda (&rest args) (declare (ignore args)) nil))
    ;; The capture surface needs a compositor: arm the sequence state
    ;; without it
    (setf (symbol-function 'prefix-capture-available-p) (lambda () t)
          (symbol-function 'open-prefix-capture-surface)
          (lambda () (setf *prefix-mode-active* t)))
    (setf *xkb-bindings-proxy* nil
          *prefix-mode-active* nil
          *prefix-current-map* nil
          *prefix-state* nil
          *minor-mode-stack* nil)
    (clear-user-keymaps)
    (set-prefix-key "C-t")
    (setup-default-keybindings)

    ;; --- ? under the default prefix key ---
    (ok "kbd reads ? as keysym 63 with no modifiers"
        (kbd "?") (list question))
    (ok "? is documented in the default prefix map"
        (keymap-binding-doc *default-prefix-map* question) "list bindings")
    (ok "? resolves through the prefix map to the default layer"
        (eq (nth-value 1 (keymap-lookup *prefix-map* question))
            *default-prefix-map*)
        t)
    (let ((expected (listing)))
      (ok "the bindings listing names ?"
          (and (stringp expected) (search "? (list bindings)" expected) t)
          t)
      (ok "C-t ? shows the listing C-t h b shows"
          (list (press "C-t ?") (press "C-t h b"))
          (list expected expected)))

    ;; --- No top-level grab ---
    (let ((grabs (key-grab-set)))
      (format t "~&GRABS ~D top-level keys~%" (length grabs))
      (ok "no top-level grab carries ?"
          (remove 63 grabs :key #'key-keysym :test-not #'eql)
          nil))

    ;; --- C-t ? as river delivers it ---
    ;; C-t arrives as its grab firing; ? arrives on the capture surface
    ;; as evdev 53 with Shift (xkb mask bit 0) depressed
    (setf *seats* (make-hash-table)
          *grabbed-keys* (make-hash-table :test 'equal)
          *active-bindings* nil)
    (let ((keyboard (make-instance 'wl:wl-proxy))
          (expected (listing)))
      (setup-keyboard-handler nil keyboard)
      (setf shown '())
      (press-grab "C-t")
      (ok "the C-t grab enters the prefix map"
          (list *prefix-mode-active* (eq *prefix-root-map* *prefix-map*))
          '(t t))
      (keyboard-event keyboard :modifiers 0 1 0 0 0)
      (keyboard-event keyboard :key 0 0 53 :pressed)
      (keyboard-event keyboard :key 0 0 53 :released)
      (keyboard-event keyboard :modifiers 0 0 0 0 0)
      (ok "C-t then Shift+evdev 53 shows the listing and ends the sequence"
          (list (first shown) *prefix-mode-active*)
          (list expected nil)))
    (setf *grabbed-keys* (make-hash-table :test 'equal)
          *active-bindings* nil)

    ;; --- ? follows the prefix key ---
    (set-prefix-key "C-'")
    (let ((expected (listing)))
      (ok "after set-prefix-key, C-' ? shows the listing C-' h b shows"
          (list (press "C-' ?") (press "C-' h b"))
          (list expected expected))
      (ok "after set-prefix-key, C-t ? reaches nothing"
          (effective (kbd "C-t ?")) nil))
    (set-prefix-key "C-t")

    ;; --- A user binding of ? overrides the default ---
    (let ((user-fn (lambda () (message "user ?"))))
      (define-key *prefix-map* "?" user-fn)
      (ok "a user binding of ? replaces the listing"
          (list (eq (effective (kbd "C-t ?")) user-fn) (press "C-t ?"))
          (list t "user ?"))
      (setup-default-keybindings)
      (ok "the user binding of ? holds through a rebuild of the defaults"
          (eq (effective (kbd "C-t ?")) user-fn) t)
      (set-prefix-key "C-'")
      (ok "the user binding of ? follows the prefix key"
          (eq (effective (kbd "C-' ?")) user-fn) t)
      (set-prefix-key "C-t")
      (ok "C-t h b still shows the listing beside a user ?"
          (press "C-t h b") (listing)))

    ;; --- A user unbind of ? removes it ---
    (clear-user-keymaps)
    (undefine-key *prefix-map* "?")
    (setup-default-keybindings)
    (ok "a user unbind of ? holds through a rebuild of the defaults"
        (list (effective (kbd "C-t ?")) (press "C-t ?"))
        '(nil nil))
    (set-prefix-key "C-'")
    (ok "a user unbind of ? holds through a move of the prefix key"
        (list (effective (kbd "C-' ?")) (press "C-' ?"))
        '(nil nil))
    (set-prefix-key "C-t")
    (clear-user-keymaps)
    (ok "clearing the user keymaps restores the default ?"
        (and (press "C-t ?") (equal (press "C-t ?") (listing)))
        t)

    (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
    (unless (zerop fail) (uiop:quit 1))))

(uiop:quit 0)
