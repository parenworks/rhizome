;;; Tests for river_layer_shell_seat_v1 focus events, delivered as
;;; wayflan reads them: built by the readers wayflan generates from the
;;; protocol file and dispatched through its own hook dispatch.
;;; River requests are stubbed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0) (manage-requests 0) (river '()) (hook-count 0)
      (seat-names '()) (ls-seats '()))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass)
                      (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected)))))

    (flet ((seat-name-of (seat-proxy)
             (cdr (assoc (gethash seat-proxy *seats*) seat-names))))
      ;; Record river requests instead of sending them
      (dolist (fn '(message show-message message-hide))
        (setf (symbol-function fn) (lambda (&rest args)
                                     (declare (ignore args))
                                     nil)))
      (setf (symbol-function 'request-manage-dirty)
            (lambda (&rest args)
              (declare (ignore args))
              (incf manage-requests)
              nil)
            (symbol-function 'rwm:zwlr-layer-surface-v1.destroy)
            (lambda (x)
              (push (list :destroy-layer x) river)
              nil)
            (symbol-function 'wl:wl-surface.destroy)
            (lambda (x)
              (push (list :destroy-surface x) river)
              nil)
            (symbol-function 'rwm:river-seat-v1.set-xcursor-theme)
            (lambda (&rest args)
              (declare (ignore args))
              nil)
            (symbol-function 'rwm:river-seat-v1.get-pointer-binding)
            (lambda (&rest args)
              (declare (ignore args))
              (make-instance 'wl:wl-proxy))
            ;; The generated readers declare the layer shell seat type
            (symbol-function 'rwm:river-layer-shell-v1.get-seat)
            (lambda (layer-shell seat-proxy)
              (declare (ignore layer-shell))
              (let ((ls (make-instance 'rwm:river-layer-shell-seat-v1)))
                (push (cons seat-proxy ls) ls-seats)
                ls))
            (symbol-function 'rwm:river-seat-v1.focus-window)
            (lambda (seat-proxy window-proxy)
              (push (list :focus (seat-name-of seat-proxy) window-proxy) river)
              nil)
            (symbol-function 'rwm:river-seat-v1.clear-focus)
            (lambda (seat-proxy)
              (push (list :clear (seat-name-of seat-proxy)) river)
              nil)
            ;; The manage pass tiles and sizes the test windows
            (symbol-function 'rwm:river-window-v1.set-tiled)
            (lambda (&rest args)
              (declare (ignore args))
              nil)
            (symbol-function 'rwm:river-window-v1.propose-dimensions)
            (lambda (&rest args)
              (declare (ignore args))
              nil)))

    (labels ((reset ()
               (setf *seats* (make-hash-table)
                     *windows* (make-hash-table)
                     *seats-with-pointer-bindings* (make-hash-table)
                     *pending-focus-requests* nil
                     *pending-close-requests* nil
                     *pending-pointer-warps* nil
                     *pointer-bindings* nil
                     *prefix-state* nil
                     *prefix-mode-active* nil
                     *expose-active* nil
                     *river-layer-shell* :layer-shell
                     manage-requests 0
                     hook-count 0
                     river nil
                     seat-names nil
                     ls-seats nil))
             (readers ()
               ;; Indexed by opcode: 0 focus_exclusive,
               ;; 1 focus_non_exclusive, 2 focus_none
               (slot-value (find-class 'rwm:river-layer-shell-seat-v1)
                           'wl::%event-table))
             (new-seat (name)
               (let ((proxy (make-instance 'rwm:river-seat-v1)))
                 (with-output-to-string (*standard-output*)
                   (register-seat proxy))
                 (let ((seat (gethash proxy *seats*)))
                   (push (cons seat name) seat-names)
                   (values seat (cdr (assoc proxy ls-seats))))))
             (deliver (ls-seat opcode)
               (with-output-to-string (*standard-output*)
                 (handler-case
                     (let ((event (funcall (aref (readers) opcode) ls-seat nil)))
                       (wl::%dispatch-event ls-seat event))
                   (error (e)
                     (format t "~&DELIVERY ERROR: ~A~%" e)))))
             (make-win (proxy)
               (setf (gethash proxy *windows*)
                     (make-instance 'rhizome-window :proxy proxy)))
             (give-focus (win seat)
               (setf (seat-focused-window seat) win
                     (window-focused-p win) t))
             (proxy-of (x)
               (and x (window-proxy x)))
             (pending ()
               (mapcar (lambda (r)
                         (list (proxy-of (car r))
                               (cdr (assoc (cdr r) seat-names))))
                       *pending-focus-requests*))
             (close-prefix ()
               (let ((h (make-hash-table)))
                 (setf (gethash :layer-surface h) :lf-ls
                       (gethash :surface h) :lf-surface
                       *prefix-state* h))
               (exit-prefix-mode))
             (start ()
               ;; One seat focused on a live :la
               (reset)
               (multiple-value-bind (seat ls) (new-seat :seat-1)
                 (let ((a (make-win :la)))
                   (give-focus a seat)
                   (values seat ls a)))))

      ;; Wayflan's own reading of the three events
      (reset)
      (multiple-value-bind (seat ls) (new-seat :seat-1)
        (declare (ignore seat))
        (ok "wayflan reads the layer shell seat events as dashed keywords"
            (loop for i below 3 collect (first (funcall (aref (readers) i) ls nil)))
            '(:focus-exclusive :focus-non-exclusive :focus-none))
        (ok "registering a seat hooks its layer shell seat"
            (length (wl:wl-proxy-hooks ls))
            1))

      ;; focus_none hands the keyboard back to the focused window
      (multiple-value-bind (seat ls a) (start)
        (let* ((handler (lambda (&rest args)
                          (declare (ignore args))
                          (incf hook-count)))
               (text (progn (add-hook :focus-changed handler)
                            (deliver ls 2))))
          (ok "focus_none queues focus for the focused window"
              (pending)
              '((:la :seat-1)))
          (ok "focus_none asks for a manage sequence"
              (plusp manage-requests)
              t)
          (ok "focus_none is logged"
              (and (search "layer shell focus none" text) t)
              t)
          (ok "focus_none leaves the seat focus unchanged"
              (list (proxy-of (seat-focused-window seat))
                    (and (window-focused-p a) t))
              '(:la t))
          (ok "focus_none runs no focus-changed hook"
              hook-count
              0)
          (remove-hook :focus-changed handler)
          (setf river nil)
          (flush-focus-requests)
          (ok "the manage pass after focus_none sends focus to the focused window"
              (remove-if-not (lambda (e) (eq (first e) :focus)) river)
              '((:focus :seat-1 :la)))))

      ;; focus_none while the prefix capture is open
      (multiple-value-bind (seat ls) (start)
        (declare (ignore seat))
        (setf *prefix-mode-active* t
              *prefix-state* (make-hash-table))
        (let ((text (deliver ls 2)))
          (ok "focus_none during the prefix capture queues no window focus"
              (list (pending) manage-requests)
              '(nil 0))
          (ok "focus_none during the prefix capture is still logged"
              (and (search "layer shell focus none" text) t)
              t))
        (setf *prefix-mode-active* nil
              *prefix-state* nil)
        (deliver ls 2)
        (ok "focus_none once the prefix capture has closed queues the focused window"
            (pending)
            '((:la :seat-1))))

      ;; focus_exclusive only logs
      (multiple-value-bind (seat ls) (start)
        (declare (ignore seat))
        (let ((text (deliver ls 0)))
          (ok "focus_exclusive is logged"
              (and (search "layer shell exclusive focus" text) t)
              t)
          (ok "focus_exclusive queues no focus request"
              (list (pending) manage-requests)
              '(nil 0))))

      ;; focus_non_exclusive only logs
      (multiple-value-bind (seat ls) (start)
        (declare (ignore seat))
        (let ((text (deliver ls 1)))
          (ok "focus_non_exclusive is logged"
              (and (search "layer shell non-exclusive focus" text) t)
              t)
          (ok "focus_non_exclusive queues no focus request"
              (list (pending) manage-requests)
              '(nil 0))))

      ;; A seat with no focused window
      (reset)
      (multiple-value-bind (seat ls) (new-seat :seat-1)
        (declare (ignore seat))
        (make-win :la)
        (deliver ls 2)
        (ok "focus_none with no focused window queues nothing"
            (list (pending) manage-requests)
            '(nil 0)))

      ;; A seat whose focused window is no longer registered
      (reset)
      (multiple-value-bind (seat ls) (new-seat :seat-1)
        (make-win :la)
        (give-focus (make-instance 'rhizome-window :proxy :ld) seat)
        (deliver ls 2)
        (ok "focus_none with a closed focused window queues nothing"
            (pending)
            nil))

      ;; The teardown fallback and focus_none together
      (multiple-value-bind (seat ls) (start)
        (declare (ignore seat))
        (close-prefix)
        (deliver ls 2)
        (ok "a prefix teardown and focus_none queue one request per seat"
            (pending)
            '((:la :seat-1))))

      ;; focus_none on one seat covers every seat
      (multiple-value-bind (seat-1 ls-1) (start)
        (declare (ignore seat-1))
        (let ((seat-2 (new-seat :seat-2))
              (b (make-win :lb)))
          (give-focus b seat-2)
          (deliver ls-1 2)
          (ok "focus_none on one seat re-queues every seat's focused window"
              (sort (pending) #'string< :key #'prin1-to-string)
              '((:la :seat-1) (:lb :seat-2)))))

      ;; Leaving a key sequence and opening the next in one step
      (dolist (fn '(rwm:zwlr-layer-surface-v1.set-anchor
                    rwm:zwlr-layer-surface-v1.set-size
                    rwm:zwlr-layer-surface-v1.set-keyboard-interactivity
                    wl:wl-surface.commit))
        (setf (symbol-function fn)
              (lambda (&rest args) (declare (ignore args)) nil)))
      (setf (symbol-function 'wl:wl-compositor.create-surface)
            (lambda (&rest args) (declare (ignore args)) :lf-surface)
            (symbol-function 'rwm:zwlr-layer-shell-v1.get-layer-surface)
            (lambda (&rest args)
              (declare (ignore args))
              (make-instance 'wl:wl-proxy)))
      (let ((*compositor* :lf-compositor)
            (*shm* :lf-shm)
            (*layer-shell* :lf-layer-shell))
        (multiple-value-bind (seat ls) (start)
          (declare (ignore seat ls))
          (with-output-to-string (*standard-output*)
            (enter-prefix-mode)
            ;; The prefix key again: the sequence ends and a new one opens
            (enter-prefix-mode))
          (ok "leaving a key sequence and opening the next queues no window focus"
              (list (pending) *prefix-mode-active*)
              '(nil t))
          (with-output-to-string (*standard-output*)
            (exit-prefix-mode)
            (enter-prefix-mode))
          (ok "an action that opens the next key sequence queues no window focus"
              (list (pending) *prefix-mode-active*)
              '(nil t))
          (with-output-to-string (*standard-output*)
            (exit-prefix-mode))
          (ok "closing the last key sequence gives the window its focus back"
              (pending)
              '((:la :seat-1))))
        (multiple-value-bind (seat ls) (start)
          (declare (ignore ls))
          (with-output-to-string (*standard-output*)
            (queue-clear-focus seat)
            (enter-prefix-mode))
          (ok "a focus clear queued before a key sequence opens is still sent"
              (pending)
              '((nil :seat-1)))
          (with-output-to-string (*standard-output*)
            (exit-prefix-mode)))

        ;; Window focus that arrives while a key sequence is open: a
        ;; window mapped, the focused window closed, an IPC command
        (labels ((tiled-world ()
                   ;; One output showing workspace 1, one seat
                   (reset)
                   (setf *outputs* (make-hash-table)
                         *output-workspace* (make-hash-table)
                         *window-workspace* (make-hash-table)
                         *minimized-windows* (make-hash-table)
                         *window-number-map* (make-hash-table)
                         *frame-trees* (make-hash-table :test 'equal)
                         *current-frames* (make-hash-table :test 'equal)
                         *scroll-states* (make-hash-table :test 'equal)
                         *pending-autofocus* nil
                         *selected-output* nil
                         *key-sequence-output* nil)
                   (let ((out (make-instance 'rhizome-output :proxy :lf-out
                                             :width 1920 :height 1080)))
                     (setf (gethash :lf-out *outputs*) out
                           (gethash out *output-workspace*) 1)
                     (values (new-seat :seat-1) out)))
                 (tiled-win (proxy out)
                   (let ((win (make-win proxy)))
                     (setf (window-output win) out)
                     (assign-window-workspace win 1)
                     (frame-push-window win (frame-tree-for out 1))
                     win))
                 (focus-sent ()
                   ;; The focus_window requests one manage pass sends
                   (setf river nil)
                   (with-output-to-string (*standard-output*)
                     (flush-focus-requests))
                   (reverse (remove-if-not (lambda (e) (eq (first e) :focus))
                                           river)))
                 (open-sequence ()
                   (with-output-to-string (*standard-output*)
                     (enter-prefix-mode)))
                 (close-sequence ()
                   (with-output-to-string (*standard-output*)
                     (exit-prefix-mode))))
          (multiple-value-bind (seat out) (tiled-world)
            (focus-window (tiled-win :la out) seat)
            (focus-sent)
            (open-sequence)
            ;; The manage pass's auto-focus of a newly mapped window
            (setf *pending-autofocus* (tiled-win :lc out))
            (with-output-to-string (*standard-output*)
              (on-manage-sequence))
            (ok "a window mapped during a key sequence is focused in the window manager"
                (proxy-of (seat-focused-window seat))
                :lc)
            (ok "a window mapped during a key sequence gets no focus from river while the key sequence is open"
                (focus-sent)
                nil)
            (close-sequence)
            (ok "closing the key sequence focuses the window mapped during it"
                (focus-sent)
                '((:focus :seat-1 :lc))))
          (multiple-value-bind (seat out) (tiled-world)
            (let ((a (tiled-win :la out)))
              (tiled-win :lb out)
              (focus-window a seat)
              (focus-sent)
              (open-sequence)
              (with-output-to-string (*standard-output*)
                (handle-window-event a :closed))
              (ok "closing the focused window during a key sequence sends no window focus while the key sequence is open"
                  (focus-sent)
                  nil)
              (close-sequence)
              (ok "closing the key sequence focuses the window that took over from the closed one"
                  (focus-sent)
                  '((:focus :seat-1 :lb)))))
          (multiple-value-bind (seat out) (tiled-world)
            (let ((a (tiled-win :la out)))
              (tiled-win :lb out)
              (focus-window a seat)
              (focus-sent)
              (open-sequence)
              (with-output-to-string (*standard-output*)
                (ipc-dispatch-line "focus-next"))
              (ok "an IPC focus command during a key sequence moves focus in the window manager"
                  (proxy-of (seat-focused-window seat))
                  :lb)
              (ok "an IPC focus command during a key sequence sends no window focus while the key sequence is open"
                  (focus-sent)
                  nil)
              (close-sequence)
              (ok "closing the key sequence focuses the window the IPC command chose"
                  (focus-sent)
                  '((:focus :seat-1 :lb))))))))

    (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
    (unless (zerop fail) (uiop:quit 1))))

(uiop:quit 0)
