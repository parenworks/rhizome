;;; Tests for the output keyboard commands and new windows act on: the
;;; output holding keyboard focus, including an empty focused frame,
;;; whatever the pointer rests on. Focusing a frame and a workspace
;;; switch that clears focus make their output current. A prefix key
;;; sequence keeps the output current at its prefix key for its own
;;; commands, and leaves no trace once it ends. Two fake outputs side
;;; by side and one seat; river requests are stubbed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; The default C-' bindings, as at startup
(setup-default-prefix-bindings)

;; Never start the bar from a test run; keep geometry exact
(configure '(:bar (:enabled nil)
             :animations (:enabled nil)
             :pointer (:warp-on-switch nil)
             :frames (:focus-empty t)
             :tiling (:auto-split nil)))

(defconstant +ko-escape+ 65307)

(defconstant +ko-f12+ 65481)

(let ((pass 0) (fail 0))
  (labels ((ok (name actual expected)
             (if (equal actual expected)
                 (progn (incf pass)
                        (format t "~&PASS: ~A~%" name))
                 (progn (incf fail)
                        (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                name actual expected))))
           (try (name thunk expected)
             ;; An error is a failure, not a crash: every case reports
             (ok name
                 (handler-case (funcall thunk)
                   (error (e) (list :error (princ-to-string e))))
                 expected)))

    ;; Record nothing, touch no river object
    (dolist (fn '(propose-window-dimensions set-window-tiled-state
                  make-window-node set-window-borders show-window
                  hide-window message show-message message-hide
                  request-manage-dirty recommend-dimension-bounds
                  set-window-clip-box set-window-position))
      (setf (symbol-function fn) (lambda (&rest args)
                                   (declare (ignore args))
                                   nil)))
    ;; The capture surface opens without river
    (let ((open-capture (lambda () (setf *prefix-mode-active* t))))
      (setf (symbol-function 'open-prefix-capture-surface) open-capture
            (symbol-function 'prefix-capture-available-p)
            (lambda () t))

      (let (samsung apple seat (seen '()))
        (labels ((reset ()
                   (setf *windows* (make-hash-table)
                         *outputs* (make-hash-table)
                         *seats* (make-hash-table)
                         *output-workspace* (make-hash-table)
                         *window-workspace* (make-hash-table)
                         *minimized-windows* (make-hash-table)
                         *frame-trees* (make-hash-table :test 'equal)
                         *current-frames* (make-hash-table :test 'equal)
                         *pending-focus-requests* nil
                         *pending-autofocus* nil
                         *last-registered-window* nil
                         *selected-output* nil
                         *key-sequence-output* nil
                         *prefix-mode-active* nil
                         *prefix-state* nil
                         seen nil)
                   ;; The Samsung registers first, so it is also the
                   ;; first-output fallback; the operator works on the
                   ;; Apple to its right
                   (setf samsung (make-instance 'rhizome-output
                                                :proxy :samsung :x 0 :y 0
                                                :width 1920 :height 1080)
                         apple (make-instance 'rhizome-output
                                              :proxy :apple :x 1920 :y 0
                                              :width 2560 :height 1440)
                         seat (make-instance 'rhizome-seat :proxy :seat)
                         (gethash :samsung *outputs*) samsung
                         (gethash :apple *outputs*) apple
                         (gethash :seat *seats*) seat
                         (gethash samsung *output-workspace*) 1
                         (gethash apple *output-workspace*) 1))
                 (manage-pass ()
                   (maphash (lambda (proxy out)
                              (declare (ignore proxy))
                              (apply-layout-for-output out))
                            *outputs*))
                 (open-on (proxy output)
                   ;; A window that opens on OUTPUT and takes focus
                   (let ((win (make-instance 'rhizome-window :proxy proxy
                                             :app-id (string proxy))))
                     (setf (gethash proxy *windows*) win
                           (window-output win) output)
                     (assign-window-workspace win 1)
                     (manage-pass)
                     (focus-window win seat)
                     win))
                 (new-window ()
                   ;; A window that maps in the next manage pass
                   (let ((win (make-instance 'rhizome-window :proxy :new
                                             :app-id "kitty")))
                     (setf (gethash :new *windows*) win)
                     (manage-pass)
                     win))
                 (bind-f12 (action)
                   ;; F12 in the prefix map runs ACTION
                   (bind-key-sequence '*prefix-map*
                                      (ensure-key-sequence +ko-f12+)
                                      action))
                 (pointer-at (output)
                   (setf (seat-pointer-x seat) (+ (output-x output) 100)
                         (seat-pointer-y seat) 100))
                 (empty-leaf (output)
                   (find-if-not #'frame-windows
                                (frame-leaves (frame-tree-for output 1))))
                 (scene ()
                   ;; The Apple: a user split whose second frame is
                   ;; empty, and two windows in the first, one hidden.
                   ;; The Samsung: a browser over a hidden window.
                   ;; Keyboard focus ends on the Apple's visible window;
                   ;; the pointer rests on the Samsung.
                   (reset)
                   (open-on :hidden-b samsung)
                   (open-on :browser samsung)
                   (let ((term (open-on :term apple)))
                     (split-horizontal apple)
                     (open-on :hidden-a apple)
                     (focus-window term seat)
                     (pointer-at samsung)
                     term))
                 (focus-empty-frame ()
                   (focus-frame apple 1 (empty-leaf apple)))
                 (from-samsung-to-empty-frame ()
                   ;; The scene, with keyboard focus moved to the
                   ;; Samsung and from there into the Apple's empty
                   ;; frame (fselect or a click)
                   (scene)
                   (focus-output samsung)
                   (focus-empty-frame))
                 (name (output)
                   (cond ((eq output apple) :apple)
                         ((eq output samsung) :samsung)
                         (t output))))

          ;; --- The scene itself ---

          (scene)
          (try "the scene has an empty frame on the Apple"
               (lambda () (and (empty-leaf apple) t))
               t)
          (try "with a window focused on the Apple, the Apple is current"
               (lambda () (name (current-output)))
               :apple)

          ;; --- An empty focused frame ---

          (scene)
          (focus-window (gethash :browser *windows*) seat)
          (focus-empty-frame)
          (try "a click from the Samsung's browser into the Apple's empty frame makes the Apple current"
               (lambda () (list (focused-window) (name (current-output))))
               '(nil :apple))

          (from-samsung-to-empty-frame)
          (try "focus moved from the Samsung straight into the Apple's empty frame makes the Apple current"
               (lambda () (list (focused-window) (name (current-output))))
               '(nil :apple))

          ;; --- Frame focus by direction into an empty frame ---

          (scene)
          (focus-output samsung)
          (focus-frame-direction apple 1 :right)
          (try "focus moved by direction into the Apple's empty frame makes the Apple current"
               (lambda () (list (focused-window) (name (current-output))))
               '(nil :apple))

          ;; --- A switch to an empty workspace clears focus there ---

          (scene)
          ;; The selection names the Samsung while the Apple's window
          ;; holds focus
          (setf *selected-output* samsung)
          (switch-workspace 2 apple)
          (try "a switch that clears the Apple's focus makes the Apple current"
               (lambda () (list (focused-window) (name (current-output))))
               '(nil :apple))

          ;; --- Prefix commands act on the focused frame's output ---

          (from-samsung-to-empty-frame)
          (try "pull-hidden-next from the prefix map pulls onto the Apple"
               (lambda ()
                 (enter-prefix-mode)
                 ;; The Apple's hidden window, behind the visible one
                 (let ((pulled (find-if-not
                                (lambda (w)
                                  (member w (visible-frame-windows apple 1)))
                                (windows-on-workspace apple 1))))
                   (prefix-handle-key (char-code #\n))
                   (list (name (window-output pulled))
                         (eq (window-frame pulled) (current-frame-for apple 1))
                         (eq (frame-current-window
                              (current-frame-for samsung 1))
                             (gethash :browser *windows*)))))
               '(:apple t t))
          (exit-prefix-mode)

          ;; --- New windows open on the focused frame's output ---

          (from-samsung-to-empty-frame)
          (let ((new (new-window)))
            (ok "a new window opens in the Apple's empty focused frame"
                (list (name (window-output new))
                      (eq (window-frame new) (current-frame-for apple 1)))
                '(:apple t)))

          ;; --- A key sequence keeps the output current at its prefix key ---

          (reset)
          (pointer-at samsung)
          (enter-prefix-mode)
          (pointer-at apple)
          (try "with nothing ever focused, the output at prefix entry holds"
               (lambda () (name (current-output)))
               :samsung)
          (exit-prefix-mode)

          (reset)
          (bind-f12 (lambda () (push (name (current-output)) seen)))
          (pointer-at samsung)
          (enter-prefix-mode)
          (pointer-at apple)
          (prefix-handle-key +ko-f12+)
          (try "a command the sequence runs acts on the output at prefix entry"
               (lambda () (list *prefix-mode-active* seen))
               '(nil (:samsung)))
          (try "once that command has run, the pointer's output is current"
               (lambda () (name (current-output)))
               :apple)

          (reset)
          (bind-f12 (lambda () (enter-prefix-mode)))
          (pointer-at samsung)
          (enter-prefix-mode)
          (pointer-at apple)
          (prefix-handle-key +ko-f12+)
          (try "a command that opens its own key sequence keeps it on the output at prefix entry"
               (lambda () (list *prefix-mode-active* (name (current-output))))
               '(t :samsung))
          (exit-prefix-mode)

          (reset)
          (bind-f12 (lambda () (focus-output apple :warp nil)))
          (pointer-at samsung)
          (enter-prefix-mode)
          (prefix-handle-key +ko-f12+)
          (try "a command in the sequence that moves focus keeps its effect"
               (lambda () (list *prefix-mode-active* (name (current-output))))
               '(nil :apple))

          (reset)
          (bind-f12 (lambda () (push (name (current-output)) seen)))
          (try "with niri output focus, crossing to an empty desktop mid-sequence keeps the sequence's output"
               (lambda ()
                 (let ((saved (config-getf '(:pointer) :output-focus)))
                   (configure '(:pointer (:output-focus :niri)))
                   (unwind-protect
                        (progn
                          (handle-seat-event seat :pointer-position
                                             (+ (output-x samsung) 100) 100)
                          (enter-prefix-mode)
                          ;; The Apple shows no window: empty desktop
                          (handle-seat-event seat :pointer-position
                                             (+ (output-x apple) 100) 100)
                          (prefix-handle-key +ko-f12+)
                          (list *prefix-mode-active* seen))
                     (configure (list :pointer
                                      (list :output-focus saved))))))
               '(nil (:samsung)))

          ;; --- Ending the sequence leaves no trace on the current output ---

          (reset)
          (pointer-at apple)
          (enter-prefix-mode)
          (prefix-handle-key +ko-escape+)
          (pointer-at samsung)
          (try "after Esc aborts the prefix, the pointer's output is current"
               (lambda () (list *prefix-mode-active* (name (current-output))))
               '(nil :samsung))
          (let ((new (new-window)))
            (ok "after Esc aborts the prefix, a new window opens on the pointer's output"
                (name (window-output new))
                :samsung))

          (reset)
          (pointer-at apple)
          (enter-prefix-mode)
          (setf *prefix-expiry* 1)
          (prefix-drain)
          (pointer-at samsung)
          (try "after the prefix times out, the pointer's output is current"
               (lambda () (list *prefix-mode-active* (name (current-output))))
               '(nil :samsung))

          (reset)
          (pointer-at apple)
          (setf (symbol-function 'open-prefix-capture-surface)
                (lambda () nil))
          (enter-prefix-mode)
          (setf (symbol-function 'open-prefix-capture-surface) open-capture)
          (pointer-at samsung)
          (try "when the capture surface fails to open, the pointer's output is current"
               (lambda () (list *prefix-mode-active* (name (current-output))))
               '(nil :samsung))

          (reset)
          (pointer-at apple)
          (setf (symbol-function 'open-prefix-capture-surface)
                (lambda () (error "no layer shell")))
          (handler-case (enter-prefix-mode)
            (simple-error () nil))
          (setf (symbol-function 'open-prefix-capture-surface) open-capture)
          (pointer-at samsung)
          (try "when opening the capture surface signals, the pointer's output is current"
               (lambda () (list *prefix-mode-active* (name (current-output))))
               '(nil :samsung))

          ;; --- The pointer remains the last resort ---

          (reset)
          (pointer-at apple)
          (try "with nothing ever focused, the pointer's output is current"
               (lambda () (name (current-output)))
               :apple)

          ;; --- Sloppy focus ---

          (scene)
          (let ((browser (gethash :browser *windows*))
                (*config* (merge-plist *config*
                                       '(:pointer (:focus-policy :sloppy)))))
            (setf (gethash seat *pointer-focus-state*) nil)
            (pointer-focus-manage-pass)
            (pointer-focus-put seat :entered browser)
            (pointer-focus-put seat :crossed t)
            (setf (seat-pointer-x seat) 400)
            (pointer-focus-manage-pass)
            (try "sloppy focus on the Samsung makes the Samsung current"
                 (lambda () (list (eq (focused-window) browser)
                                  (name (current-output))))
                 '(t :samsung))
            ;; Keyboard focus moves from the browser into the Apple's
            ;; empty frame; the pointer then moves inside the browser
            ;; and crosses onto the Apple, entering no window
            (focus-empty-frame)
            (pointer-focus-manage-pass)
            (setf (seat-pointer-x seat) 500)
            (pointer-focus-manage-pass)
            (pointer-focus-put seat :entered nil)
            (pointer-focus-put seat :crossed t)
            (setf (seat-pointer-x seat) 2400)
            (pointer-focus-manage-pass)
            (try "with sloppy focus, pointer motion that enters no window leaves an empty focused frame's output current"
                 (lambda () (list (focused-window) (name (current-output))))
                 '(nil :apple))))))

    (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
    (unless (zerop fail) (uiop:quit 1))))

(uiop:quit 0)
