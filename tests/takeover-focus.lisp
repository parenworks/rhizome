;;; Tests for keyboard focus across a handover (takeover.lisp): the
;;; window focused before the handover keeps focus after it, even when
;;; another output's windows show later, and a window that maps after
;;; the handover still takes focus. A window still waiting for its
;;; output logs the saved connector name. Windows, outputs, and a seat
;;; are fakes; river requests are stubbed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0))
  (macrolet ((ok (name actual expected)
               ;; An error in ACTUAL is a failure, not a crash
               `(let ((got (handler-case ,actual
                             (error (e) (list :error (princ-to-string e)))))
                      (want ,expected))
                  (if (equal got want)
                      (progn (incf pass)
                             (format t "~&PASS: ~A~%" ,name))
                      (progn (incf fail)
                             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                     ,name got want))))))
    ;; River-touching stubs
    (dolist (fn '(propose-window-dimensions set-window-tiled-state
                  make-window-node set-window-borders show-window
                  hide-window message show-message request-manage-dirty
                  recommend-dimension-bounds set-window-clip-box
                  set-window-position install-keybindings-if-needed
                  enable-pointer-bindings-if-needed sync-window-decorations
                  flush-fullscreen-requests
                  rwm:river-seat-v1.focus-window rwm:river-seat-v1.clear-focus
                  rwm:river-seat-v1.pointer-warp))
      (let ((fn-sym fn))
        (setf (symbol-function fn)
              (lambda (&rest args)
                (when (and args (typep (first args) 'rhizome-window))
                  (when (eq fn-sym 'show-window)
                    (setf (window-hidden-p (first args)) nil))
                  (when (eq fn-sym 'hide-window)
                    (setf (window-hidden-p (first args)) t)))
                nil))))
    (setf *config* (default-config))
    (configure '(:bar (:enabled nil)
                 :animations (:enabled nil)
                 :pointer (:warp-on-switch nil)))
    (setf *windows* (make-hash-table)
          *outputs* (make-hash-table)
          *seats* (make-hash-table)
          *display-heads* (make-hash-table :test 'equal)
          *output-workspace* (make-hash-table)
          *window-workspace* (make-hash-table)
          *minimized-windows* (make-hash-table)
          *window-number-map* (make-hash-table)
          *frame-trees* (make-hash-table :test 'equal)
          *current-frames* (make-hash-table :test 'equal)
          *workspace-last-focus* (make-hash-table :test 'equal)
          *pending-focus-requests* nil
          *pending-pointer-warps* nil
          *pending-autofocus* nil
          *last-registered-window* nil
          *selected-output* nil
          *prefix-mode-active* nil
          *prefix-state* nil)
    (let ((*takeover-state-path*
            (merge-pathnames "rhizome-test-takeover-focus.sexp"
                             (uiop:temporary-directory)))
          (*workspace-count* 4)
          (one (make-instance 'rhizome-output :proxy :tf-one
                              :x 0 :y 0 :width 1920 :height 1080))
          (two (make-instance 'rhizome-output :proxy :tf-two
                              :x 1920 :y 0 :width 1920 :height 1080))
          (seat (make-instance 'rhizome-seat :proxy :tf-seat)))
      ;; A fresh successor: both outputs show workspace 1
      (setf (output-wl-output-name one) "Virtual-1"
            (output-wl-output-name two) "Virtual-2"
            (gethash :tf-one *outputs*) one
            (gethash :tf-two *outputs*) two
            (gethash :tf-seat *seats*) seat
            (gethash one *output-workspace*) 1
            (gethash two *output-workspace*) 1)
      (labels ((pass ()
                 ;; One manage sequence, then one render sequence
                 (with-output-to-string (*standard-output*)
                   (on-manage-sequence)
                   (setf *pending-focus-requests* nil)
                   (maphash (lambda (proxy out)
                              (declare (ignore proxy))
                              (render-layout-for-output out))
                            *outputs*)))
               (arrive (proxy id)
                 ;; A window as river registers it: awaiting
                 ;; autofocus, then its identifier
                 (let ((win (make-instance 'rhizome-window :proxy proxy)))
                   (setf (gethash proxy *windows*) win
                         *last-registered-window* win
                         *pending-autofocus* win)
                   (assign-window-number win)
                   (with-output-to-string (*standard-output*)
                     (handle-window-event win :identifier id))
                   win))
               (focused ()
                 (seat-focused-window seat)))
        ;; The saved session: focus on output 1's second window,
        ;; output 2 showing workspace 2
        (setf *takeover-state*
              (list :outputs '(("Virtual-1" . 1) ("Virtual-2" . 2))
                    :windows '(("k1" :workspace 1 :output "Virtual-1" :number 1)
                               ("k3" :workspace 1 :output "Virtual-1" :number 2)
                               ("k2" :workspace 2 :output "Virtual-2" :number 3)
                               ("k5" :workspace 2 :output "Virtual-2" :number 4))
                    :focused "k3"
                    :trees '((("Virtual-1" . 1)
                              . (:split :horizontal (:rect 0 0 1920 1080)
                                 (:frame (:rect 0 0 960 1080) 1)
                                 (:frame (:rect 960 0 960 1080) 2)))
                             (("Virtual-2" . 2)
                              . (:split :horizontal (:rect 0 0 1920 1080)
                                 (:frame (:rect 0 0 960 1080) 3)
                                 (:frame (:rect 960 0 960 1080) 4))))))
        (let* ((k1 (arrive :tf-k1 "k1"))
               (k3 (arrive :tf-k3 "k3"))
               (k2 (arrive :tf-k2 "k2"))
               (k5 (arrive :tf-k5 "k5")))
          (ok "every restored window returns to its own output"
              (mapcar (lambda (win) (eq (window-output win)
                                        (if (member win (list k1 k3)) one two)))
                      (list k1 k3 k2 k5))
              '(t t t t))
          (ok "a window restored from a takeover awaits no autofocus"
              *pending-autofocus* nil)
          (pass)
          (ok "the takeover settles and is consumed"
              *takeover-state* nil)
          (ok "the saved focus is restored"
              (focused) k3)
          ;; Output 2's workspace now shows; its windows map
          (pass)
          (pass)
          (ok "output 2 shows its saved workspace"
              (current-workspace two) 2)
          (ok "output 2's windows show"
              (list (window-hidden-p k2) (window-hidden-p k5))
              '(nil nil))
          (ok "focus saved on output 1 survives output 2's windows showing"
              (list (eq (focused) k3) (window-focused-p k3)
                    (window-focused-p k5))
              '(t t nil))

          ;; --- A window that maps after the takeover takes focus ---
          (let ((fresh (arrive :tf-fresh "fresh-id")))
            (pass)
            (ok "a new window after a takeover takes focus"
                (list (eq (focused) fresh) (window-focused-p fresh))
                '(t t)))

          ;; --- The pending log line names the saved connector ---
          (let ((late (make-instance 'rhizome-window :proxy :tf-late)))
            (setf (gethash :tf-late *windows*) late
                  (window-identifier late) "late-id"
                  *takeover-state*
                  (list :windows '(("late-id" :workspace 1
                                    :output "HDMI-A-9" :number 9))))
            (let ((text (with-output-to-string (*standard-output*)
                          (restore-takeover-placement late))))
              (ok "a pending takeover line names the saved connector"
                  (and (search "output HDMI-A-9 (pending) workspace 1" text)
                       t)
                  t))
            (setf *takeover-state* nil)
            (remhash :tf-late *windows*))

          ;; --- Saved focus gone, or none saved: a restored window
          ;; still takes focus ---
          (dolist (saved '("closed-id" nil))
            (clrhash *windows*)
            (clrhash *window-number-map*)
            (clrhash *window-workspace*)
            (clrhash *frame-trees*)
            (clrhash *current-frames*)
            (clrhash *workspace-last-focus*)
            (setf (seat-focused-window seat) nil
                  *pending-autofocus* nil
                  *last-registered-window* nil
                  *selected-output* one
                  (gethash one *output-workspace*) 1
                  (gethash two *output-workspace*) 1
                  *takeover-state*
                  (list :outputs '(("Virtual-1" . 1) ("Virtual-2" . 1))
                        :windows '(("m1" :workspace 1 :output "Virtual-1" :number 1)
                                   ("m2" :workspace 1 :output "Virtual-1" :number 2))
                        :focused saved
                        :trees '((("Virtual-1" . 1)
                                  . (:split :horizontal (:rect 0 0 1920 1080)
                                     (:frame (:rect 0 0 960 1080) 1)
                                     (:frame (:rect 960 0 960 1080) 2))))))
            (let* ((m1 (arrive :tf-m1 "m1"))
                   (m2 (arrive :tf-m2 "m2")))
              (pass)
              (ok (if saved
                      "a takeover whose saved focus window closed focuses a restored window"
                      "a takeover with no saved focus focuses a restored window")
                  (list *takeover-state*
                        (and (member (focused) (list m1 m2)) t))
                  '(nil t))))

          ;; --- Saved focus gone, and a window focused before the
          ;; takeover settles: that window keeps focus ---
          (clrhash *windows*)
          (clrhash *window-number-map*)
          (clrhash *window-workspace*)
          (clrhash *frame-trees*)
          (clrhash *current-frames*)
          (clrhash *workspace-last-focus*)
          (setf (seat-focused-window seat) nil
                *pending-autofocus* nil
                *last-registered-window* nil
                *selected-output* one
                (gethash one *output-workspace*) 1
                (gethash two *output-workspace*) 1
                *takeover-state*
                (list :outputs '(("Virtual-1" . 1) ("Virtual-2" . 1))
                      :windows '(("m1" :workspace 1 :output "Virtual-1" :number 1)
                                 ("m2" :workspace 1 :output "Virtual-1" :number 2))
                      :focused "closed-id"
                      :trees '((("Virtual-1" . 1)
                                . (:split :horizontal (:rect 0 0 1920 1080)
                                   (:frame (:rect 0 0 960 1080) 1)
                                   (:frame (:rect 960 0 960 1080) 2))))))
          (let* ((m1 (arrive :tf-o1 "m1"))
                 (m2 (arrive :tf-o2 "m2")))
            (declare (ignore m2))
            ;; The operator clicks m1 before the first manage pass
            (setf (seat-focused-window seat) m1)
            (pass)
            (ok "a window focused before the takeover settles keeps focus"
                (list *takeover-state* (eq (focused) m1))
                '(nil t))))))

    (ignore-errors
     (delete-file (merge-pathnames "rhizome-test-takeover-focus.sexp"
                                   (uiop:temporary-directory)))))

  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (unless (zerop fail) (uiop:quit 1)))

(uiop:quit 0)
