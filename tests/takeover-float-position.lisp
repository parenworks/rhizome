;;; Tests for floating windows across a handover (takeover.lisp,
;;; floating.lisp): a float restored with a saved position keeps it
;;; once its size arrives; a new float, and a restored float with no
;;; saved position, still get their first placement. River requests
;;; are stubbed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Floats go to the top of river's render list: a no-op here
(setf (symbol-function 'place-node-top)
      (lambda (node) (declare (ignore node)) nil))

;; Never start the bar from a test run; titlebars off isolates
;; placement from the strip clamp
(configure '(:bar (:enabled nil) :theme (:titlebar nil)
             :animations (:enabled nil)))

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
    (dolist (fn '(propose-window-dimensions set-window-tiled-state
                  make-window-node set-window-position set-window-borders
                  place-node-above message request-manage-dirty
                  recommend-dimension-bounds show-window hide-window))
      (setf (symbol-function fn) (lambda (&rest args)
                                   (declare (ignore args))
                                   nil)))
    ;; A 36 px bar
    (setf (symbol-function 'bar-reserved-height)
          (lambda (&optional output) (declare (ignore output)) 36))

    (let ((*takeover-state-path*
            (merge-pathnames "rhizome-test-takeover-float.sexp"
                             (uiop:temporary-directory)))
          (*workspace-count* 4))
      (labels ((fresh-wm ()
                 (setf *windows* (make-hash-table)
                       *outputs* (make-hash-table)
                       *display-heads* (make-hash-table :test 'equal)
                       *output-workspace* (make-hash-table)
                       *window-workspace* (make-hash-table)
                       *minimized-windows* (make-hash-table)
                       *window-number-map* (make-hash-table)
                       *frame-trees* (make-hash-table :test 'equal)
                       *current-frames* (make-hash-table :test 'equal)
                       *takeover-state* nil
                       *takeover-manage-passes* 0)
                 (clrhash *float-centre-pending*)
                 (clrhash *window-parents*))
               (head (proxy)
                 ;; A 1280x800 output named DP-1 showing workspace 1
                 (let ((out (make-instance 'rhizome-output :proxy proxy
                                           :width 1280 :height 800)))
                   (setf (output-wl-output-name out) "DP-1"
                         (gethash proxy *outputs*) out
                         (gethash out *output-workspace*) 1)
                   out))
               (arrive (proxy out id)
                 ;; A window as river re-registers it: never shown,
                 ;; on OUT, carrying its identifier
                 (let ((win (make-instance 'rhizome-window :proxy proxy)))
                   (setf (gethash proxy *windows*) win
                         (window-output win) out
                         (window-identifier win) id)
                   (assign-window-number win)
                   win))
               (commit-size (win w h)
                 (setf (window-width win) w
                       (window-height win) h))
               (render (out)
                 (float-render-decisions out nil))
               (pos (win)
                 (list (window-float-x win) (window-float-y win))))

        ;; --- The outgoing WM: a 400x300 float at 300,250 ---
        (fresh-wm)
        (let* ((out (head :tf-old-out))
               (float (arrive :tf-old-float out "float-id")))
          (assign-window-workspace float 1)
          (setf (window-node float) :tf-old-node)
          (commit-size float 400 300)
          (float-window float :x 300 :y 250 :width 400 :height 300
                              :animate nil)
          (ok "the outgoing float sits at its own position"
              (pos float) '(300 250))
          (ignore-errors (delete-file *takeover-state-path*))
          (let ((*standard-output* (make-broadcast-stream)))
            (write-takeover-state)))

        ;; --- The successor: the float keeps its position ---
        (fresh-wm)
        (let* ((out (head :tf-new-out))
               (float (arrive :tf-new-float out "float-id")))
          (let ((*standard-output* (make-broadcast-stream)))
            (load-takeover-state)
            (restore-takeover-placement float))
          (ok "the restored window floats"
              (window-floating-p float) t)
          (ok "a restored float with a saved position awaits no placement"
              (window-placement-pending-p float) nil)
          (render out)
          (commit-size float 400 300)
          (render out)
          (ok "a float keeps its position across a handover"
              (pos float) '(300 250))
          (ok "a float keeps its size across a handover"
              (list (window-float-width float) (window-float-height float))
              '(400 300))
          (consume-takeover-state))

        ;; --- A new float still gets its first placement ---
        (fresh-wm)
        (let* ((out (head :tf-fresh-out))
               (float (arrive :tf-fresh-float out "fresh-id")))
          (assign-window-workspace float 1)
          (float-window float :animate nil)
          (ok "a new float awaits its first placement"
              (window-placement-pending-p float) t)
          (commit-size float 400 300)
          (render out)
          (ok "a new float is centred on its output"
              (pos float) (list 440 (+ 36 232))))

        ;; --- A restored float with no saved position is centred ---
        (fresh-wm)
        (let* ((out (head :tf-bare-out))
               (float (arrive :tf-bare-float out "bare-id")))
          (setf *takeover-state*
                (list :windows '(("bare-id" :workspace 1 :output "DP-1"
                                  :float t :number 1))))
          (let ((*standard-output* (make-broadcast-stream)))
            (restore-takeover-placement float))
          (ok "a restored float with no saved position awaits placement"
              (window-placement-pending-p float) t)
          (commit-size float 400 300)
          (render out)
          (ok "a restored float with no saved position is centred"
              (pos float) (list 440 (+ 36 232)))
          (setf *takeover-state* nil))

        ;; --- The saved output is gone: the float is centred on the
        ;; output it lands on ---
        (fresh-wm)
        (let* ((out (head :tf-gone-out))
               (float (arrive :tf-gone-float out "gone-id")))
          (setf *takeover-state*
                (list :windows '(("gone-id" :workspace 1 :output "DP-2"
                                  :float t :float-x 1500 :float-y 250
                                  :float-width 400 :float-height 300
                                  :number 1))))
          (let ((*standard-output* (make-broadcast-stream)))
            (restore-takeover-placement float))
          (ok "a float whose saved output is gone awaits placement"
              (window-placement-pending-p float) t)
          (render out)
          (commit-size float 400 300)
          (render out)
          (ok "a float whose saved output is gone is centred on its output"
              (list (eq (window-output float) out) (pos float))
              (list t (list 440 (+ 36 232))))
          (setf *takeover-state* nil))

        ;; --- The saved output is not named yet: the float stays on
        ;; the output it lands on until the takeover settles, then
        ;; returns to its saved position ---
        (fresh-wm)
        (let* ((out (head :tf-early-out))
               (saved (make-instance 'rhizome-output :proxy :tf-early-saved
                                     :x 1280 :y 0 :width 1280 :height 800))
               (float (arrive :tf-early-float out "early-id")))
          ;; River's numeric global name: no connector name yet
          (setf (output-wl-output-name saved) 60
                (gethash :tf-early-saved *outputs*) saved
                (gethash saved *output-workspace*) 1
                *takeover-state*
                (list :windows '(("early-id" :workspace 1 :output "DP-2"
                                  :float t :float-x 1500 :float-y 250
                                  :float-width 400 :float-height 300
                                  :number 1))))
          (let ((*standard-output* (make-broadcast-stream)))
            (restore-takeover-placement float))
          (render out)
          (commit-size float 400 300)
          (render out)
          (ok "a float whose saved output is not named yet stays on the output it lands on"
              (eq (window-output float) out) t)
          (setf (output-wl-output-name saved) "DP-2")
          (let ((*standard-output* (make-broadcast-stream)))
            (apply-takeover-trees))
          (ok "once its saved output is named the float returns to its saved position"
              (list (eq (window-output float) saved) (pos float)
                    (window-workspace float))
              '(t (1500 250) 1)))

        (ignore-errors (delete-file *takeover-state-path*)))))

  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (unless (zerop fail) (uiop:quit 1)))

(uiop:quit 0)
