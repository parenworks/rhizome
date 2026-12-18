;;; Tests for the delete command:
;;;
;;; - delete is a registered command;
;;; - with a focused window, delete replies with NIL or a string and
;;;   queues a close request for that window;
;;; - with no focused window, delete replies NIL, queues nothing, and
;;;   shows "no focused window".
;;;
;;; Messages and the manage request are stubbed, so no compositor is
;;; needed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0) (messages '()))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass)
                      (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected)))))

    ;; Record messages and skip the manage request
    (setf (symbol-function 'message)
          (lambda (format-string &rest args)
            (push (apply #'format nil format-string args) messages)
            nil)
          (symbol-function 'request-manage-dirty)
          (lambda (&rest args)
            (declare (ignore args))
            nil))

    (ok "delete is a registered command"
        (functionp (find-command :delete))
        t)

    ;; A focused window gets a close request
    (let ((*windows* (make-hash-table))
          (*pending-close-requests* nil)
          (win (make-instance 'rhizome-window :proxy :delete-test-win)))
      (setf (window-focused-p win) t
            (gethash :delete-test-win *windows*) win
            messages '())
      (let ((reply (execute-command nil :delete '())))
        (ok "delete replies with NIL or a string"
            (or (null reply) (stringp reply))
            t)
        (ok "delete queues a close request for the focused window"
            (and (member win *pending-close-requests* :test #'eq) t)
            t)
        (ok "delete shows no message when a window has focus"
            messages
            nil)))

    ;; No focused window: nothing is closed
    (let ((*windows* (make-hash-table))
          (*pending-close-requests* nil)
          (win (make-instance 'rhizome-window :proxy :delete-test-idle)))
      (setf (gethash :delete-test-idle *windows*) win
            messages '())
      (let ((reply (execute-command nil :delete '())))
        (ok "delete with no focused window replies NIL"
            reply
            nil)
        (ok "delete with no focused window queues nothing"
            *pending-close-requests*
            nil)
        (ok "delete with no focused window says so"
            messages
            '("no focused window"))))

    (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
    (uiop:quit (if (zerop fail) 0 1))))
