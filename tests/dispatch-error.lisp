;;; Tests for the event dispatch error report: the step (read or
;;; dispatch), the object class and id, the opcode, and the event once
;;; read. Also tests that DISPATCH-EVENTS drops an event sent to a
;;; destroyed proxy and clears the context between messages. Messages
;;; are fed to DISPATCH-MESSAGE directly, or to DISPATCH-EVENTS through
;;; a socket stub; no compositor connection is made.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(defclass scripted-socket ()
  ((messages :initarg :messages :accessor scripted-messages)
   (gone :initarg :gone :initform nil :reader scripted-gone))
  (:documentation "Socket stub for dispatch-events. MESSAGES lists
(sender-id opcode) pairs, each read with an empty body. Once they are
read, listening signals when GONE is true, as on a socket read error,
and returns NIL otherwise."))

(defmethod xyz.shunter.wayflan.wire::%call-with-message
    ((socket scripted-socket) function)
  (destructuring-bind (id opcode) (pop (scripted-messages socket))
    (funcall function id opcode (cffi:null-pointer) 0)))

(defmethod xyz.shunter.wayflan.wire::listen-socket ((socket scripted-socket))
  (cond ((scripted-messages socket) t)
        ((scripted-gone socket) (error "compositor socket read error"))
        (t nil)))

(let ((pass 0) (fail 0))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass)
                      (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected))))
         (has (text part)
           (and text (search part text) t))
         (report-of (proxy opcode)
           ;; Everything REPORT-DISPATCH-ERROR prints for the error
           ;; DISPATCH-MESSAGE signals on PROXY and OPCODE
           (with-output-to-string (*standard-output*)
             (handler-case (dispatch-message proxy opcode nil)
               (error (e)
                 (report-dispatch-error e))))))

    ;; A read on a destroyed proxy fails before the event is known
    (let ((proxy (make-instance 'rwm:river-window-v1)))
      (setf (wl::%wl-proxy-id proxy) 21)
      (change-class proxy (find-symbol "WL-DESTROYED-PROXY"
                                       '#:xyz.shunter.wayflan.client))
      (let ((text (report-of proxy 0)))
        (ok "a read error on a destroyed proxy is reported"
            (has text "error in event dispatch")
            t)
        (ok "the report names the step, class, id, and opcode"
            (list (has text "step=read")
                  (has text "object=wl-destroyed-proxy")
                  (has text "id=21")
                  (has text "opcode=0"))
            '(t t t t))))

    ;; A handler error names the event read: opcode 2 of
    ;; river_layer_shell_seat_v1 is focus_none
    (let ((proxy (make-instance 'rwm:river-layer-shell-seat-v1)))
      (setf (wl::%wl-proxy-id proxy) 40)
      (push (lambda (&rest args)
              (declare (ignore args))
              (error "handler failed"))
            (wl:wl-proxy-hooks proxy))
      (let ((text (report-of proxy 2)))
        (ok "a handler error names the dispatch step and the event"
            (list (has text "step=dispatch")
                  (has text "event=focus-none")
                  (has text "id=40")
                  (has text "handler failed"))
            '(t t t t))))

    ;; An event sent to a destroyed proxy takes wayflan's drop path,
    ;; never dispatch-message, and is counted. A wayflan without the
    ;; drop path passes it to dispatch-message.
    (let* ((socket (make-instance 'scripted-socket
                                  :messages (list (list 21 0))))
           (display (make-instance 'wl:wl-display :socket socket :version 1))
           (proxy (make-instance 'rwm:river-window-v1 :version 1))
           (drop (let ((symbol (find-symbol "%DROP-EVENT"
                                            '#:xyz.shunter.wayflan.client)))
                   (and symbol (fboundp symbol) symbol)))
           (real-drop (and drop (fdefinition drop)))
           (real-dispatch (fdefinition 'dispatch-message))
           (drops '())
           (dispatched 0)
           (result nil))
      (setf (wl::%wl-proxy-display proxy) display)
      (wl::%set-proxy display 21 proxy)
      (wl::%destroy-proxy proxy)
      (unwind-protect
           (progn
             (when drop
               (setf (fdefinition drop)
                     (lambda (sender opcode buffer)
                       (push (list (wl::%wl-proxy-id sender) opcode) drops)
                       (funcall real-drop sender opcode buffer))))
             (setf (fdefinition 'dispatch-message)
                   (lambda (&rest args)
                     (incf dispatched)
                     (apply real-dispatch args)))
             (setf result
                   (handler-case (dispatch-events display)
                     (error (e) (princ-to-string e)))))
        (when drop
          (setf (fdefinition drop) real-drop))
        (setf (fdefinition 'dispatch-message) real-dispatch))
      (if drop
          (ok "an event to a destroyed proxy is dropped and counted"
              (list result drops dispatched)
              '(1 ((21 0)) 0))
          (ok "with no drop path, a destroyed proxy's event goes to dispatch-message"
              (list drops dispatched)
              '(nil 1))))

    ;; An error between messages, after one is handled, names no
    ;; event: the handled message's context is cleared
    (let ((socket (make-instance 'scripted-socket
                                 :messages (list (list 40 2))
                                 :gone t))
          (proxy (make-instance 'rwm:river-layer-shell-seat-v1 :version 1)))
      (let ((display (make-instance 'wl:wl-display :socket socket :version 1)))
        (wl::%set-proxy display 40 proxy)
        (push (lambda (&rest args)
                (declare (ignore args))
                nil)
              (wl:wl-proxy-hooks proxy))
        (let ((text (with-output-to-string (*standard-output*)
                      (handler-case (dispatch-events display)
                        (error (e)
                          (report-dispatch-error e))))))
          (ok "an error between messages reports no stale context"
              (list (has text "compositor socket read error")
                    (has text "step=")
                    (has text "event=focus-none"))
              '(t nil nil)))))

    (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
    (unless (zerop fail) (uiop:quit 1))))

(uiop:quit 0)
