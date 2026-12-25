;;; Standalone layer-shell client. Only its main loop touches Wayland.
(in-package #:rhizome)

(defparameter *notice-interface* "org.freedesktop.Notifications")
(defparameter *notice-path* "/org/freedesktop/Notifications")

(defun notify-desktop (summary &key (body "") (timeout -1) (replace 0))
  "Send through the session's notification daemon and return its ID.
TIMEOUT is milliseconds, 0 for persistent or -1 for server policy."
  (check-type replace (unsigned-byte 32))
  (check-type timeout (integer -1 2147483647))
  (parse-integer
   (uiop:run-program (list "notify-send" "-p" "-r" (write-to-string replace)
                           "-t" (write-to-string timeout) "--" summary body)
                     :output :string)))

(defparameter *notice-xml*
  "<node>
  <interface name='org.freedesktop.Notifications'>
    <method name='GetCapabilities'><arg type='as' direction='out'/></method>
    <method name='GetServerInformation'>
      <arg type='s' direction='out'/><arg type='s' direction='out'/>
      <arg type='s' direction='out'/><arg type='s' direction='out'/>
    </method>
    <method name='Notify'>
      <arg type='s'/><arg type='u'/><arg type='s'/><arg type='s'/>
      <arg type='s'/><arg type='as'/><arg type='a{sv}'/><arg type='i'/>
      <arg type='u' direction='out'/>
    </method>
    <method name='CloseNotification'><arg type='u'/></method>
    <signal name='NotificationClosed'><arg type='u'/><arg type='u'/></signal>
  </interface>
  <interface name='org.parenworks.Rhizome.Notifications'>
    <method name='Dismiss'/>
    <method name='Quiet'><arg type='b'/></method>
    <method name='Recall'/>
  </interface>
</node>")

(defstruct notice id title body duration until critical transient)
(defstruct inbox (serial 0) active history quiet dirty)

(defun notice-text (text limit)
  (let ((s (subseq text 0 (min limit (length text)))))
    (substitute-if #\Space (lambda (c) (and (not (graphic-char-p c))
                                             (char/= c #\Newline))) s)))

(defun notice-hint (hints name type)
  (let ((pair (second (assoc name hints :test #'equal))))
    (when (equal type (car pair)) (cdr pair))))

(defun close-notice (box conn notice reason)
  (setf (inbox-active box) (remove notice (inbox-active box))
        (inbox-dirty box) t)
  (when conn
    (dbus-emit-signal conn *notice-path* *notice-interface* "NotificationClosed"
                      :signature "uu" :values (list (notice-id notice) reason))))

(defun next-notice-id (box)
  (loop for id = (setf (inbox-serial box) (1+ (mod (inbox-serial box) #xffffffff)))
        unless (find id (inbox-active box) :key #'notice-id) return id))

(defun receive-notice (box conn app replaces icon summary body actions hints timeout)
  (declare (ignore icon actions))
  ;; The wire reader returns the unsigned bits of an INT32. Negative
  ;; values request server policy, zero explicitly requests no expiry.
  (let* ((critical (eql 2 (notice-hint hints "urgency" "y")))
         (duration (cond ((zerop timeout) nil)
                         ((or (minusp timeout) (logbitp 31 timeout))
                          (unless critical 7000))
                         (t timeout)))
         (old (find replaces (inbox-active box) :key #'notice-id))
         (id (if old replaces (next-notice-id box)))
         (notice (make-notice :id id :duration duration :critical critical
                              :transient (notice-hint hints "transient" "b")
                              :title (notice-text (if (plusp (length summary)) summary app) 160)
                              :body (notice-text body 1024))))
    (when old
      (setf (inbox-active box) (remove old (inbox-active box))
            (inbox-history box) (remove old (inbox-history box))))
    (unless (notice-transient notice)
      (push notice (inbox-history box))
      (when (nthcdr 20 (inbox-history box))
        (setf (cdr (nthcdr 19 (inbox-history box))) nil)))
    (push notice (inbox-active box))
    (setf (inbox-dirty box) t)
    (when (> (length (inbox-active box)) 32)
      (close-notice box conn (car (last (inbox-active box))) 4))
    id))

(defun visible-notices (box)
  (let ((active (if (inbox-quiet box)
                    (remove-if-not #'notice-critical (inbox-active box))
                    (inbox-active box))))
    (subseq active 0 (min 3 (length active)))))

(defun expire-notices (box conn now)
  (dolist (item (inbox-active box))
    (when (and (notice-until item) (>= now (notice-until item)))
      (close-notice box conn item 1))))

(defun notice-methods (box)
  (flet ((register (interface method signature fn)
           (setf (dbus-handler interface method)
                 (lambda (msg conn)
                   (if (and (equal (message-field msg 1) *notice-path*)
                            (equal signature (or (message-field msg 8) "")))
                       (funcall fn conn (dbus-message-body msg))
                       (values :error '("org.freedesktop.DBus.Error.InvalidArgs"
                                        "Invalid path or arguments")))))))
    (register "org.freedesktop.DBus.Introspectable" "Introspect" ""
              (lambda (c args) (declare (ignore c args)) (values "s" (list *notice-xml*))))
    (register *notice-interface* "GetCapabilities" ""
              (lambda (c args) (declare (ignore c args)) (values "as" '(("body")))))
    (register *notice-interface* "GetServerInformation" ""
              (lambda (c args) (declare (ignore c args))
                (values "ssss" (list "Rhizome" "Parenworks" (rhizome-version) "1.2"))))
    (register *notice-interface* "Notify" "susssasa{sv}i"
              (lambda (conn args) (values "u" (list (apply #'receive-notice box conn args)))))
    (register *notice-interface* "CloseNotification" "u"
              (lambda (conn args)
                (let ((item (find (first args) (inbox-active box) :key #'notice-id)))
                  (if item (progn (close-notice box conn item 3) (values "" nil))
                      (values :error '("org.freedesktop.DBus.Error.InvalidArgs"
                                       "Unknown notification"))))))
    (let ((control "org.parenworks.Rhizome.Notifications"))
      (register control "Dismiss" ""
                (lambda (conn args)
                  (declare (ignore args))
                  (let ((item (first (visible-notices box))))
                    (when item (close-notice box conn item 2)))
                  (values "" nil)))
      (register control "Quiet" "b"
                (lambda (conn args)
                  (declare (ignore conn))
                  (setf (inbox-quiet box) (first args) (inbox-dirty box) t)
                  (values "" nil)))
      (register control "Recall" ""
                (lambda (conn args)
                  (declare (ignore args))
                  (let ((item (pop (inbox-history box))))
                    (when item
                      (if (member item (inbox-active box))
                          (setf (inbox-active box) (cons item (remove item (inbox-active box)))
                                (inbox-dirty box) t)
                          (receive-notice box conn "" 0 "" (notice-title item) (notice-body item)
                                          nil '(("transient" ("b" . t))) 7000))))
                  (values "" nil))))))

(defun notice-layout (items)
  (loop for item in items
        for title = (message-display-lines (notice-title item) 408 2)
        for body = (message-display-lines (notice-body item) 408 4)
        collect (list item title body (+ 24 (* (message-line-height)
                                               (+ (length title) (length body)))))))

(defun paint-notices (state layout)
  (let ((ptr (gethash :shm-ptr state)) (w (gethash :width state))
        (h (gethash :height state)) (y 0))
    (flet ((draw (text role top)
             (multiple-value-bind (r g b) (theme-rgb role)
               (bar-draw-text ptr w h text 14 top r g b))))
      (multiple-value-bind (r g b) (theme-rgb :message-background)
        (rhizome-rounded-clear ptr w h r g b :border :message-border))
      (loop for (item title body height) in layout do
        (let ((top (+ y 12)))
          (dolist (line title)
            (draw (if (notice-critical item) (concatenate 'string "! " line) line)
                  :message-text top)
            (incf top (message-line-height)))
          (dolist (line body)
            (draw line :bar-foreground top)
            (incf top (message-line-height))))
        (incf y height)))
    (let ((surface (gethash :surface state)))
      (wl:wl-surface.attach surface (gethash :wl-buffer state) 0 0)
      (wl:wl-surface.damage surface 0 0 w h)
      (wl:wl-surface.commit surface))))

(defun notice-surface (state box items)
  (let* ((surface (wl:wl-compositor.create-surface (gethash :compositor state)))
         (layer (rwm:zwlr-layer-shell-v1.get-layer-surface
                 (gethash :layer-shell state) surface nil :overlay "rhizome-notifications"))
         (layout (notice-layout items))
         (height (reduce #'+ layout :key #'fourth)))
    (setf (gethash :surface state) surface (gethash :layer-surface state) layer
          (gethash :width state) 420 (gethash :height state) height
          (gethash :layout state) layout)
    (push (lambda (event &rest args)
            (when (eq surface (gethash :surface state))
              (case event
                (:closed (setf (inbox-dirty box) t))
                (:configure
                 (rwm:zwlr-layer-surface-v1.ack-configure layer (first args))
                 (unless (bar-ensure-shm state) (error "No notification buffer"))
                 (paint-notices state layout)
                 (dolist (item items)
                   (when (and (notice-duration item) (not (notice-until item)))
                     (setf (notice-until item)
                           (+ (get-internal-real-time)
                              (ceiling (* (notice-duration item) internal-time-units-per-second)
                                       1000)))))))))
          (wl:wl-proxy-hooks layer))
    (rwm:zwlr-layer-surface-v1.set-anchor layer '(:top :right))
    (rwm:zwlr-layer-surface-v1.set-margin layer 16 16 0 0)
    (rwm:zwlr-layer-surface-v1.set-keyboard-interactivity layer :none)
    (rwm:zwlr-layer-surface-v1.set-size layer 420 height)
    (wl:wl-surface.commit surface)))

(defun notice-pointer (state box conn)
  (let ((pointer (wl:wl-seat.get-pointer (gethash :seat state))) (y nil))
    (push (lambda (event &rest args)
            (case event
              (:enter (setf y (car (last args))))
              (:leave (setf y nil))
              (:motion (setf y (third args)))
              (:button
               (when (and y (eq (fourth args) :pressed) (= (third args) 272))
                 (loop for (item nil nil height) in (gethash :layout state)
                       sum height into bottom
                       when (< y bottom) do
                         (when (member item (inbox-active box))
                           (close-notice box conn item 2))
                         (return))))))
          (wl:wl-proxy-hooks pointer))))

(defun run-notifications ()
  "Run the optional notification service as its own session process."
  (let ((*bar-process-mode* t) (*dbus-handlers* (make-hash-table :test #'equal))
        (state (make-hash-table)) (box (make-inbox)))
    (resolve-base-directories)
    (load-user-config)
    (font-ensure-initialized)
    (wl:with-open-display (display)
      (let ((registry (wl:wl-display.get-registry display)))
        (push (lambda (event &rest args)
                (when (and (eq event :global) (not (equal (second args) "wl_output")))
                  (apply #'bar-bind-global state registry args)))
              (wl:wl-proxy-hooks registry))
        (wl:wl-display-roundtrip display))
      (unless (every (lambda (key) (gethash key state)) '(:compositor :shm :layer-shell))
        (error "Notification receiver needs layer-shell, compositor and shm"))
      (let ((conn (or (dbus-connect) (error "No session bus"))))
        (notice-methods box)
        (unless (eql 1 (dbus-request-name conn *notice-interface* 4))
          (format t "~&; Notifications already served or unavailable.~%")
          (return-from run-notifications))
        (when (gethash :seat state)
          (push (lambda (event &rest args)
                  (when (and (eq event :capabilities) (member :pointer (first args))
                             (not (gethash :pointer state)))
                    (setf (gethash :pointer state) (notice-pointer state box conn))))
                (wl:wl-proxy-hooks (gethash :seat state))))
        (loop while (dbus-connection-running conn) do
          (dbus-pump conn)
          (expire-notices box conn (get-internal-real-time))
          (when (inbox-dirty box)
            (setf (inbox-dirty box) nil)
            (when (gethash :surface state)
              (bar-close-surface state)
              (setf (gethash :surface state) nil (gethash :layout state) nil))
            (let ((items (visible-notices box)))
              (when items (notice-surface state box items))))
          (when (wl:wl-display-listen display)
            (handler-case (dispatch-events display)
              (error (e) (format t "~&; Notification display event: ~A~%" e))))
          (when (display-connection-lost-p display) (return))
          (wait-for-display-input display 0.05))))))
