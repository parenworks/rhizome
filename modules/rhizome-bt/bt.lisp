;;; rhizome-bt — the bluetooth module.
;;;
;;; The bluetooth configurator: scan (bluetoothctl), pick
;;; (select-from-menu), connect/disconnect, pair new devices,
;;; adapter power toggle. Loaded with (rhizome:load-module
;;; "rhizome-bt") from config.lisp or the REPL; the bar's
;;; :bluetooth module's :on-click "rhizome-cmd bluetooth-menu"
;;; drives it.
;;;
;;; Follows rhizome-net's shape: blocking bluetoothctl calls run
;;; off the main thread (the nmcli lesson — a scan blocks the
;;; radio for seconds); the menu opens via ipc-enqueue.

(in-package #:rhizome)

;;; --- Device discovery ---

(defun bt-parse-devices (out)
  "Parse bluetoothctl's device lines: \"Device MAC Name\" →
((:mac \"XX:...\" :name \"Name\") ...)."
  (loop for line in (uiop:split-string out :separator '(#\newline))
        for words = (uiop:split-string (string-trim " " line)
                                       :separator " ")
        when (and (>= (length words) 3)
                  (string= "Device" (first words)))
          collect (list :mac (second words)
                        :name (format nil "~{~A~^ ~}" (cddr words)))))

(defun bt-devices ()
  "All devices bluetoothctl knows (paired or previously seen)."
  (handler-case
      (bt-parse-devices
        (uiop:run-program '("bluetoothctl" "devices")
                          :output :string :ignore-error-status t))
    (error () nil)))

(defun bt-connected ()
  "Currently connected devices."
  (handler-case
      (bt-parse-devices
        (uiop:run-program '("bluetoothctl" "devices" "Connected")
                          :output :string :ignore-error-status t))
    (error () nil)))

(defun bt-powered-p ()
  "Whether the adapter is powered on."
  (let ((out (handler-case
                 (uiop:run-program '("bluetoothctl" "show")
                                   :output :string :ignore-error-status t)
               (error () ""))))
    (and (search "Powered: yes" out) t)))

(defun bt-toggle-power ()
  "Toggle the adapter power."
  (let ((on (bt-powered-p)))
    (uiop:run-program `("bluetoothctl" "power" ,(if on "off" "on"))
                      :ignore-error-status t)
    (message "bluetooth ~A" (if on "off" "on"))))

(defun bt-scan ()
  "Scan for ~10s, then answer every device seen (superset of
bt-devices: scan discoveries included)."
  (handler-case
      (progn
        (uiop:run-program '("bluetoothctl" "--timeout" "10" "scan" "on")
                          :output :string :ignore-error-status t)
        (bt-devices))
    (error () nil)))

;;; --- Actions ---

(defun bt-connected-mac-p (mac)
  "Whether MAC is connected right now."
  (member mac (bt-connected) :key (lambda (d) (getf d :mac)) :test #'string=))

(defun bt-connect (mac)
  "Connect MAC (pairing and trusting first when unknown — a
paired device skips straight to connect)."
  (bt:make-thread
    (lambda ()
      (uiop:run-program `("bluetoothctl" "pair" ,mac)
                        :output :string :ignore-error-status t)
      (uiop:run-program `("bluetoothctl" "trust" ,mac)
                        :output :string :ignore-error-status t)
      (let ((ok (zerop (nth-value 1
                       (uiop:run-program `("bluetoothctl" "connect" ,mac)
                                         :output :string
                                         :ignore-error-status t)))))
        (ipc-enqueue
          (lambda ()
            (message "bluetooth: ~:[connection failed~;connected~]" ok))))))
  (message "connecting…"))

(defun bt-disconnect (mac)
  "Disconnect MAC."
  (bt:make-thread
    (lambda ()
      (uiop:run-program `("bluetoothctl" "disconnect" ,mac)
                        :output :string :ignore-error-status t)))
  (message "disconnecting…"))

(defun bt-remove (mac)
  "Forget MAC (unpair and drop from the known set)."
  (bt:make-thread
    (lambda ()
      (uiop:run-program `("bluetoothctl" "remove" ,mac)
                        :output :string :ignore-error-status t)))
  (message "forgetting device…"))

;;; --- The menu ---

(defun bt-placeholder-name-p (name mac)
  "Whether NAME is bluetoothctl's auto-generated placeholder for an
unnamed device (the MAC with colons swapped for dashes) — random
neighbours discovered by a scan, never something to pair."
  (string= name (substitute #\- #\: mac)))

(defun bt-named-device-p (d)
  "Whether D carries a real (advertised or user-given) name."
  (and (getf d :name)
       (plusp (length (getf d :name)))
       (not (bt-placeholder-name-p (getf d :name) (getf d :mac)))))

(defun bt-show-menu (devices powered)
  "Show the bluetooth menu from pre-scanned data (main thread
only: the menu machinery talks Wayland)."
  (let* ((connected (bt-connected))
         (connected-macs (mapcar (lambda (d) (getf d :mac)) connected))
         ;; only devices with real names: placeholder-named scan
         ;; discoveries (the MAC dashed out) are pairing noise
         (paired (remove-if (lambda (d)
                              (or (member (getf d :mac) connected-macs
                                          :test #'string=)
                                  (not (bt-named-device-p d))))
                            devices)))
    (select-from-menu
      (format nil "Bluetooth — ~:[off~;on~], ~D connected"
              powered (length connected))
      (append
        (list (cons "Rescan" (lambda () (bluetooth-rescan)))
              (cons (if powered "Adapter off" "Adapter on")
                    (lambda () (bt-toggle-power))))
        (mapcar (lambda (d)
                  (cons (format nil "✓ ~A — disconnect"
                                (getf d :name))
                        (lambda () (bt-disconnect (getf d :mac)))))
                connected)
        (mapcar (lambda (d)
                  (cons (format nil "  ~A — connect"
                                (getf d :name))
                        (lambda () (bt-connect (getf d :mac)))))
                paired)
        (when (null devices)
          (list (cons "no devices found"
                      (lambda ()
                        (message "bluetooth: none known — rescan to discover")))))))))

(defun open-bluetooth-menu ()
  "Open the menu AT ONCE with the devices bluetoothctl already
knows (paired and previously seen) — the click must feel instant.
The Rescan entry runs the ~10s radio scan in a BACKGROUND THREAD
(the nmcli lesson) and reopens with the discoveries.

The menu opens through ipc-enqueue even on the instant path: a
prompt cannot open from inside the IPC command handler (the
network menu learned this first) — it opens from the event loop."
  (ipc-enqueue
    (lambda () (bt-show-menu (bt-devices) (bt-powered-p)))))

(defun bluetooth-rescan ()
  "The Rescan action: scan in the background, reopen the menu when
the discoveries land."
  (message "scanning for bluetooth devices…")
  (bt:make-thread
    (lambda ()
      (let ((devices (bt-scan))
            (powered (bt-powered-p)))
        (ipc-enqueue
          (lambda () (bt-show-menu devices powered))))))
  (values))

(define-command :bluetooth-menu (output args)
  "The bluetooth configurator: scan, connect, disconnect, pair,
power."
  (declare (ignore output args))
  (open-bluetooth-menu))
