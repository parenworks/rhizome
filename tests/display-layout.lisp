;;; Tests for the output layout read from (:displays (:layout ...)):
;;; relative placement against each head's current mode size,
;;; normalization to a 0,0 origin, explicit positions, mode and scale
;;; overrides, matching by connector name or description, heads named
;;; but absent, heads present but not named, the no-op when the layout
;;; already holds, the log lines, the automatic apply on the manager's
;;; done event, the layout sent again after a cancelled answer, a done
;;; skipped while pending, or a layout configured while pending, config
;;; reload, and the display-layout command. The last cases send a
;;; two-head configure form and follow the compositor's answer until
;;; the heads settle. The output manager, its heads and modes, and
;;; every configuration request are stubbed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0) (requests '()) (configs '()) (destroyed '()))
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

    ;; Record configuration requests instead of talking to river.
    ;; A configuration head proxy is replaced by its head's name.
    (let ((conf-heads (make-hash-table)))
      (flet ((head-name (conf-head)
               (getf (gethash (gethash conf-head conf-heads)
                              *display-heads*)
                     :name)))
        (setf (symbol-function 'rwm:zwlr-output-manager-v1.create-configuration)
              (lambda (manager serial)
                (declare (ignore manager))
                (let ((config (make-instance 'wl:wl-proxy)))
                  (push (list :create serial) requests)
                  (push config configs)
                  config))
              (symbol-function 'rwm:zwlr-output-configuration-v1.enable-head)
              (lambda (config head)
                (declare (ignore config))
                (let ((conf-head (make-instance 'wl:wl-proxy)))
                  (setf (gethash conf-head conf-heads) head)
                  (push (list :enable (getf (gethash head *display-heads*)
                                            :name))
                        requests)
                  conf-head))
              (symbol-function 'rwm:zwlr-output-configuration-v1.disable-head)
              (lambda (config head)
                (declare (ignore config))
                (push (list :disable (getf (gethash head *display-heads*)
                                           :name))
                      requests)
                nil)
              (symbol-function 'rwm:zwlr-output-configuration-head-v1.set-mode)
              (lambda (conf-head mode)
                (push (list :mode (head-name conf-head)
                            (getf (gethash mode *display-modes*) :width)
                            (getf (gethash mode *display-modes*) :height))
                      requests)
                nil)
              (symbol-function 'rwm:zwlr-output-configuration-head-v1.set-scale)
              (lambda (conf-head scale)
                (push (list :scale (head-name conf-head) scale) requests)
                nil)
              (symbol-function 'rwm:zwlr-output-configuration-head-v1.set-position)
              (lambda (conf-head x y)
                (push (list :position (head-name conf-head) x y) requests)
                nil)
              (symbol-function 'rwm:zwlr-output-configuration-v1.apply)
              (lambda (config)
                (declare (ignore config))
                (push (list :apply) requests)
                nil)
              (symbol-function 'rwm:zwlr-output-configuration-v1.destroy)
              (lambda (config)
                (push config destroyed)
                nil))))

    (labels ((mode (width height hz)
               (let ((mode (make-instance 'wl:wl-proxy)))
                 (setf (gethash mode *display-modes*)
                       (list :width width :height height
                             :refresh (* hz 1000)))
                 mode))
             (head (name description modes current x y &key (scale 1)
                                                         (enabled t))
               ;; DESCRIPTION is make, model, and serial; the connector
               ;; in parentheses follows, the shape of wlroots' DRM
               ;; backend format string "%s %s%s%s (%s%s%s)"
               (let ((head (make-instance 'wl:wl-proxy)))
                 (setf (gethash head *display-heads*)
                       (list :head head :name name
                             :description (format nil "~A (~A)" description name)
                             :enabled enabled :modes modes
                             :current-mode current
                             :position (cons x y) :scale scale))
                 head))
             (reset (&optional layout)
               (setf *display-heads* (make-hash-table)
                     *display-modes* (make-hash-table)
                     *output-manager* (make-instance 'wl:wl-proxy)
                     *display-serial* 7
                     *display-layout-pending* nil
                     *display-layout-retry* nil
                     *display-layout-retries* 0
                     *display-layout-sent* nil
                     *display-layout-failed* nil
                     *display-head-set* nil
                     *display-layout-absent-keys* nil
                     *display-layout-notes* nil
                     requests '()
                     configs '()
                     destroyed '())
               (configure (list :displays (list :layout layout))))
             (ghost (&key (hdmi-x 1920) (dvi-x 0))
               ;; River's order: DVI-D-1 at 0, HDMI-A-1 to its right
               (let ((dvi (mode 1920 1200 60))
                     (hdmi (mode 1920 1080 60))
                     (hdmi-low (mode 1280 720 60)))
                 (list (head "DVI-D-1" "Dell Inc. DELL U2412M 0FFXD"
                             (list dvi) dvi dvi-x 0)
                       (head "HDMI-A-1" "Samsung Electric Company SyncMaster"
                             (list hdmi hdmi-low) hdmi hdmi-x 0))))
             (positions ()
               ;; name x y of every set_position, sorted by name
               (sort (loop for r in requests
                           when (eq (first r) :position)
                             collect (rest r))
                     #'string< :key #'first))
             (sent-p ()
               (and (assoc :create requests) t))
             (fire (event)
               (dolist (hook (wl:wl-proxy-hooks (first configs)))
                 (funcall hook event)))
             (head-named (name)
               (find name (display-heads)
                     :key (lambda (state) (getf state :name))
                     :test #'string=))
             (head-position (name)
               (getf (head-named name) :position))
             (place-head (name x y)
               (display-head-put (getf (head-named name) :head)
                                 :position (cons x y)))
             (compositor-applies (serial)
               ;; River's answer to the last configuration: each sent
               ;; position lands on its head, the configuration
               ;; succeeds, and the manager sends done with SERIAL
               (dolist (p (positions))
                 (destructuring-bind (name x y) p
                   (place-head name x y)))
               (fire :succeeded)
               (setf requests '())
               (display-manager-event :done serial))
             (quietly (thunk)
               (let ((*standard-output* (make-broadcast-stream)))
                 (funcall thunk))))

      ;; Relative placement against heads of different heights
      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (try "left-of a taller primary places HDMI at 0,0 and DVI at 1920,0"
           (lambda ()
             (list (quietly #'display-apply-layout) (positions)))
           '(:applied (("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0))))
      (try "the configuration carries the last done serial and is applied"
           (lambda () (list (find :create requests :key #'first)
                            (and (assoc :apply requests) t)))
           '((:create 7) t))
      (try "each head is restated at its current mode and scale"
           (lambda ()
             (sort (loop for r in requests
                         when (member (first r) '(:mode :scale))
                           collect (rest r))
                   #'string< :key (lambda (r) (format nil "~S" r))))
           '(("DVI-D-1" 1) ("DVI-D-1" 1920 1200)
             ("HDMI-A-1" 1) ("HDMI-A-1" 1920 1080)))

      (reset '(("HDMI-A-1" :right-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost :dvi-x 1920 :hdmi-x 0)
      (try "right-of uses the anchor's width"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DVI-D-1" 0 0) ("HDMI-A-1" 1920 0)))

      (reset '(("HDMI-A-1" :position (2147483647 0))
               ("DVI-D-1" :position (-1920 0))))
      (ghost)
      (try "normalizing two valid positions cannot send an out-of-range coordinate"
           (lambda () (quietly #'display-apply-layout) (sent-p))
           nil)

      (reset '(("HDMI-A-1" :above "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (try "above uses the placed head's own height"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DVI-D-1" 0 1080) ("HDMI-A-1" 0 0)))

      (reset '(("HDMI-A-1" :below "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (try "below uses the anchor's height"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DVI-D-1" 0 0) ("HDMI-A-1" 0 1200)))

      ;; Normalization
      (reset '(("HDMI-A-1" :position (100 50)) ("DVI-D-1" :position (2020 50))))
      (ghost)
      (try "explicit positions are shifted so the minimum x and y are 0"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0)))

      (reset '(("DVI-D-1" :primary t) ("HDMI-A-1" :left-of "DVI-D-1")))
      (ghost)
      (try "a head placed left of the anchor shifts the anchor right"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0)))

      ;; No-op when the layout already holds
      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost :hdmi-x 0 :dvi-x 1920)
      (try "a layout that already holds sends nothing"
           (lambda () (list (quietly #'display-apply-layout) (sent-p)))
           '(:unchanged nil))

      ;; A head named but absent
      (reset '(("DP-1" :right-of "DVI-D-1")
               ("HDMI-A-1" :left-of "DVI-D-1")
               ("DVI-D-1" :primary t)))
      (ghost)
      (try "a head named in the layout but absent is skipped"
           (lambda () (list (quietly #'display-apply-layout) (positions)))
           '(:applied (("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0))))

      (reset '(("HDMI-A-1" :left-of "DP-1")))
      (ghost)
      (try "a head placed against an absent head keeps its position"
           (lambda () (list (quietly #'display-apply-layout) (sent-p)))
           '(:unchanged nil))

      ;; An absent head is logged when the layout resolves, once
      (flet ((absent-lines ()
               (remove-if-not
                (lambda (line) (search "no head matches" line))
                (uiop:split-string
                 (with-output-to-string (*standard-output*)
                   (display-apply-layout))
                 :separator '(#\Newline)))))
        (reset '(("HDMI-A-9" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
        (ghost)
        (try "a head named in the layout but absent is logged"
             #'absent-lines
             '("; Rhizome: display layout: no head matches \"HDMI-A-9\""))
        (try "a second identical apply does not log it again"
             #'absent-lines
             '())
        (reset '(("HDMI-A-1" :left-of "DP-7")))
        (ghost)
        (try "an absent head named as a relation target is logged"
             #'absent-lines
             '("; Rhizome: display layout: no head matches \"DP-7\"")))

      ;; A spec left out for any other reason is logged, once
      (flet ((skipped-lines ()
               (remove-if-not
                (lambda (line) (search "skipped" line))
                (uiop:split-string
                 (with-output-to-string (*standard-output*)
                   (display-apply-layout))
                 :separator '(#\Newline)))))
        (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :left-of "HDMI-A-1")))
        (ghost)
        (try "specs whose relations form a cycle are logged"
             #'skipped-lines
             '("; Rhizome: display layout: \"HDMI-A-1\" skipped: its relation targets form a cycle"
               "; Rhizome: display layout: \"DVI-D-1\" skipped: its relation targets form a cycle"))
        (try "a cycle is logged once"
             #'skipped-lines
             '())
        (reset '(("DP-2" :primary t) ("HDMI-A-1" :right-of "DP-2")
                 ("DVI-D-1" :right-of "HDMI-A-1")))
        (ghost)
        (let ((off (mode 1920 1080 60)))
          (head "DP-2" "Spare" (list off) nil 0 0 :enabled nil))
        (try "a disabled head and a disabled relation target are logged"
             #'skipped-lines
             '("; Rhizome: display layout: \"DP-2\" skipped: DP-2 is disabled"
               "; Rhizome: display layout: \"HDMI-A-1\" skipped: its relation target DP-2 is disabled"
               "; Rhizome: display layout: \"DVI-D-1\" skipped: its relation target \"HDMI-A-1\" is not placed"))
        (reset '(("U2412M" :primary t) ("Dell" :right-of "HDMI-A-1")
                 ("HDMI-A-1" :left-of "U2412M")))
        (ghost)
        (try "a key whose head another key took is logged"
             #'skipped-lines
             '("; Rhizome: display layout: \"Dell\" skipped: DVI-D-1 is already placed by \"U2412M\"")))

      ;; A head present but not named
      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (let ((edp (mode 2560 1600 60)))
        (head "eDP-1" "BOE laptop panel" (list edp) edp 5000 300))
      (try "a head not named keeps its position and stays enabled"
           (lambda ()
             (quietly #'display-apply-layout)
             (list (positions)
                   (and (find '(:enable "eDP-1") requests :test #'equal) t)))
           '((("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0) ("eDP-1" 5000 300)) t))

      (reset '(("HDMI-A-1" :left-of "eDP-1")))
      (ghost)
      (let ((edp (mode 2560 1600 60)))
        (head "eDP-1" "BOE laptop panel" (list edp) edp 5000 300))
      (try "a head placed against an unnamed head is not shifted"
           (lambda () (quietly #'display-apply-layout)
             (remove "DVI-D-1" (positions) :key #'first :test #'string=))
           '(("HDMI-A-1" 3080 300) ("eDP-1" 5000 300)))

      ;; An unnamed head the layout would overlap moves clear of it
      (reset '(("DP-2" :primary t) ("DP-3" :right-of "DP-2")))
      (let ((edp (mode 1920 1200 60))
            (dp (mode 1920 1080 60)))
        (head "eDP-1" "BOE 0x095F" (list edp) edp 0 0)
        (head "DP-2" "Dell Inc. DELL P2419H 5C1F3K2" (list dp) dp 1920 0)
        (head "DP-3" "Dell Inc. DELL P2419H 9D2G4L3" (list dp) dp 3840 0))
      (try "an unnamed head the layout would overlap moves right of it"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DP-2" 0 0) ("DP-3" 1920 0) ("eDP-1" 3840 0)))
      (try "the moved head holds on the next apply"
           (lambda ()
             (fire :succeeded)
             (place-head "DP-2" 0 0)
             (place-head "DP-3" 1920 0)
             (place-head "eDP-1" 3840 0)
             (setf requests '())
             (list (quietly #'display-apply-layout) (sent-p)))
           '(:unchanged nil))

      (reset '(("HDMI-A-1" :position (0 0)) ("DVI-D-1" :right-of "HDMI-A-1")))
      (ghost)
      (let ((edp (mode 2560 1600 60))
            (dp (mode 1920 1080 60)))
        (head "eDP-1" "BOE 0x095F" (list edp) edp 0 0)
        (head "DP-1" "Goldstar Company Ltd LG ULTRAGEAR" (list dp) dp 1920 0))
      (try "unnamed heads that would overlap move in connector order"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DP-1" 3840 0) ("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0)
             ("eDP-1" 5760 0)))

      ;; A skipped spec's head keeps its position and stays occupied
      (reset '(("DP-1" :primary t)
               ("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :left-of "HDMI-A-1")))
      (ghost :dvi-x 1920 :hdmi-x 3840)
      (let ((dp (mode 1920 1080 60)))
        (head "DP-1" "Dell Inc. DELL P2419H 5C1F3K2" (list dp) dp 0 0)
        (head "eDP-1" "BOE 0x095F" (list dp) dp 0 0))
      (try "a moved head goes right of the heads of a cycle"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DP-1" 0 0) ("DVI-D-1" 1920 0) ("HDMI-A-1" 3840 0)
             ("eDP-1" 5760 0)))

      (reset '(("DP-1" :primary t)
               ("HDMI-A-1" :right-of "DP-9") ("DVI-D-1" :right-of "HDMI-A-1")))
      (ghost :dvi-x 1920 :hdmi-x 3840)
      (let ((dp (mode 1920 1080 60)))
        (head "DP-1" "Dell Inc. DELL P2419H 5C1F3K2" (list dp) dp 0 0)
        (head "eDP-1" "BOE 0x095F" (list dp) dp 1920 0))
      (try "an unnamed head on a skipped spec's head moves"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DP-1" 0 0) ("DVI-D-1" 1920 0) ("HDMI-A-1" 3840 0)
             ("eDP-1" 5760 0)))

      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (let ((off (mode 1920 1080 60)))
        (head "DP-2" "Spare" (list off) nil 0 0 :enabled nil))
      (try "a disabled head stays disabled"
           (lambda ()
             (quietly #'display-apply-layout)
             (list (and (find '(:disable "DP-2") requests :test #'equal) t)
                   (and (find '(:enable "DP-2") requests :test #'equal) t)))
           '(t nil))

      ;; Name and description matching
      (reset '(("hdmi-a-1" :left-of "dvi-d-1") ("dvi-d-1" :primary t)))
      (ghost)
      (try "connector names match ignoring case"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0)))

      (reset '(("syncmaster" :left-of "U2412M") ("U2412M" :primary t)))
      (ghost)
      (try "heads match by a description substring, ignoring case"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0)))

      ;; A connector name never matches another head through the
      ;; connector part of its description
      (reset '(("DP-1" :position (0 0) :scale 2) ("eDP-1" :position (2000 0))))
      (let ((edp (mode 2560 1600 60)))
        (head "eDP-1" "BOE 0x095F" (list edp) edp 0 0))
      (try "an absent DP-1 does not match eDP-1 and is logged"
           (lambda ()
             (let ((result nil))
               (list (remove-if-not
                      (lambda (line) (search "no head matches" line))
                      (uiop:split-string
                       (with-output-to-string (*standard-output*)
                         (setf result (display-apply-layout)))
                       :separator '(#\Newline)))
                     result
                     (sent-p))))
           '(("; Rhizome: display layout: no head matches \"DP-1\"")
             :unchanged nil))

      (reset '(("DP-1" :primary t) ("DP-10" :right-of "DP-1")))
      (let ((dp (mode 1920 1080 60)))
        (head "DP-10" "Goldstar Company Ltd LG ULTRAGEAR" (list dp) dp 1920 0))
      (try "an absent DP-1 does not match DP-10"
           (lambda () (list (quietly #'display-apply-layout) (sent-p)))
           '(:unchanged nil))

      (reset '(("U2412M" :position (0 0))
               ("DVI-D-1" :right-of "HDMI-A-1")
               ("HDMI-A-1" :primary t)))
      (ghost)
      (try "an earlier description key does not take a head a later key names"
           (lambda () (quietly #'display-apply-layout) (positions))
           '(("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0)))

      ;; Mode and scale per head
      (reset '(("HDMI-A-1" :left-of "DVI-D-1" :mode "1280x720@60")
               ("DVI-D-1" :primary t :scale 2)))
      (ghost)
      (try "a mode and a scale override set the size used for placement"
           (lambda ()
             (quietly #'display-apply-layout)
             (list (positions)
                   (find "HDMI-A-1" (remove :mode requests :key #'first
                                            :test-not #'eq)
                         :key #'second :test #'string=)
                   (find "DVI-D-1" (remove :scale requests :key #'first
                                           :test-not #'eq)
                         :key #'second :test #'string=)))
           '((("DVI-D-1" 1280 0) ("HDMI-A-1" 0 0))
             (:mode "HDMI-A-1" 1280 720)
             (:scale "DVI-D-1" 2)))

      (reset '(("eDP-1" :primary t) ("DVI-D-1" :right-of "eDP-1")))
      (ghost)
      (let ((edp (mode 2560 1600 60)))
        (head "eDP-1" "BOE laptop panel" (list edp) edp 5000 0 :scale 1.5))
      (try "a fractional scale places a neighbour at the truncated width"
           (lambda ()
             (quietly #'display-apply-layout)
             (remove "HDMI-A-1" (positions) :key #'first :test #'string=))
           '(("DVI-D-1" 1706 0) ("eDP-1" 0 0)))

      ;; A scale is compared and placed at the 24.8 fixed point value
      ;; river applies: 1.2 becomes 307/256
      (reset '(("DVI-D-1" :position (0 0) :scale 1.2)
               ("HDMI-A-1" :right-of "DVI-D-1")))
      (let ((dvi (mode 1920 1200 60))
            (hdmi (mode 1920 1080 60)))
        (head "DVI-D-1" "Dell Inc. DELL U2412M 0FFXD" (list dvi) dvi 0 0
              :scale 307/256)
        (head "HDMI-A-1" "Samsung Electric Company SyncMaster"
              (list hdmi) hdmi 1601 0))
      (try "a :scale of 1.2 holds against river's 307/256"
           (lambda () (list (quietly #'display-apply-layout) (sent-p)))
           '(:unchanged nil))

      (reset '(("DVI-D-1" :primary t :scale 1.2)
               ("HDMI-A-1" :right-of "DVI-D-1")))
      (ghost)
      (try "a :scale of 1.2 is sent as 307/256 and places a neighbour at 1601"
           (lambda ()
             (quietly #'display-apply-layout)
             (list (positions)
                   (find "DVI-D-1" (remove :scale requests :key #'first
                                           :test-not #'eq)
                         :key #'second :test #'string=)))
           '((("DVI-D-1" 0 0) ("HDMI-A-1" 1601 0))
             (:scale "DVI-D-1" 307/256)))

      (reset '(("HDMI-A-1" :position (0 0) :mode "800x600")))
      (ghost)
      (try "an unknown mode keeps the current mode"
           (lambda ()
             (quietly #'display-apply-layout)
             (find "HDMI-A-1" (remove :mode requests :key #'first
                                      :test-not #'eq)
                   :key #'second :test #'string=))
           '(:mode "HDMI-A-1" 1920 1080))

      ;; A fractional refresh picks the closest mode, not a rounded one
      (reset)
      (let* ((m60 (mode 1920 1080 60))
             (m5994 (mode 1920 1080 2997/50))
             (m50 (mode 1920 1080 50))
             (state (gethash (head "HDMI-A-1" "Samsung Electric Company SyncMaster"
                                   (list m60 m5994 m50) m60 0 0)
                             *display-heads*)))
        (flet ((refresh (string)
                 (let ((mode (display-find-mode state string)))
                   (and mode (getf (gethash mode *display-modes*) :refresh)))))
          (try "@59.94 picks the 59.940 Hz mode over 60.000 Hz"
               (lambda () (refresh "1920x1080@59.94"))
               59940)
          (try "@60 picks the 60.000 Hz mode over 59.940 Hz"
               (lambda () (refresh "1920x1080@60"))
               60000)
          (try "no refresh picks the highest"
               (lambda () (refresh "1920x1080"))
               60000)
          (try "a refresh no mode is near picks nothing"
               (lambda () (refresh "1920x1080@75"))
               nil)))

      ;; Invalid values never reach the compositor: a zero or negative
      ;; scale is a protocol error that ends the connection
      (dolist (bad '(0 -1 0.003 "2"))
        (reset (list (list "DVI-D-1" :position '(0 0) :scale bad)
                     '("HDMI-A-1" :right-of "DVI-D-1")))
        (ghost :hdmi-x 0 :dvi-x 1920)
        (try (format nil "a :scale of ~S is not sent and DVI-D-1 keeps scale 1" bad)
             (lambda ()
               (quietly #'display-apply-layout)
               (remove-if-not (lambda (r) (and (eq (first r) :scale)
                                               (string= (second r) "DVI-D-1")))
                              requests))
             '((:scale "DVI-D-1" 1))))
      (flet ((problem-lines ()
               (remove-if-not
                (lambda (line) (search "ignored" line))
                (uiop:split-string
                 (with-output-to-string (*standard-output*)
                   (display-apply-layout))
                 :separator '(#\Newline)))))
        (reset '(("DVI-D-1" :position (0 0) :scale 0)))
        (ghost)
        (try "an invalid :scale is logged"
             #'problem-lines
             '("; Rhizome: display layout: \"DVI-D-1\" :scale 0 ignored: not a real number from 1/256 to 2147483647/256"))
        (try "an invalid :scale is logged once"
             #'problem-lines
             '()))
      (dolist (bad '((1920.0 0) (0 . 0) (0) "0,0"))
        (reset (list (list "DVI-D-1" :position bad)))
        (ghost)
        (try (format nil "a :position of ~S is ignored and nothing is sent" bad)
             (lambda () (list (quietly #'display-apply-layout) (sent-p)))
             '(:unchanged nil)))
      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (try "a configuration that fails while being built is destroyed"
           (lambda ()
             (let ((set-scale (symbol-function
                               'rwm:zwlr-output-configuration-head-v1.set-scale)))
               (setf (symbol-function 'rwm:zwlr-output-configuration-head-v1.set-scale)
                     (lambda (conf-head scale)
                       (declare (ignore conf-head scale))
                       (error "set_scale failed")))
               (unwind-protect
                    (handler-case (quietly #'display-apply-layout)
                      (error () nil))
                 (setf (symbol-function 'rwm:zwlr-output-configuration-head-v1.set-scale)
                       set-scale)))
             (list (length configs)
                   (and (member (first configs) destroyed) t)
                   (wl:wl-proxy-hooks (first configs))
                   (and (assoc :apply requests) t)
                   *display-layout-pending*))
           '(1 t nil nil nil))

      ;; Logging and the configuration's lifetime
      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (quietly #'display-apply-layout)
      (try "success logs one line naming each placed head"
           (lambda ()
             (string-trim '(#\Newline)
                          (with-output-to-string (*standard-output*)
                            (fire :succeeded))))
           "; Rhizome: display layout applied: HDMI-A-1 0,0 DVI-D-1 1920,0")

      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (quietly #'display-apply-layout)
      (try "a rejected layout is logged"
           (lambda ()
             (and (search "display layout rejected"
                          (with-output-to-string (*standard-output*)
                            (fire :failed)))
                  t))
           t)

      (dolist (answer '(:succeeded :failed :cancelled))
        (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
        (ghost)
        (quietly #'display-apply-layout)
        (try (format nil "a configuration answered ~(~A~) is destroyed and drops its hook"
                     answer)
             (lambda ()
               (let ((config (first configs)))
                 (quietly (lambda () (fire answer)))
                 (list (and (member config destroyed) t)
                       (wl:wl-proxy-hooks config))))
             '(t nil)))

      ;; Answers that leave the layout to be sent again
      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (quietly (lambda () (display-manager-event :done 1)))
      (try "a layout cancelled after a newer done is sent again at once"
           (lambda ()
             (quietly (lambda () (display-manager-event :done 2)))
             (setf requests '())
             (quietly (lambda () (fire :cancelled)))
             (list (find :create requests :key #'first) (positions)))
           '((:create 2) (("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0))))

      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (quietly #'display-apply-layout)
      (try "a layout cancelled with no newer done is not sent again"
           (lambda ()
             (setf requests '())
             (quietly (lambda () (fire :cancelled)))
             (sent-p))
           nil)

      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (quietly (lambda () (display-manager-event :done 8)))
      (try "a done skipped while a layout is pending is handled after the answer"
           (lambda ()
             (let ((dp (mode 1920 1080 60)))
               (head "DP-3" "Projector" (list dp) dp 9000 0))
             (quietly (lambda () (display-manager-event :done 9)))
             (setf requests '())
             (quietly (lambda () (fire :failed)))
             (list (find :create requests :key #'first)
                   (and (find '(:enable "DP-3") requests :test #'equal) t)))
           '((:create 9) t))
      (try "the head set handled after the answer is not laid out again"
           (lambda ()
             (quietly (lambda () (fire :succeeded)))
             (place-head "HDMI-A-1" 4000 0)
             (setf requests '())
             (quietly (lambda () (display-manager-event :done 10)))
             (sent-p))
           nil)

      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (quietly #'display-apply-layout)
      (try "a layout configured while another is pending is sent after the answer"
           (lambda ()
             (setf requests '())
             (quietly
               (lambda ()
                 (configure '(:displays (:layout (("HDMI-A-1" :right-of "DVI-D-1")
                                                  ("DVI-D-1" :primary t)))))))
             (let ((while-pending (sent-p)))
               (place-head "HDMI-A-1" 0 0)
               (place-head "DVI-D-1" 1920 0)
               (setf requests '())
               (quietly (lambda () (fire :succeeded)))
               (list while-pending (positions))))
           '(nil (("DVI-D-1" 0 0) ("HDMI-A-1" 1920 0))))

      ;; A compositor that never applies the layout, and sends done
      ;; before each answer: the configurations sent stay bounded
      (flet ((answer-loop (answer)
               (let ((sent 0) (serial 30))
                 (quietly
                   (lambda () (display-manager-event :done (incf serial))))
                 (loop repeat 20
                       for config = (first configs)
                       while (and config (not (member config destroyed)))
                       do (incf sent)
                          (quietly
                            (lambda ()
                              (display-manager-event :done (incf serial))
                              (fire answer))))
                 sent)))
        (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
        (ghost)
        (try "a compositor that always rejects the layout gets one configuration"
             (lambda () (answer-loop :failed))
             1)
        (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
        (ghost)
        (try "a compositor that always cancels gets the retry limit and no more"
             (lambda () (answer-loop :cancelled))
             (1+ *display-layout-retry-limit*))
        (try "a reload after the retries stop sends the layout again"
             (lambda ()
               (setf requests '())
               (quietly #'apply-config)
               (sent-p))
             t))

      ;; A dock that announces its heads one done at a time: each
      ;; cancelled layout met a new head, so no retry counts toward the
      ;; limit and the last head is laid out
      (reset '(("DP-2" :primary t) ("DP-3" :right-of "DP-2")
               ("DP-4" :right-of "DP-3") ("DP-5" :right-of "DP-4")))
      (let ((dp (mode 1920 1080 60)))
        (head "DP-2" "Dell Inc. DELL P2419H 1A" (list dp) dp 5000 0)
        (quietly (lambda () (display-manager-event :done 8)))
        (loop for name in '("DP-3" "DP-4" "DP-5")
              for serial from 9
              for x from 10000 by 1920
              do (head name "Dell Inc. DELL P2419H 2B" (list dp) dp x 0)
                 (quietly (lambda () (display-manager-event :done serial)))
                 (setf requests '())
                 (quietly (lambda () (fire :cancelled)))))
      (try "a dock adding heads one at a time gets its last head laid out"
           (lambda ()
             (list (find :create requests :key #'first) (positions)))
           '((:create 11)
             (("DP-2" 0 0) ("DP-3" 1920 0) ("DP-4" 3840 0) ("DP-5" 5760 0))))

      ;; The manager's done event
      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (try "the first done after startup applies the layout"
           (lambda ()
             (quietly (lambda () (display-manager-event :done 8)))
             (list (find :create requests :key #'first) (positions)))
           '((:create 8) (("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0))))
      (try "a hotplug while the configuration is pending sends nothing"
           (lambda ()
             (let ((edp (mode 2560 1600 60)))
               (head "eDP-1" "BOE laptop panel" (list edp) edp 5000 0))
             (setf requests '())
             (quietly (lambda () (display-manager-event :done 9)))
             (sent-p))
           nil)
      (try "the answer and the done after the layout's own apply send nothing"
           (lambda ()
             (place-head "HDMI-A-1" 0 0)
             (place-head "DVI-D-1" 1920 0)
             (setf requests '())
             (quietly (lambda () (fire :succeeded)))
             (quietly (lambda () (display-manager-event :done 10)))
             (sent-p))
           nil)
      (try "a done with an unchanged head set leaves a hand-placed head alone"
           (lambda ()
             (place-head "HDMI-A-1" 4000 0)
             (quietly (lambda () (display-manager-event :done 11)))
             (sent-p))
           nil)
      (try "a hotplugged head triggers the layout again"
           (lambda ()
             (let ((dp (mode 1920 1080 60)))
               (head "DP-3" "Projector" (list dp) dp 9000 0))
             (quietly (lambda () (display-manager-event :done 12)))
             (list (find :create requests :key #'first)
                   (remove-if-not (lambda (p) (member (first p)
                                                      '("HDMI-A-1" "DVI-D-1")
                                                      :test #'string=))
                                  (positions))))
           '((:create 12) (("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0))))

      ;; Config reload and the command
      (reset)
      (ghost)
      (try "configuring a layout applies it at once"
           (lambda ()
             (quietly
               (lambda ()
                 (configure '(:displays (:layout (("HDMI-A-1" :left-of "DVI-D-1")
                                                  ("DVI-D-1" :primary t)))))))
             (positions))
           '(("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0)))

      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost)
      (try "the display-layout command applies the layout"
           (lambda ()
             (quietly (lambda () (execute-command nil :display-layout nil)))
             (positions))
           '(("DVI-D-1" 1920 0) ("HDMI-A-1" 0 0)))

      (reset '(("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t)))
      (ghost :hdmi-x 0 :dvi-x 1920)
      (try "the display-layout command reports a layout already in place"
           (lambda ()
             (list (quietly (lambda ()
                              (execute-command nil :display-layout nil)))
                   (sent-p)))
           '("display layout: already in place" nil))

      (reset)
      (ghost)
      (try "no layout configured sends nothing"
           (lambda () (list (quietly #'display-apply-layout) (sent-p)))
           '(:no-layout nil))

      (reset '(("HDMI-A-1" :left-of "DVI-D-1")))
      (setf *output-manager* nil)
      (ghost)
      (try "without an output manager nothing is sent"
           (lambda () (list (quietly #'display-apply-layout) (sent-p)))
           '(:no-manager nil))

      ;; Two heads: river puts HDMI-A-1 right of DVI-D-1, and the
      ;; configure form asks for it on the left
      (reset)
      (ghost)
      (try "a two-head configure form puts HDMI-A-1 left of DVI-D-1"
           (lambda ()
             (quietly
               (lambda ()
                 (rhizome:configure
                  (list :displays
                        '(:layout (("HDMI-A-1" :left-of "DVI-D-1")
                                   ("DVI-D-1" :primary t)))))
                 (compositor-applies 20)))
             (let ((hdmi (head-position "HDMI-A-1"))
                   (dvi (head-position "DVI-D-1")))
               (list (< (car hdmi) (car dvi))
                     (= (+ (car hdmi) 1920) (car dvi))
                     (= (cdr hdmi) (cdr dvi)))))
           '(t t t))
      (try "the settled layout sends nothing on the next done or reload"
           (lambda ()
             (quietly
               (lambda ()
                 (display-manager-event :done 21)
                 (apply-config)
                 (execute-command nil :display-layout nil)))
             (sent-p))
           nil))

    (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
    (unless (zerop fail) (uiop:quit 1))))

(uiop:quit 0)
