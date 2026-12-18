;;; display.lisp — the display configurator
;;;
;;; zwlr_output_management_unstable_v1: the WM tracks every output
;;; head (name, description, modes, current mode, scale, position)
;;; and applies configurations through the manager. This is what
;;; the display-menu bar module drives. River 0.5 removed the old
;;; riverctl interface — this standard wlroots protocol is the way.
;;;
;;; Configuration lifecycle: create_configuration carries the last
;;; done serial; every head must be RESTATED (enable_head + current
;;; mode/scale/position) because the protocol disables unmentioned
;;; heads — a partial config blanks the other outputs. Overrides
;;; land on the target head only. River answers with
;;; succeeded/failed; we surface that via message.

(in-package #:rhizome)

(defvar *output-manager* nil
  "The bound zwlr_output_manager_v1, or NIL before the registry
offers it (or after the manager says finished).")
(defvar *display-serial* 0
  "The manager's last done serial — configurations must carry it.")
(defvar *display-heads* (make-hash-table)
  "Head proxy → state plist: :head :name :description
:physical-size (w h) :enabled :modes (mode proxies, newest first)
:current-mode :position (x . y) :scale.")
(defvar *display-modes* (make-hash-table)
  "Mode proxy → plist: :width :height :refresh (millihertz).")

(defun display-manager-init (registry global-name version)
  "Bind zwlr_output_manager_v1 and start tracking heads."
  (let ((manager (wl:wl-registry.bind registry global-name
                                       (wl:find-interface-named
                                         "zwlr_output_manager_v1")
                                       (min version 4))))
    (setf *output-manager* manager)
    (push (function display-manager-event) (wl:wl-proxy-hooks manager))
    (format t "~&; Rhizome: display: output manager bound (v~D)~%"
            version)))

(defun display-manager-event (event-name &rest args)
  (case event-name
    (:head
     (destructuring-bind (head) args
       (setf (gethash head *display-heads*) (list :head head))
       (push (lambda (event-name &rest args)
               (apply #'display-head-event head event-name args))
             (wl:wl-proxy-hooks head))))
    (:done
     (destructuring-bind (serial) args
       (setf *display-serial* serial)
       ;; A new or changed head set takes the configured layout
       (display-layout-on-done)
       ;; Connector names are known now: per-screen workspace
       ;; counts from (:workspaces :screens) apply
       (when (fboundp 'reconcile-workspace-counts)
         (funcall 'reconcile-workspace-counts :done t))
       ;; Heads are named now: a takeover waiting on connector names
       ;; resolves in the next manage pass (takeover.lisp, loads later)
       (when (and *wm-proxy*
                  (fboundp 'saved-outputs-awaited-p)
                  (funcall 'saved-outputs-awaited-p))
         (request-manage-dirty))))
    (:finished
     (setf *output-manager* nil))))

(defun display-head-event (head event-name &rest args)
  (case event-name
    (:name (display-head-put head :name (first args)))
    (:description (display-head-put head :description (first args)))
    (:physical-size (display-head-put head :physical-size args))
    (:enabled (display-head-put head :enabled (plusp (first args))))
    (:mode
     (destructuring-bind (mode) args
       (let ((state (gethash head *display-heads*)))
         (display-head-put head :modes (cons mode (getf state :modes))))
       (push (lambda (event-name &rest args)
               (apply #'display-mode-event mode event-name args))
             (wl:wl-proxy-hooks mode))))
    (:current-mode (display-head-put head :current-mode (first args)))
    (:position
     (display-head-put head :position (cons (first args) (second args))))
    (:scale (display-head-put head :scale (first args)))
    (:transform (display-head-put head :transform (first args)))
    (:finished (remhash head *display-heads*))))

(defun display-mode-event (mode event-name &rest args)
  (case event-name
    (:size
     (display-mode-put mode :width (first args))
     (display-mode-put mode :height (second args)))
    (:refresh (display-mode-put mode :refresh (first args)))
    (:finished (remhash mode *display-modes*))))

(defun display-head-put (head key value)
  "Threaded plist update — setf-getf rebinds locals instead of
mutating the list (the decorations.lisp lesson): copy, set, write
the result back to the hash."
  (let ((state (copy-list (gethash head *display-heads*))))
    (setf (getf state key) value)
    (setf (gethash head *display-heads*) state)))

(defun display-mode-put (mode key value)
  (let ((state (copy-list (gethash mode *display-modes*))))
    (setf (getf state key) value)
    (setf (gethash mode *display-modes*) state)))

(defun display-logical-size (mode scale &optional (transform 0))
  "Logical size of a head showing MODE at SCALE under TRANSFORM, as
(values w h): the mode's pixel size divided by SCALE and truncated,
as wlroots computes an output's effective resolution.

Width and height are swapped for a transform that turns the head a
quarter: an odd wl_output.transform value, or one of the keywords
:|90|, :|270|, :FLIPPED-90, and :FLIPPED-270. Returns 0 0 when MODE
or its size is unknown. A missing or non-positive SCALE counts as 1."
  (let* ((info (and mode (gethash mode *display-modes*)))
         (scale (if (and (realp scale) (plusp scale)) scale 1))
         (w (truncate (or (getf info :width) 0) scale))
         (h (truncate (or (getf info :height) 0) scale)))
    (if (if (integerp transform)
            (oddp transform)
            (member transform '(:|90| :|270| :flipped-90 :flipped-270)))
        (values h w)
        (values w h))))

(defun display-heads ()
  "All tracked heads as state plists, ordered by name."
  (sort (loop for state being the hash-values of *display-heads*
              when (getf state :name)
              collect state)
        #'string< :key (lambda (state) (getf state :name))))

(defun display-mode-label (mode)
  "Human label for a mode proxy: \"1920x1080 @ 60Hz\"."
  (let ((info (and mode (gethash mode *display-modes*))))
    (if (and info (getf info :width) (getf info :refresh))
        (format nil "~Ax~A @ ~DHz"
                (getf info :width) (getf info :height)
                (round (/ (getf info :refresh) 1000)))
        "?")))

(defun display-apply (target &key mode scale)
  "Send a configuration: every tracked head is restated at its
current state (the protocol disables unmentioned heads — a partial
config blanks the other outputs); TARGET gets the MODE/SCALE
override. Returns T when the apply was sent."
  (unless *output-manager*
    (message "display: no output manager")
    (return-from display-apply nil))
  (let ((config (rwm:zwlr-output-manager-v1.create-configuration
                  *output-manager* *display-serial*)))
    (push (lambda (event-name &rest args)
            (declare (ignore args))
            (case event-name
              (:succeeded (message "display: applied"))
              (:failed (message "display: configuration rejected"))
              (:cancelled (message "display: cancelled"))))
          (wl:wl-proxy-hooks config))
    (dolist (state (display-heads))
      (let* ((head (getf state :head))
             (targetp (eq head target))
             (conf-head (rwm:zwlr-output-configuration-v1.enable-head
                          config head)))
        (unless (and targetp mode)
          (let ((current (getf state :current-mode)))
            (when current
              (rwm:zwlr-output-configuration-head-v1.set-mode
                conf-head current))))
        (unless (and targetp scale)
          (let ((current (getf state :scale)))
            (when current
              (rwm:zwlr-output-configuration-head-v1.set-scale
                conf-head current))))
        (let ((pos (getf state :position)))
          (when pos
            (rwm:zwlr-output-configuration-head-v1.set-position
              conf-head (car pos) (cdr pos))))
        (when targetp
          (when mode
            (rwm:zwlr-output-configuration-head-v1.set-mode
              conf-head mode))
          (when scale
            (rwm:zwlr-output-configuration-head-v1.set-scale
              conf-head scale)))))
    (rwm:zwlr-output-configuration-v1.apply config)
    t))

;;; --- Output layout from config ---
;;;
;;; (:displays (:layout SPECS)) positions heads declaratively. Each
;;; spec is (KEY . OPTIONS); KEY matches a head's connector name, or
;;; failing that a substring of its description without the
;;; connector part, ignoring case. Connector names are matched for
;;; every spec before any description.
;;; OPTIONS:
;;;   :position (X Y)    explicit position
;;;   :primary T         anchor at 0,0 for relative placement
;;;   :left-of KEY, :right-of KEY, :above KEY, :below KEY
;;;   :mode "WxH" or "WxH@HZ", :scale N
;;; "Primary" names only the anchor of relative placement: river has
;;; no primary output. Heads placed from :position or :primary, and
;;; heads placed relative to them, are shifted together so their
;;; minimum x and y are 0. A head placed against an unnamed head is
;;; placed against its current position and is not shifted. Any other
;;; unnamed head keeps its position unless a placed head would overlap
;;; it, and then moves to the right of every other head.

(defvar *display-layout-pending* nil
  "True while a configuration sent by DISPLAY-APPLY-LAYOUT awaits
river's succeeded, failed, or cancelled event.")

(defvar *display-layout-retry* nil
  "True when a done or an apply arrived while a layout was pending: the
answer to the pending configuration lays out the heads again.")

(defparameter *display-layout-retry-limit* 2
  "Automatic retries DISPLAY-LAYOUT-ANSWERED sends in a row before it
stops. A done with a new head set, a config reload, or the
display-layout command starts a new count.")

(defvar *display-layout-retries* 0
  "Automatic retries sent since the last apply that was not one.")

(defvar *display-layout-retrying* nil
  "True while DISPLAY-LAYOUT-ANSWERED sends an automatic retry. Any
other call to DISPLAY-APPLY-LAYOUT resets *DISPLAY-LAYOUT-RETRIES*.")

(defvar *display-layout-sent* nil
  "(HEAD-SET . SPECS) of the layout configuration last sent: the head
set as DISPLAY-HEAD-SET returned it, and the layout specs.")

(defvar *display-layout-failed* nil
  "(HEAD-SET . SPECS) of the last layout configuration the compositor
rejected, or NIL. No automatic retry sends this layout for this head
set again; a success clears it.")

(defvar *display-head-set* nil
  "The head set seen at the last done the layout handled, as
DISPLAY-HEAD-SET returns it. NIL before the first done.")

(defvar *display-layout-absent-keys* nil
  "The layout keys that matched no head when absent heads were last
logged, in spec order.")

(defvar *display-layout-notes* nil
  "The layout problems recorded by the last DISPLAY-NOTE-LAYOUT-PROBLEMS,
as log lines. A problem is logged once while it persists.")

(defun display-head-set ()
  "The current heads as (name . enabled-p) pairs, ordered by name."
  (mapcar (lambda (state)
            (cons (getf state :name) (and (getf state :enabled) t)))
          (display-heads)))

(defun display-parse-mode (string)
  "Parse \"WxH\" or \"WxH@HZ\", HZ such as 60 or 59.94. Return (values
width height refresh), REFRESH in millihertz rounded to an integer, or
NIL when absent; NIL when STRING is malformed."
  (when (stringp string)
    (ppcre:register-groups-bind ((#'parse-integer width height) hz fraction)
        ("^\\s*(\\d+)x(\\d+)(?:@(\\d+)(?:\\.(\\d*))?)?\\s*$" string)
      (values width height
              (and hz
                   (round (* 1000
                             (+ (parse-integer hz)
                                (if (plusp (length fraction))
                                    (/ (parse-integer fraction)
                                       (expt 10 (length fraction)))
                                    0)))))))))

(defun display-find-mode (state string)
  "The mode of head STATE named by STRING (see DISPLAY-PARSE-MODE), or
NIL. With a refresh, the mode whose refresh is closest to it, within
0.5 Hz; without one, the highest refresh."
  (multiple-value-bind (width height refresh) (display-parse-mode string)
    (when width
      (flet ((refresh-of (mode)
               (or (getf (gethash mode *display-modes*) :refresh) 0)))
        (let ((matches
                (remove-if-not
                 (lambda (mode)
                   (let ((info (gethash mode *display-modes*)))
                     (and info
                          (eql (getf info :width) width)
                          (eql (getf info :height) height)
                          (or (null refresh)
                              (and (getf info :refresh)
                                   (<= (abs (- (getf info :refresh) refresh))
                                       500))))))
                 (getf state :modes))))
          (first (if refresh
                     (sort matches #'<
                           :key (lambda (mode)
                                  (abs (- (refresh-of mode) refresh))))
                     (sort matches #'> :key #'refresh-of))))))))

(defun display-layout-key= (a b)
  "Whether layout keys A and B name the same head: STRING-EQUAL for
two strings, EQUAL otherwise."
  (if (and (stringp a) (stringp b))
      (string-equal a b)
      (equal a b)))

(defun display-description-sans-connector (description)
  "DESCRIPTION without the parenthesized connector part wlroots ends it
with, as in \"Dell Inc. DELL U2412M 0FFXD (DVI-D-1)\". Without it, a
key such as \"DP-1\" would match the description of eDP-1."
  (ppcre:regex-replace "\\s*\\([^()]*\\)\\s*$" description ""))

(defun display-layout-name-match (key states)
  "The state in STATES whose name is KEY ignoring case, or NIL."
  (find key states :key (lambda (state) (getf state :name))
                   :test #'display-layout-key=))

(defun display-layout-description-match (key states)
  "The first state in STATES whose description, without its connector
part (see DISPLAY-DESCRIPTION-SANS-CONNECTOR), contains KEY ignoring
case, or NIL."
  (and (stringp key)
       (find-if (lambda (state)
                  (let ((description (getf state :description)))
                    (and (stringp description)
                         (search key (display-description-sans-connector
                                      description)
                                 :test #'char-equal))))
                states)))

(defun display-layout-match (key states)
  "The state in STATES whose name is KEY ignoring case, else the first
whose description contains KEY (see DISPLAY-LAYOUT-DESCRIPTION-MATCH),
else NIL."
  (or (display-layout-name-match key states)
      (display-layout-description-match key states)))

(defun display-layout-assign (specs states)
  "The head state each spec in SPECS lays out, as a list parallel to
SPECS holding NIL for a spec that takes no head. Each state in STATES
goes to one spec at most. Connector names are matched for every spec
before any description, so a description key never takes a head that
a later spec names exactly."
  (let ((keys (mapcar (lambda (spec) (and (consp spec) (first spec))) specs))
        (assigned (make-list (length specs)))
        (free states))
    (flet ((assign (matcher)
             (loop for key in keys
                   for cell on assigned
                   unless (or (car cell) (null key))
                     do (let ((state (funcall matcher key free)))
                          (when state
                            (setf (car cell) state
                                  free (remove state free)))))))
      (assign #'display-layout-name-match)
      (assign #'display-layout-description-match))
    assigned))

(defun display-layout-scale (value)
  "VALUE rounded down to 24.8 fixed point, the scale river applies and
reports back, or NIL when river cannot take it: VALUE must be a real
number that rounds to a value from 1/256 to the largest wl_fixed
value. A zero or negative scale is a protocol error that ends the
connection."
  (and (realp value)
       (let ((scale (/ (floor (* (rational value) 256)) 256)))
         (and (<= 1/256 scale #x7fffffff/256)
              scale))))

(defun display-layout-position-p (value)
  "Whether VALUE is a position to send: a list of two (SIGNED-BYTE 32)
integers."
  (and (consp value) (consp (cdr value)) (null (cddr value))
       (typep (first value) '(signed-byte 32))
       (typep (second value) '(signed-byte 32))))

(defun display-layout-clean-options (key options)
  "OPTIONS of the layout spec for KEY without an invalid :scale or
:position. Return (values options notes), NOTES holding one log line
per option removed. OPTIONS that are not a property list are removed
whole."
  (if (not (handler-case (evenp (list-length options))
             ;; a dotted or circular list
             (type-error () nil)))
      (values '()
              (list (format nil "~S options ignored: not a property list"
                            key)))
      (let ((clean '()) (notes '()))
        (loop for (option value) on options by #'cddr
              do (case option
                   (:scale
                    (let ((scale (display-layout-scale value)))
                      (if scale
                          (setf clean (list* scale option clean))
                          (push (format nil "~S :scale ~S ignored: not a real number from 1/256 to 2147483647/256"
                                        key value)
                                notes))))
                   (:position
                    (if (display-layout-position-p value)
                        (setf clean (list* value option clean))
                        (push (format nil "~S :position ~S ignored: not a list of two 32-bit integers"
                                      key value)
                              notes)))
                   (t (setf clean (list* value option clean)))))
        (values (nreverse clean) (nreverse notes)))))

(defun display-note-layout-problems (notes)
  "Log each line in NOTES that the previous call did not record, and
record NOTES for the next call."
  (dolist (note notes)
    (unless (member note *display-layout-notes* :test #'string=)
      (format t "~&; Rhizome: display layout: ~A~%" note)))
  (setf *display-layout-notes* notes))

(defun display-resolve-layout (specs states)
  "Resolve layout SPECS against the enabled head STATES. Return one
plist per placed spec, in spec order:
  :state  the head's state plist
  :x :y   the resolved position
  :mode   the mode to set (the override, else the current mode)
  :scale  the scale to set (the override, else the current scale)
A spec whose head is absent, or whose relation names an absent head,
is left out, as is a spec skipped for a cause listed below. The head
of a spec left out keeps its position. A head no spec names keeps its
position unless a placed head, or the enabled head of a spec left
out, would overlap it; such heads follow the placed specs in the
result, each to the right of every other head and top-aligned with
the placed ones, in connector order. A head a relation places against
is never moved. An invalid :scale or :position is ignored (see
DISPLAY-LAYOUT-CLEAN-OPTIONS). The second value lists one log line
per problem found: an invalid option, or a spec skipped because
  its head is disabled
  its head is taken by another spec
  its relation target is disabled
  its relation target is not placed
  its relation targets form a cycle"
  (let* ((all-states states)
         (states (remove-if-not (lambda (state) (getf state :enabled))
                                states))
         (notes '())
         (assigned (display-layout-assign specs states))
         (entries
           (progn
             (loop for spec in specs
                   for state in assigned
                   for key = (and (consp spec) (first spec))
                   when state
                     collect
                         (let* ((options
                                  (multiple-value-bind (clean problems)
                                      (display-layout-clean-options key (rest spec))
                                    (setf notes (append notes problems))
                                    clean))
                                (wanted (getf options :mode))
                                (mode (and wanted
                                           (display-find-mode state wanted))))
                           (when (and wanted (null mode))
                             (format t "~&; Rhizome: display layout: ~A has no mode ~A; keeping ~A~%"
                                     (getf state :name) wanted
                                     (display-mode-label
                                      (getf state :current-mode))))
                           (list :key key :state state :options options
                                 :mode (or mode (getf state :current-mode))
                                 :scale (or (getf options :scale)
                                            (getf state :scale)
                                            1))))))
         ;; state -> (x y kind); kind :free is normalized, :fixed is not
         (placed (make-hash-table :test 'eq))
         ;; unnamed heads a relation places against
         (anchors '()))
    (labels ((size (entry)
               (display-logical-size (getf entry :mode) (getf entry :scale)
                                     (getf (getf entry :state) :transform)))
             (entry-for (state)
               (find state entries :key (lambda (e) (getf e :state))))
             (relation (entry)
               (loop for (rel target) on (getf entry :options) by #'cddr
                     when (member rel '(:left-of :right-of :above :below))
                       return (list rel target)))
             (target-state (key)
               (let ((entry (find key entries
                                  :key (lambda (e) (getf e :key))
                                  :test #'display-layout-key=)))
                 (if entry
                     (getf entry :state)
                     (display-layout-match key states))))
             (target-place (state)
               (or (gethash state placed)
                   (unless (entry-for state)
                     ;; an unnamed head stays where it is
                     (pushnew state anchors)
                     (let ((pos (getf state :position)))
                       (list (or (car pos) 0) (or (cdr pos) 0) :fixed)))))
             (state-rect (state)
               ;; (x y w h) of a head not in the layout, where it is now
               (let ((pos (getf state :position)))
                 (multiple-value-bind (w h) (target-size state)
                   (list (or (car pos) 0) (or (cdr pos) 0) w h))))
             (overlap-p (a b)
               (destructuring-bind (ax ay aw ah) a
                 (destructuring-bind (bx by bw bh) b
                   (and (plusp aw) (plusp ah) (plusp bw) (plusp bh)
                        (< ax (+ bx bw)) (< bx (+ ax aw))
                        (< ay (+ by bh)) (< by (+ ay ah))))))
             (target-size (state)
               (let ((entry (entry-for state)))
                 (if entry
                     (size entry)
                     (display-logical-size (getf state :current-mode)
                                           (getf state :scale)
                                           (getf state :transform))))))
      ;; Seeds: explicit positions, the anchor, and specs with no
      ;; placement of their own (they keep their current position)
      (dolist (entry entries)
        (let ((options (getf entry :options))
              (state (getf entry :state)))
          (cond ((getf options :position)
                 (destructuring-bind (x y) (getf options :position)
                   (setf (gethash state placed) (list x y :free))))
                ((getf options :primary)
                 (setf (gethash state placed) (list 0 0 :free)))
                ((null (relation entry))
                 (let ((pos (getf state :position)))
                   (setf (gethash state placed)
                         (list (or (car pos) 0) (or (cdr pos) 0) :fixed)))))))
      ;; Relations, until no more resolve
      (loop for progress = nil
            do (dolist (entry entries)
                 (let ((state (getf entry :state)))
                   (unless (gethash state placed)
                     (destructuring-bind (rel key) (relation entry)
                       (let* ((target (target-state key))
                              (place (and target (not (eq target state))
                                          (target-place target))))
                         (when place
                           (destructuring-bind (tx ty kind) place
                             (multiple-value-bind (w h) (size entry)
                               (multiple-value-bind (tw th) (target-size target)
                                 (setf (gethash state placed)
                                       (ecase rel
                                         (:left-of (list (- tx w) ty kind))
                                         (:right-of (list (+ tx tw) ty kind))
                                         (:above (list tx (- ty h) kind))
                                         (:below (list tx (+ ty th) kind)))
                                       progress t))))))))))
            while progress)
      ;; One line for each spec left out for a reason other than an
      ;; absent head, which DISPLAY-NOTE-ABSENT-HEADS logs
      (flet ((note (control &rest args)
               (setf notes (append notes
                                   (list (apply #'format nil control args)))))
             (disabled (key)
               (let ((state (display-layout-match
                             key (remove-if (lambda (state) (getf state :enabled))
                                            all-states))))
                 (and state (getf state :name))))
             (next-entry (entry)
               (let ((target (target-state (second (relation entry)))))
                 (and target (entry-for target)))))
        (loop for spec in specs
              for state in assigned
              for key = (and (consp spec) (first spec))
              when (and key (null state))
                do (let* ((taken (display-layout-match key states))
                          (index (and taken (position taken assigned)))
                          (owner (and index (nth index specs))))
                     (cond (owner
                            (note "~S skipped: ~A is already placed by ~S"
                                  key (getf taken :name) (first owner)))
                           ((disabled key)
                            (note "~S skipped: ~A is disabled" key (disabled key))))))
        (dolist (entry entries)
          (unless (gethash (getf entry :state) placed)
            (let* ((key (getf entry :key))
                   (target-key (second (relation entry)))
                   (target (target-state target-key)))
              (cond ((null target)
                     (when (disabled target-key)
                       (note "~S skipped: its relation target ~A is disabled"
                             key (disabled target-key))))
                    ((let ((seen '()))
                       (do ((next (next-entry entry) (next-entry next)))
                           ((or (null next) (eq next entry) (member next seen))
                            (eq next entry))
                         (push next seen)))
                     (note "~S skipped: its relation targets form a cycle" key))
                    (t
                     (note "~S skipped: its relation target ~S is not placed"
                           key target-key)))))))
      ;; Normalize the free group to a 0,0 origin
      (let ((free (loop for place being the hash-values of placed
                        when (eq (third place) :free)
                          collect place)))
        (when free
          (let ((dx (reduce #'min free :key #'first))
                (dy (reduce #'min free :key #'second)))
            (dolist (place free)
              (decf (first place) dx)
              (decf (second place) dy)))))
      (let* ((plan (loop for entry in entries
                         for place = (gethash (getf entry :state) placed)
                         when place
                           collect (list :state (getf entry :state)
                                         :x (first place) :y (second place)
                                         :mode (getf entry :mode)
                                         :scale (getf entry :scale))))
             (laid (append (mapcar (lambda (item)
                                     (multiple-value-bind (w h)
                                         (size (entry-for (getf item :state)))
                                       (list (getf item :x) (getf item :y) w h)))
                                   plan)
                           (mapcar #'state-rect anchors)))
             ;; the heads of skipped specs, which keep their position,
             ;; mode, and scale
             (occupied (append laid
                               (loop for entry in entries
                                     for state = (getf entry :state)
                                     for pos = (getf state :position)
                                     unless (gethash state placed)
                                       collect (multiple-value-bind (w h)
                                                   (display-logical-size
                                                    (getf state :current-mode)
                                                    (getf state :scale)
                                                    (getf state :transform))
                                                 (list (or (car pos) 0)
                                                       (or (cdr pos) 0)
                                                       w h)))))
             (unnamed (remove-if (lambda (state)
                                   (or (entry-for state) (member state anchors)))
                                 states))
             (movers (remove-if-not
                      (lambda (state)
                        (let ((rect (state-rect state)))
                          (some (lambda (other) (overlap-p rect other))
                                occupied)))
                      unnamed)))
        ;; An unnamed head the layout would overlap goes to the right of
        ;; every other head, top-aligned with the layout, in connector
        ;; order
        (when movers
          (let ((x (reduce #'max
                           (append occupied
                                   (mapcar #'state-rect
                                           (set-difference unnamed movers)))
                           :key (lambda (rect) (+ (first rect) (third rect)))))
                (y (reduce #'min (or laid occupied) :key #'second)))
            (dolist (state movers)
              (setf plan (append plan
                                 (list (list :state state :x x :y y
                                             :mode (getf state :current-mode)
                                             :scale (or (getf state :scale) 1)))))
              (incf x (third (state-rect state))))))
        ;; Normalization, relative placement and moving unnamed heads can
        ;; overflow even when each configured coordinate fits on the wire.
        (dolist (item plan)
          (unless (display-layout-position-p (list (getf item :x) (getf item :y)))
            (return-from display-resolve-layout
              (values nil (append notes (list "resolved position outside signed 32-bit range; keeping current layout"))))))
        (values plan notes)))))

(defun display-layout-holds-p (plan)
  "Whether every head in PLAN already has its planned position, mode,
and scale."
  (every (lambda (item)
           (let* ((state (getf item :state))
                  (pos (getf state :position)))
             (and (equal pos (cons (getf item :x) (getf item :y)))
                  (eq (getf item :mode) (getf state :current-mode))
                  (let ((scale (getf state :scale)))
                    (and scale (= (getf item :scale) scale))))))
         plan))

(defun display-layout-summary (plan)
  "\"NAME X,Y\" for each head in PLAN, space separated."
  (format nil "~{~A~^ ~}"
          (mapcar (lambda (item)
                    (format nil "~A ~D,~D" (getf (getf item :state) :name)
                            (getf item :x) (getf item :y)))
                  plan)))

(defun display-send-layout (plan)
  "Send one configuration: heads in PLAN take their planned position,
mode, and scale; every other enabled head is restated as it is, and a
disabled head stays disabled. Sets *DISPLAY-LAYOUT-PENDING*. River's
answer goes to DISPLAY-LAYOUT-ANSWERED. A configuration not applied
because of an error is destroyed before the error propagates."
  (let* ((serial *display-serial*)
         (summary (display-layout-summary plan))
         ;; (head) to disable, or (head mode scale pos) to enable
         (requests
           (mapcar (lambda (state)
                     (let ((item (find (getf state :head) plan
                                       :key (lambda (item)
                                              (getf (getf item :state) :head)))))
                       (if (not (getf state :enabled))
                           (list (getf state :head))
                           (list (getf state :head)
                                 (if item (getf item :mode) (getf state :current-mode))
                                 (if item (getf item :scale) (getf state :scale))
                                 (if item
                                     (cons (getf item :x) (getf item :y))
                                     (getf state :position))))))
                   (display-heads)))
         (config (rwm:zwlr-output-manager-v1.create-configuration
                  *output-manager* serial))
         (applied nil))
    (unwind-protect
         (progn
           (push (lambda (event-name &rest args)
                   (declare (ignore args))
                   (when (member event-name '(:succeeded :failed :cancelled))
                     (display-layout-answered event-name config serial summary)))
                 (wl:wl-proxy-hooks config))
           (dolist (request requests)
             (destructuring-bind (head &optional (mode nil enablep) scale pos)
                 request
               (if (not enablep)
                   (rwm:zwlr-output-configuration-v1.disable-head config head)
                   (let ((conf-head (rwm:zwlr-output-configuration-v1.enable-head
                                     config head)))
                     (when mode
                       (rwm:zwlr-output-configuration-head-v1.set-mode conf-head mode))
                     (when scale
                       (rwm:zwlr-output-configuration-head-v1.set-scale conf-head scale))
                     (when pos
                       (rwm:zwlr-output-configuration-head-v1.set-position
                        conf-head (car pos) (cdr pos)))))))
           (rwm:zwlr-output-configuration-v1.apply config)
           (setf applied t
                 *display-layout-pending* t))
      (unless applied
        (setf (wl:wl-proxy-hooks config) nil)
        (rwm:zwlr-output-configuration-v1.destroy config)))))

(defun display-layout-answered (outcome config serial summary)
  "Handle river's OUTCOME (:succeeded, :failed, or :cancelled) for
CONFIG, a layout configuration sent with SERIAL that placed SUMMARY.
Logs one line, destroys CONFIG and drops its hooks, and clears
*DISPLAY-LAYOUT-PENDING*. A failure records the layout and head set in
*DISPLAY-LAYOUT-FAILED*; a success clears that record.

Sends an automatic retry against the current serial when
*DISPLAY-LAYOUT-RETRY* is set, or when OUTCOME is :cancelled and a
newer done has arrived since SERIAL, unless:
  - the current layout and head set are the ones that failed, or
  - *DISPLAY-LAYOUT-RETRY-LIMIT* retries were sent in a row.
Retries count from zero again when the head set differs from the one
the answered layout was sent for. A refusal for the retry limit leaves
*DISPLAY-HEAD-SET* unchanged, so the next done lays out the new heads.
Either refusal logs one line. Errors in the retry are logged."
  (format t (ecase outcome
              (:succeeded "~&; Rhizome: display layout applied: ~A~%")
              (:failed "~&; Rhizome: display layout rejected by the compositor: ~A~%")
              (:cancelled "~&; Rhizome: display layout cancelled (heads changed): ~A~%"))
          summary)
  (setf (wl:wl-proxy-hooks config) nil)
  (rwm:zwlr-output-configuration-v1.destroy config)
  (setf *display-layout-pending* nil)
  (case outcome
    (:failed (setf *display-layout-failed* *display-layout-sent*))
    (:succeeded (setf *display-layout-failed* nil)))
  (when (or *display-layout-retry*
            (and (eq outcome :cancelled)
                 (not (eql serial *display-serial*))))
    (let ((heads (display-head-set)))
      (setf *display-layout-retry* nil)
      ;; A changed head set is a real hotplug; the limit is for a
      ;; compositor that cancels the same configuration forever
      (unless (equal heads (car *display-layout-sent*))
        (setf *display-layout-retries* 0))
      (cond ((equal (cons heads (config-getf '(:displays) :layout))
                    *display-layout-failed*)
             (setf *display-head-set* heads)
             (format t "~&; Rhizome: display layout not retried: rejected for these heads~%"))
            ((>= *display-layout-retries* *display-layout-retry-limit*)
             (format t "~&; Rhizome: display layout not retried: ~D retries in a row~%"
                     *display-layout-retries*))
            (t
             (setf *display-head-set* heads)
             (incf *display-layout-retries*)
             (let ((*display-layout-retrying* t))
               (handler-case (display-apply-layout)
                 (error (e)
                   (format t "~&; Rhizome: display layout failed: ~A~%" e)))))))))

(defun display-layout-absent-keys (specs states)
  "The keys SPECS names, as a head or as a relation target, that match
no state in STATES (see DISPLAY-LAYOUT-MATCH). Spec order, no
duplicates."
  (let ((keys '()))
    (dolist (spec specs)
      (when (consp spec)
        (pushnew (first spec) keys :test #'display-layout-key=)
        (loop for (rel target) on (rest spec) by #'cddr
              when (member rel '(:left-of :right-of :above :below))
                do (pushnew target keys :test #'display-layout-key=))))
    (remove-if (lambda (key) (display-layout-match key states))
               (nreverse keys))))

(defun display-note-absent-heads (specs states)
  "Log one line for each key in SPECS that matches no head in STATES.
Log only when that set of keys differs from the one last logged, so an
unchanged layout applied again stays quiet."
  (let ((absent (display-layout-absent-keys specs states)))
    (unless (equal absent *display-layout-absent-keys*)
      (setf *display-layout-absent-keys* absent)
      (dolist (key absent)
        (format t "~&; Rhizome: display layout: no head matches ~S~%" key)))))

(defun display-apply-layout (&optional (specs (config-getf '(:displays) :layout)))
  "Lay out the heads from SPECS, by default (:displays :layout).
Return one of:
  :applied     a configuration was sent
  :unchanged   the layout already holds; nothing was sent
  :pending     an earlier layout awaits river's answer; the heads are
               laid out again when it arrives (*DISPLAY-LAYOUT-RETRY*)
  :no-layout   SPECS is empty
  :no-manager  the output manager is not bound
Keys in SPECS that match no head are logged (see
DISPLAY-NOTE-ABSENT-HEADS), and so is each problem the layout has (see
DISPLAY-NOTE-LAYOUT-PROBLEMS). Outside an automatic retry, resets
*DISPLAY-LAYOUT-RETRIES*."
  (unless *display-layout-retrying*
    (setf *display-layout-retries* 0))
  (cond ((null specs) :no-layout)
        ((null *output-manager*) :no-manager)
        (*display-layout-pending*
         (setf *display-layout-retry* t)
         :pending)
        (t
         (let ((heads (display-heads)))
           (display-note-absent-heads specs heads)
           (multiple-value-bind (plan notes) (display-resolve-layout specs heads)
             (display-note-layout-problems notes)
             (if (display-layout-holds-p plan)
                 :unchanged
                 (progn (setf *display-layout-sent*
                              (cons (display-head-set) specs))
                        (display-send-layout plan)
                        :applied)))))))

(defun display-layout-on-done ()
  "Apply the configured layout when the head set differs from the one
recorded at the last handled done, and record the new set. While a
layout is pending, set *DISPLAY-LAYOUT-RETRY* instead: the answer to
that layout lays out the heads again (see DISPLAY-LAYOUT-ANSWERED).
Errors are logged, not signalled."
  (if *display-layout-pending*
      (setf *display-layout-retry* t)
      (let ((heads (display-head-set)))
        (unless (equal heads *display-head-set*)
          (setf *display-head-set* heads)
          (handler-case (display-apply-layout)
            (error (e)
              (format t "~&; Rhizome: display layout failed: ~A~%" e)))))))
