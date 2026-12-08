;;; Rhizome bar - a configurable status bar / mode-line
;;;
;;; A mode-line in the StumpWM tradition, rendered directly from the
;;; window manager's own state. The bar runs on its own Wayland
;;; connection in its own thread so its tick loop never blocks the WM
;;; event loop; it is a zwlr layer-shell surface with an exclusive zone
;;; so river reserves space for it and tiled windows avoid it.
;;;
;;; Configuration lives in *config* (see config.lisp). Modules are
;;; functions returning strings; the :left/:center/:right module lists
;;; can be changed live from the REPL.

(in-package #:rhizome)

;;; --- State ---

(defparameter *bar-thread* nil
  "The bar's tick thread.")
(defparameter *bar-running* nil
  "Whether the bar thread should keep running.")
(defparameter *bar-state* nil
  "Connection/surface state plist for the running bar:
:display :compositor :shm :layer-shell :output :surface
:layer-surface :shm-fd :shm-ptr :shm-size :wl-pool :wl-buffer
:width :height :mapped")

(defvar *bar-cache* (make-hash-table)
  "Maps module names to (cons timestamp string) for rate-limited modules.")

;;; --- WM snapshot ---
;;;
;;; The bar runs as its own process, so it reads the WM's state
;;; snapshot from the file written by update-wm-snapshot in
;;; wm-protocol.lisp.

(defvar *wm-snapshot* '(:layout nil :windows 0 :workspace 1
                        :workspace-count 9 :occupied nil :focused nil)
  "Fallback snapshot, used until the WM writes a real one.")

(defun bar-snapshot ()
  "The WM's state snapshot (workspace, windows, layout, focus),
read from the snapshot file. Refreshed at most once per tick."
  (bar-cached :snapshot 0
              (lambda ()
                (or (handler-case
                      (with-open-file (s (snapshot-pathname))
                        (read s))
                      (error () nil))
                    *wm-snapshot*))))

;;; --- Pointer state (module click/scroll support) ---

(defparameter *bar-output-states* (make-hash-table)
  "Per-output bar state: output proxy → the state hash holding that
output's :surface :layer-surface :width :height :mapped :shm-fd
:shm-ptr :shm-size :wl-pool :wl-buffer :hitboxes. One bar process,
one surface (and one shm buffer) per output.")

(defparameter *bar-surface-states* (make-hash-table)
  "wl_surface proxy → that output's bar state (pointer routing).")

(defparameter *bar-pointer-ostate* nil
  "The per-output bar state whose surface holds the pointer, or NIL.")

(defun bar-pointer-hitboxes ()
  "The hitboxes of the bar the pointer is over: its own ostate's, NIL
included, so a bar not yet rendered takes no click. With no bar under
the pointer, *bar-hitboxes*, which the render loop binds per bar and
leaves NIL outside it; never another bar's."
  (if *bar-pointer-ostate*
      (gethash :hitboxes *bar-pointer-ostate*)
      *bar-hitboxes*))

(defparameter *bar-pointer-x* nil
  "Pointer x position on the bar surface, NIL when outside.")
(defparameter *bar-axis-accumulator* 0
  "Accumulated vertical scroll axis values since the last axis-stop.")
(defparameter *tray-render-stamp* 0
  "The *tray-changed* value at the last render; a mismatch forces a
bar re-render even when text modules are unchanged.")

(defparameter *bar-hover-rendered* '%none
  "The bar-hover-key value as of the last render: the bar holding the
pointer and the module under it ('%none for the module when the pointer
is off every bar). Pointer motion alone must re-render: the hover veil
otherwise bakes into the buffer at click time and stays greyed over the
module until unrelated content changes.")

(defparameter *bar-hitboxes* nil
  "Module click regions: list of (module-name start-x end-x),
recorded during rendering.")

;;; --- Module helpers ---

(defun bar-cached (module interval thunk)
  "Return the cached value for MODULE, refreshing via THUNK at most
once per INTERVAL seconds."
  (let* ((entry (gethash module *bar-cache*))
         (now (get-universal-time)))
    (when (or (null entry) (>= (- now (car entry)) interval))
      (setf entry (cons now
                        (handler-case
                            (or (funcall thunk) "")
                          (error () ""))))
      (setf (gethash module *bar-cache*) entry))
    (cdr entry)))

(defun bar-read-file (path)
  "Return the first line of a file, trimmed, or NIL."
  (with-open-file (s path :direction :input :if-does-not-exist nil)
    (when s
      (let ((line (read-line s nil nil)))
        (when line (string-trim " " line))))))

(defun bar-join (strings)
  "Join non-empty strings with a double space separator."
  (let ((parts (remove "" strings :test #'string=)))
    (with-output-to-string (out)
      (loop for part in parts
            for first = t then nil
            unless first do (princ "  " out)
            do (princ part out)))))

;;; --- Modules ---
;;;
;;; Each module is a function of no arguments returning either a
;;; string, or a list of (text . color) parts where color is a hex
;;; string ("#7aa2f7") or NIL for the segment's base color.

(defun bar-module-tray ()
  "The tray module's text part: none (icons only)."
  nil)

(defun tray-item-icon (item)
  "An item's drawable icon: (w h data) from IconPixmap (ARGB32
converted to RGBA, scaled to the bar's icon size), or the theme
icon resolved through load-icon from IconName. NIL when the item
has nothing drawable."
  (or (and (getf item :icon)
           (destructuring-bind (w h data) (getf item :icon)
             (when (and (plusp w) (plusp h)
                        (>= (length data) (* 4 w h)))
               (scale-icon w h data *bar-icon-size*))))
      (and (getf item :icon-name)
           (load-icon (getf item :icon-name)))
      (and (getf item :icon-name)
           (load-icon (pathname-name (getf item :icon-name))))))

(defun bar-draw-tray (ptr width height x y base-r base-g base-b)
  "Draw every tray item's icon at (X, Y); one hitbox per item so
clicks/scrolls route to tray-click / tray-scroll. ALWAYS returns
a number: an empty or iconless tray returning NIL poisons the
x-threading for every module after it — the bar vanishes (the
2026-11-04 invisible-bar bug)."
  (dolist (item *tray-items*)
    (let* ((icon (tray-item-icon item))
           (start x))
      (when icon
        (destructuring-bind (iw ih idata) icon
          (loop for iy below ih
                for py = (+ y iy)
                while (< py height)
                do (loop for ix below *bar-icon-size*
                         for px = (+ x ix)
                         while (< px width)
                         do (let* ((idx (* (+ (* iy *bar-icon-size*) ix) 4))
                                   (a (aref idata (+ idx 3)))
                                   (r (aref idata idx))
                                   (g (aref idata (+ idx 1)))
                                   (b (aref idata (+ idx 2))))
                              (when (plusp a)
                                (bar-set-pixel
                                  ptr width height px py
                                  (floor (/ (+ (* a r) (* (- 255 a) base-r)) 255))
                                  (floor (/ (+ (* a g) (* (- 255 a) base-g)) 255))
                                  (floor (/ (+ (* a b) (* (- 255 a) base-b))
                                            255)))))))))
      (incf x *bar-icon-size*)
      (push (list item start x) *bar-hitboxes*)
      (incf x 4)))
  (+ x *bar-module-gap*))

(defun bar-module-layout ()
  (let ((layout (getf (bar-snapshot) :layout)))
    (when layout (string-downcase (symbol-name layout)))))

(defun bar-module-windows ()
  (let ((count (getf (bar-snapshot) :windows)))
    (when (plusp count)
      (format nil "~D win~:P" count))))

(defun bar-module-focused ()
  (getf (bar-snapshot) :focused))

(defun bar-module-recording ()
  "A REC marker while any screen capture session is active
(screencasts, portals; v5 capture_sessions events via the
snapshot's :recording flag). Add :recording to a bar segment to
use it."
  (if (getf (bar-snapshot) :recording)
      (list (list* "REC " (theme-color :bar-recording)))
      ""))

(defun bar-own-screen (snapshot)
  "The SNAPSHOT :screens entry for the output this bar is on, matched
by wl_output global name (our per-output bars carry it as
*bar-render-registry-name*); else the first entry; else one built
from the snapshot's top-level fields (a WM without :screens)."
  (let ((screens (getf snapshot :screens))
        (mine (or *bar-render-registry-name*
                  (and *bar-state*
                       (gethash :output-global-name *bar-state*)))))
    (or (and mine
             (find mine screens
                   :key (lambda (screen) (getf screen :wl-name))
                   :test #'eql))
        (first screens)
        (let ((count (getf snapshot :workspace-count 9)))
          (list :index-base 1
                :workspace (getf snapshot :workspace 1)
                :count count
                :labels (loop for i from 1 to count
                              collect (princ-to-string i))
                :occupied (getf snapshot :occupied))))))

(defun bar-module-echo ()
  "The WM's echo text (the snapshot's :echo, e.g. fselect's hint) in
the accent colour, or \"\" when there is none. It takes the centre
segment while shown unless the bar configuration places :echo itself."
  (let ((text (getf (bar-snapshot) :echo)))
    (if (and (stringp text) (plusp (length text)))
        (list (list* text (theme-color :bar-clock-time) nil))
        "")))

(defun bar-module-workspaces ()
  "One cell per workspace of this bar's screen, labelled by name or
display number: the active workspace in the accent colour, under a
pill; occupied workspaces in the foreground colour; empty ones muted.
Each part carries :cell (DISPLAY-NUMBER CONNECTOR) for clicks. The
pill lights on the FOCUSED display (the current-output indicator);
other displays show it dim."
  (let* ((screen (bar-own-screen (bar-snapshot)))
         (current (getf screen :workspace 1))
         (occupied (getf screen :occupied))
         (base (getf screen :index-base 1))
         (connector (getf screen :connector))
         ;; focused-display indicator: the current pill lights up on
         ;; the display commands target; other displays show it dim
         (this-focused (eql *bar-render-registry-name*
                            (getf (bar-snapshot) :focused-output)))
         (accent (if this-focused
                    (theme-color :bar-workspace-current)
                    (theme-color :bar-workspace-occupied)))
         (fg (theme-color :bar-workspace-occupied))
         (muted (theme-color :bar-workspace-empty))
         (gap (config-getf '(:bar :workspaces) :gap :default 8)))
    (loop for label in (getf screen :labels)
          for i from 1
          collect (list* label
                         (cond ((= i current) accent)
                               ((member i occupied) fg)
                               (t muted))
                         (append (when (= i current) '(:pill t))
                                 (list :gap gap
                                       :cell (list (+ i base -1)
                                                   connector)))))))

(defun bar-module-battery ()
  "Battery percentage from /sys/class/power_supply, e.g. \"75%\"."
  (bar-cached :battery
              (config-getf '(:modules :battery) :interval :default 5)
              (lambda ()
                (let ((cap (bar-read-file "/sys/class/power_supply/BAT1/capacity"))
                      (status (bar-read-file "/sys/class/power_supply/BAT1/status")))
                  (when cap
                    (let ((charging (string-equal status "Charging")))
                      (list (list (concatenate 'string cap
                                               (if charging "%" ""))
                                  nil
                                  :icon :battery
                                  :level (parse-integer cap :junk-allowed t)
                                  :charging charging))))))))

(defun bar-module-volume ()
  "Volume percentage via wpctl, e.g. \"VOL 45%\" or \"MUTED\"."
  (bar-cached :volume
              (config-getf '(:modules :volume) :interval :default 5)
              (lambda ()
                (let* ((output (uiop:run-program
                                 '("wpctl" "get-volume" "@DEFAULT_AUDIO_SINK@")
                                 :output :string :ignore-error-status t))
                       (line (with-input-from-string (s output)
                               (read-line s nil nil))))
                  (cond
                    ((and line (search "MUTED" line))
                     (list (list "MUTED" nil :icon :volume :muted t
                                 :on-click "pavucontrol")))
                    ((and line (search "Volume:" line))
                     (let* ((num (string-trim " " (subseq line (1+ (search ":" line)))))
                            (vol (read-from-string num)))
                       (list (list (format nil "~A%" (round (* 100 vol)))
                                   nil :icon :volume :muted nil
                                   :on-click "pavucontrol"))))
                    (t ""))))))

(defun bar-module-display ()
  "Display brightness percentage with a monitor icon."
  (bar-cached :display
              (config-getf '(:modules :display) :interval :default 10)
              (lambda ()
                (handler-case
                    (let* ((out (uiop:run-program '("brightnessctl" "info")
                                                   :output :string
                                                   :ignore-error-status t))
                           (pct (when (and out (search "%" out))
                                  (let* ((pc (position #\( out))
                                         (pe (position #\% out)))
                                    (when (and pc pe (> pe pc))
                                      (subseq out (1+ pc) pe))))))
                      (when pct
                        (list (list pct nil :icon :display
                                    :on-click "rhizome-cmd display-menu"))))
                  (error () nil)))))

(defun bar-module-bluetooth ()
  "The bluetooth rune — visible whenever the adapter is POWERED
(even with nothing connected, so the first pairing is clickable),
with the connected count when more than one. Opens the bluetooth
menu on click. NIL (module hidden) when the adapter is off or
absent."
  (bar-cached :bluetooth
              (config-getf '(:modules :bluetooth) :interval :default 10)
              (lambda ()
                (handler-case
                    (let ((show (uiop:run-program
                                  '("bluetoothctl" "show")
                                  :output :string :ignore-error-status t)))
                      (when (search "Powered: yes" show)
                        (let* ((out (uiop:run-program
                                      '("bluetoothctl" "devices" "Connected")
                                      :output :string :ignore-error-status t))
                               (count (count #\Newline out)))
                          (list (list (if (< count 2) "" (format nil "~D" count))
                                      nil :icon :bluetooth
                                      :on-click "rhizome-cmd bluetooth-menu")))))
                  (error () nil)))))

(defun bar-module-network ()
  "Active network connection name via nmcli, e.g. \"WIFI MyWifi\"."
  (bar-cached :network
              (config-getf '(:modules :network) :interval :default 10)
              (lambda ()
                (let ((output (uiop:run-program
                                '("nmcli" "-t" "-f" "NAME,TYPE"
                                  "connection" "show" "--active")
                                :output :string :ignore-error-status t)))
                  (with-input-from-string (s output)
                    (let ((line (read-line s nil nil)))
                      (when (and line (plusp (length line)))
                        (let* ((colon (position #\: line))
                               (name (if colon (subseq line 0 colon) line))
                               (type (if colon (subseq line (1+ colon)) "")))
                          (cond
                            ((search "wireless" type)
                             (list (list name nil :icon :wifi
                                         :on-click "rhizome-cmd network-menu")))
                            ((search "ethernet" type)
                             (list (list "ETH" nil :icon :ethernet
                                         :on-click "rhizome-cmd network-menu")))
                            (t name))))))))))

;;; --- System modules (hostname, memory, CPU) ---

(defparameter *bar-hostname* nil
  "The memoized host name shown by the :hostname module, or NIL before
the first lookup.")

(defparameter *bar-meminfo-path* "/proc/meminfo"
  "File read by the :memory module.")

(defparameter *bar-proc-stat-path* "/proc/stat"
  "File read by the :cpu module.")

(defvar *bar-cpu-previous* nil
  "The previous /proc/stat sample, (total . idle) jiffies, or NIL.")

(defun bar-split-fields (line)
  "Split LINE on spaces and tabs, dropping empty fields."
  (loop with start = 0
        for end = (position-if (lambda (c) (member c '(#\Space #\Tab)))
                               line :start start)
        for field = (subseq line start end)
        when (plusp (length field)) collect field
        while end
        do (setf start (1+ end))))

(defun bar-read-meminfo (&optional (path *bar-meminfo-path*))
  "Read MemTotal and MemAvailable, in kB, from the meminfo file at PATH.
Return them as two values, or NIL when the file is missing, unreadable,
or lacks either field. Never signals."
  (handler-case
      (with-open-file (s path :direction :input :if-does-not-exist nil)
        (when s
          (let (total available)
            (loop for line = (read-line s nil nil)
                  while (and line (not (and total available)))
                  do (let ((fields (bar-split-fields line)))
                       (when (second fields)
                         (let ((value (parse-integer (second fields)
                                                     :junk-allowed t)))
                           (cond ((string= (first fields) "MemTotal:")
                                  (setf total value))
                                 ((string= (first fields) "MemAvailable:")
                                  (setf available value)))))))
            (when (and total available (plusp total))
              (values total available)))))
    (error () nil)))

(defun bar-memory-percent (total available)
  "Percentage of TOTAL kB in use, given AVAILABLE kB, rounded."
  (round (* 100 (- total available)) total))

(defun bar-module-memory ()
  "Memory in use as a percentage of MemTotal, from /proc/meminfo:
\"MEM 21%\", or \"MEM --\" when the file cannot be read. Refreshes every
:interval seconds (default 5)."
  (bar-cached :memory
              (config-getf '(:modules :memory) :interval :default 5)
              (lambda ()
                (multiple-value-bind (total available) (bar-read-meminfo)
                  (if total
                      (format nil "MEM ~D%" (bar-memory-percent total available))
                      "MEM --")))))

(defun bar-read-proc-stat (&optional (path *bar-proc-stat-path*))
  "Read the aggregate cpu line of the stat file at PATH. Return
(total . idle) in jiffies: total sums user, nice, system, idle, iowait,
irq, softirq, and steal; idle is idle plus iowait. Guest time is already
counted in user and nice. Return NIL when the file is missing,
unreadable, or has no aggregate cpu line. Never signals."
  (handler-case
      (with-open-file (s path :direction :input :if-does-not-exist nil)
        (when s
          (loop for line = (read-line s nil nil)
                while line
                do (let ((fields (bar-split-fields line)))
                     (when (equal (first fields) "cpu")
                       (let ((counts (mapcar (lambda (f)
                                               (parse-integer f :junk-allowed t))
                                             (subseq (rest fields)
                                                     0 (min 8 (length (rest fields)))))))
                         (return
                           (when (and (>= (length counts) 5)
                                      (every #'integerp counts))
                             (cons (reduce #'+ counts)
                                   (+ (fourth counts) (fifth counts)))))))))))
    (error () nil)))

(defun bar-cpu-percent (previous current)
  "Busy percentage between two (total . idle) samples, rounded. NIL
when PREVIOUS is NIL, no time elapsed, or a counter went backwards."
  (when (and previous current)
    (let ((total (- (car current) (car previous)))
          (idle (- (cdr current) (cdr previous))))
      (when (and (plusp total) (<= 0 idle total))
        (round (* 100 (- total idle)) total)))))

(defun bar-module-cpu ()
  "CPU usage across all cores since the previous sample, from the
aggregate line of /proc/stat: \"CPU 6%\". Shows \"CPU --\" on the first
sample and when the file cannot be read. Samples every :interval
seconds (default 2), so the figure covers that interval."
  (bar-cached :cpu
              (config-getf '(:modules :cpu) :interval :default 2)
              (lambda ()
                (let* ((current (bar-read-proc-stat))
                       (percent (bar-cpu-percent *bar-cpu-previous* current)))
                  (setf *bar-cpu-previous* current)
                  (if percent
                      (format nil "CPU ~D%" percent)
                      "CPU --")))))

(defun bar-module-hostname ()
  "The host name, from /proc/sys/kernel/hostname or MACHINE-INSTANCE,
looked up once and memoized in *bar-hostname*. Empty when neither
yields a name."
  (or *bar-hostname*
      (let ((name (find-if (lambda (s) (and (stringp s) (plusp (length s))))
                           (list (handler-case
                                     (bar-read-file "/proc/sys/kernel/hostname")
                                   (error () nil))
                                 (handler-case (machine-instance)
                                   (error () nil))))))
        (if name
            (setf *bar-hostname* name)
            ""))))

(defun bar-module-clock ()
  "Clock formatted per the config's :format (a small strftime subset:
%H %M %S %d %m %y %Y %a %A %b %B). Typography hierarchy: the date
part renders muted, the time part accent — split at the format's
last space. A single-segment format stays one part."
  (let* ((fmt (config-getf '(:modules :clock) :format
                           :default "%a %d %b %H:%M"))
         (space (position #\Space fmt :from-end t)))
    (if space
        (list (list (bar-format-clock (subseq fmt 0 space))
                    (theme-color :bar-clock-date)
                    :gap 10)
              (list (bar-format-clock (subseq fmt (1+ space)))
                    (theme-color :bar-clock-time)))
        (bar-format-clock fmt))))

(defun bar-format-clock (format)
  "Format the current time according to FORMAT, supporting a small
strftime subset: %H %M %S %d %m %y %Y %a %A %b %B."
  (multiple-value-bind (second minute hour date month year day-of-week)
      (get-decoded-time)
    ;; Common Lisp counts day-of-week from 0 = Monday
    (let ((short-days #("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
          (long-days #("Monday" "Tuesday" "Wednesday" "Thursday"
                       "Friday" "Saturday" "Sunday"))
          (short-months #("Jan" "Feb" "Mar" "Apr" "May" "Jun"
                           "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
          (long-months #("January" "February" "March" "April" "May" "June"
                         "July" "August" "September" "October" "November" "December")))
      (with-output-to-string (out)
        (loop with i = 0
              while (< i (length format))
              for char = (char format i)
              do (cond
                   ((and (char= char #\%) (< (1+ i) (length format)))
                    (let ((code (char format (1+ i))))
                      (princ (case code
                               (#\H (format nil "~2,'0D" hour))
                               (#\M (format nil "~2,'0D" minute))
                               (#\S (format nil "~2,'0D" second))
                               (#\d (format nil "~2,'0D" date))
                               (#\m (format nil "~2,'0D" month))
                               (#\y (format nil "~2,'0D" (mod year 100)))
                               (#\Y (format nil "~D" year))
                               (#\a (aref short-days day-of-week))
                               (#\A (aref long-days day-of-week))
                               (#\b (aref short-months (1- month)))
                               (#\B (aref long-months (1- month)))
                               (t (string code)))
                             out))
                    (incf i 2))
                   (t (princ char out) (incf i 1))))))))

(defparameter *bar-modules*
  '((:workspaces . bar-module-workspaces)
    (:layout . bar-module-layout)
    (:windows . bar-module-windows)
    (:focused . bar-module-focused)
    (:recording . bar-module-recording)
    (:hostname . bar-module-hostname)
    (:memory . bar-module-memory)
    (:cpu . bar-module-cpu)
    (:echo . bar-module-echo)
    (:clock . bar-module-clock)
    (:battery . bar-module-battery)
    (:volume . bar-module-volume)
    (:network . bar-module-network)
    (:display . bar-module-display)
    (:bluetooth . bar-module-bluetooth))
  "Maps configured module names to their rendering functions.")

(defparameter *bar-module-gap* 16
  "Pixels of empty space between modules.")

(defun bar-module-parts (module)
  "Render one module to a list of parts. A part is
(text color . plist): color NIL means the segment's base color,
and the plist tail carries render flags — :gap N adds N pixels of
breathing room after the part, :pill T blends the part's colour
into a rounded fill behind the text (the active-workspace marker).
Unknown or failing modules render empty. EMPTY STRINGS are
dropped: bar-cached substitutes \"\" when a thunk errors, and
empty text renders nothing."
  (let ((fn (cdr (assoc module *bar-modules*))))
    (when fn
      (handler-case
          (let ((out (funcall fn)))
            (typecase out
              (string (when (plusp (length out))
                        (list (cons out nil))))
              ;; drop EMPTY parts — but an icons-only part (no text,
              ;; an :icon flag) is legitimate: the bluetooth rune with
              ;; nothing connected carries no count
              (list (remove-if (lambda (part)
                                 (and (or (null (first part))
                                          (zerop (length (first part))))
                                      (null (getf (bar-part-flags part) :icon))))
                               out))
              (t nil)))
        (error () nil)))))

(defun bar-part-flags (part)
  "The plist tail of a part. NIL for the classic dotted shape
((text . color)) — (cdr part) being an atom, not a list, is the
telltale."
  (let ((rest (cdr part)))
    (when (listp rest) (cddr part))))

(defun bar-part-width (part)
  "Pixel width of one part: icon + text advance + gap."
  (+ (if (getf (bar-part-flags part) :icon)
         (bar-icon-width) 0)
     (bar-text-width (first part))
     (or (getf (bar-part-flags part) :gap 0) 0)))

(defun bar-segment-modules (position)
  "The configured module list for :left, :center or :right. While the
snapshot carries an :echo and no segment names :echo, the centre
segment is (:echo) alone, so the text has the middle of the bar on a
narrow output."
  (let ((modules (config-getf '(:bar :modules) position :default nil)))
    (if (and (eq position :center)
             (getf (bar-snapshot) :echo)
             (notany (lambda (segment)
                       (member :echo (config-getf '(:bar :modules) segment
                                                  :default nil)))
                     '(:left :center :right)))
        '(:echo)
        modules)))

(defun bar-segment-width (modules)
  "Total pixel width of a module list, including inter-module gaps
and per-part :gap flags, so centered/right segments line up with
what is actually drawn."
  (let ((content
          (reduce #'+
                  (mapcar (lambda (module)
                            (cond
                              ((icons-module-p module)
                               (bar-icons-width module))
                              ((tray-module-p module)
                               (bar-tray-width))
                              (t
                               (reduce #'+
                                       (mapcar #'bar-part-width
                                               (bar-module-parts module))
                                       :initial-value 0))))
                          modules)
                  :initial-value 0)))
    (+ content (* *bar-module-gap* (length modules)))))

;;; --- Icons module (application icons with click actions) ---
;;;
;;; A module spec of the form (:icons (entry ...)) renders each
;;; entry's icon as a 16x16 image; entries carry their own click
;;; actions inline:
;;;
;;;   (:icons ((:icon "flameshot" :on-click "flameshot gui")
;;;            (:icon "variety" :on-click "variety")
;;;            (:icon "/path/to/custom.png" :on-click "rhizome-cmd lock")))

(defparameter *bar-icon-size* 16
  "Rendered icon size (fits the 20px default bar).")
(defparameter *bar-icon-cache* (make-hash-table :test 'equal)
  "Maps icon specs to scaled RGBA data (list width height vector).")
(defparameter *bar-icon-dirs*
  '("/usr/share/icons/hicolor/128x128/apps/"
    "/usr/share/icons/hicolor/64x64/apps/"
    "/usr/share/icons/hicolor/48x48/apps/"
    "/usr/share/icons/hicolor/256x256/apps/"
    "/usr/share/icons/hicolor/scalable/apps/"
    "/usr/share/pixmaps/")
  "Icon search order for name specs (PNG only; SVG skipped).")

(defun icons-module-p (module)
  "Whether MODULE is an icons module spec: (:icons (entry ...))."
  (and (listp module) (eq (first module) :icons)))

(defun tray-module-p (module)
  "Whether MODULE is the tray module (:tray)."
  (eq module :tray))

(defun bar-tray-width ()
  "Pixel width of the tray module: every item's icon plus spacing."
  (+ (* (length *tray-items*) (+ *bar-icon-size* 4))
     (if *tray-items* *bar-module-gap* 0)))

(defun bar-icons-entries (module)
  "The icon entries of an icons module."
  (second module))

(defun bar-icons-width (module)
  "Pixel width of an icons module (icons + inter-icon gaps)."
  (* (+ *bar-icon-size* 4) (length (bar-icons-entries module))))

(defun icon-svg-cache-path (svg)
  "Where SVG's rasterized PNG lives (~/.cache/rhizome/icons/)."
  (let* ((name (pathname-name svg))
         (dir (merge-pathnames #P".cache/rhizome/icons/"
                               (user-homedir-pathname))))
    (ensure-directories-exist dir)
    (merge-pathnames (make-pathname :name name :type "png") dir)))

(defun rasterize-icon-svg (svg)
  "Rasterize SVG to a 64x64 PNG via rsvg-convert (cached by name).
Returns the PNG path, or NIL when the tool is missing or fails."
  (let ((png (icon-svg-cache-path svg)))
    (or (and (probe-file png) png)
        (handler-case
            (progn
              (uiop:run-program
                (list "rsvg-convert" "-w" "64" "-h" "64"
                      "--output" (namestring png) (namestring svg))
                :ignore-error-status t)
              (and (probe-file png) png))
          (error () nil)))))

(defun icon-theme-search (spec)
  "Search every installed icon theme's category directories for
SPEC.png or SPEC.svg (the SNI items that only ship themed icons —
variety-indicator, for one — live in panel/status categories the
hicolor apps search never sees). Returns a PNG path or NIL."
  (labels ((find-ext (type)
             (loop for root in (append
                                  (list (merge-pathnames
                                          #P".local/share/icons/"
                                          (user-homedir-pathname)))
                                  (uiop:directory* #P"/usr/share/icons/*/"))
                   for hits = (directory
                                (merge-pathnames
                                  (make-pathname
                                    :directory '(:relative :wild-inferiors)
                                    :name spec :type type)
                                  root))
                   when hits return (first hits))))
    (or (find-ext "png")
        (let ((svg (find-ext "svg")))
          (and svg (rasterize-icon-svg svg))))))

(defun find-icon-file (spec)
  "Resolve an :icon spec — an absolute path, or an icon name searched
in the standard hicolor apps directories (PNG), then every theme's
category directories (PNG or rasterized SVG)."
  (cond ((and (find #\/ spec) (probe-file spec)) spec)
        (t (or (loop for dir in *bar-icon-dirs*
                     for file = (concatenate 'string dir spec ".png")
                     when (probe-file file)
                       return file)
               (icon-theme-search spec)))))

(defun scale-icon (source-w source-h source-data target-size)
  "Scale decoded RGBA data to TARGET-SIZE x TARGET-SIZE,
nearest-neighbor. Returns (width height data). Handles any source
bit depth — some .desktop icons are 16-bit PNGs, whose samples
exceed 255; those shift down to 8 bits."
  (let ((out (make-array (* target-size target-size 4)
                         :element-type '(unsigned-byte 8)
                         :initial-element 0)))
    (flet ((sample (idx)
             (let ((v (row-major-aref source-data idx)))
               (if (> v 255)
                   (ash v -8)             ; 16-bit PNG: shift to 8-bit
                   v))))
      (loop for ty below target-size
            for sy = (floor (* ty source-h) target-size)
            do (loop for tx below target-size
                     for sx = (floor (* tx source-w) target-size)
                     for sidx = (* (+ (* sy source-w) sx) 4)
                     for tidx = (* (+ (* ty target-size) tx) 4)
                     do (loop for c below 4
                              do (setf (aref out (+ tidx c))
                                       (sample (+ sidx c)))))))
    (list target-size target-size out)))

(defun load-icon (spec &key (size *bar-icon-size*))
  "SPEC's icon, decoded and scaled to SIZE px; cached. NIL if the
icon cannot be found or decoded."
  ;; Negative caching is load-bearing: a spec that RESOLVES to no file
  ;; must be remembered as NIL, or find-icon-file re-walks the theme
  ;; tree (:wild-inferiors) on every render — the 5.3s bar-lag. A
  ;; gethash miss and a cached NIL are distinguished by the second
  ;; value; the decode-failure case was already cached, but the
  ;; file-not-found case never was.
  (multiple-value-bind (cached present-p)
      (gethash (cons spec size) *bar-icon-cache*)
    (if present-p
        cached
        (setf (gethash (cons spec size) *bar-icon-cache*)
              (let ((file (find-icon-file spec)))
                (when file
                  (handler-case
                      (let ((png (pngload:load-file file :flatten t)))
                        (scale-icon (pngload:width png)
                                    (pngload:height png)
                                    (pngload:data png)
                                    size))
                    (error () nil))))))))

(defun bar-draw-icons (ptr width height x y module base-r base-g base-b)
  "Draw an icons module's entries at (X, Y); one hitbox per entry so
the existing click/scroll chain runs each entry's :on-click /
:on-scroll-* commands. Returns the x after the module plus gap."
  (dolist (entry (bar-icons-entries module))
    (let* ((icon (load-icon (getf entry :icon)))
           (start x))
      (when icon
        (destructuring-bind (iw ih idata) icon
          (declare (ignore iw))
          (loop for iy below ih
                for py = (+ y iy)
                while (< py height)
                do (loop for ix below *bar-icon-size*
                         for px = (+ x ix)
                         while (< px width)
                         do (let* ((idx (* (+ (* iy *bar-icon-size*) ix) 4))
                                   (a (aref idata (+ idx 3)))
                                   (r (aref idata idx))
                                   (g (aref idata (+ idx 1)))
                                   (b (aref idata (+ idx 2))))
                              (when (plusp a)
                                (bar-set-pixel
                                  ptr width height px py
                                  (floor (/ (+ (* a r) (* (- 255 a) base-r)) 255))
                                  (floor (/ (+ (* a g) (* (- 255 a) base-g)) 255))
                                  (floor (/ (+ (* a b) (* (- 255 a) base-b))
                                            255))))))))
        (incf x *bar-icon-size*)
        (push (list entry start x) *bar-hitboxes*)))
    (incf x 4))
  (+ x *bar-module-gap*))

;;; --- Rendering ---

(defun bar-set-pixel (ptr width height px py r g b)
  "Set pixel at (PX, PY) to RGB color (BGRA layout in the buffer),
premultiplied by the surface alpha (ARGB buffers). The offset
comes from surface-index — the ONE row-major formula, bounds-
checked; out-of-range writes are no-ops."
  (let ((idx (surface-index width height px py)))
    (unless (null idx)
      (let* ((a (bar-surface-alpha))
             (offset (* 4 idx)))
        (setf (cffi:mem-aref ptr :unsigned-char offset)
                (round (* b a) 255)
              (cffi:mem-aref ptr :unsigned-char (1+ offset))
                (round (* g a) 255)
              (cffi:mem-aref ptr :unsigned-char (+ offset 2))
                (round (* r a) 255)
              (cffi:mem-aref ptr :unsigned-char (+ offset 3)) a)))))

(defun bar-surface-alpha ()
  "The bar/message/prompt surfaces' alpha byte. (:bar :opacity
1.0) = opaque; the buffers are ARGB8888, which Wayland requires
PREMULTIPLIED — every writer premultiplies by this."
  (round (* 255 (min 1.0 (max 0.0
            (config-getf '(:bar) :opacity :default 0.9))))))

(defun bar-clear (ptr width height r g b)
  "Fill the bar buffer with a solid, translucent-capable color
(premultiplied ARGB)."
  (let* ((a (bar-surface-alpha))
         (pixel (logior (ash a 24)
                        (ash (round (* r a) 255) 16)
                        (ash (round (* g a) 255) 8)
                        (round (* b a) 255))))
    (loop for i below (* width height) do
      (setf (cffi:mem-aref ptr :unsigned-int i) pixel))))

(defun bar-draw-text (ptr width height text x y r g b)
  "Draw TEXT at (X, Y) — the top of the text box — in RGB color.
Delegates to the font module: TrueType via freetype when available,
the 8x16 bitmap font otherwise (identical legacy metrics). The
buffer is premultiplied ARGB, so the color is scaled by the
surface alpha down in the font module."
  (font-ensure-initialized)
  (font-draw-text ptr width height text x y r g b
                  :alpha (bar-surface-alpha)))

(defun bar-text-width (text)
  (font-text-width text))

;;; --- Status icons (wifi, battery, volume) ---

(defun bar-icon-width ()
  "Width reserved for a status icon, including its text gap."
  20)

(defun bar-draw-battery-icon (ptr width height x y level charging r g b)
  "A 15x9 battery: outline, tip, fill proportional to LEVEL,
bolt when CHARGING."
  (let ((body-w 13) (body-h 9))
    (loop for dx below body-w
          do (bar-set-pixel ptr width height (+ x dx) y r g b)
             (bar-set-pixel ptr width height (+ x dx) (+ y body-h -1) r g b))
    (loop for dy below body-h
          do (bar-set-pixel ptr width height x (+ y dy) r g b))
    (loop for dy from 3 to 5
          do (bar-set-pixel ptr width height (+ x body-w) (+ y dy) r g b)
             (bar-set-pixel ptr width height (+ x body-w 1) (+ y dy) r g b))
    (let ((fill-w (min (- body-w 2)
                       (floor (* (max 0 (min 100 level)) (- body-w 2))
                              100))))
      (when (plusp fill-w)
        (loop for dy from 2 below (- body-h 2)
              do (loop for dx below fill-w
                       do (bar-set-pixel ptr width height
                                         (+ x 2 dx) (+ y dy 2) r g b)))))
    (when charging
      (loop for dy from 2 below (- body-h 2)
            do (bar-set-pixel ptr width height (+ x 6) (+ y dy) r g b)))))

(defun bar-draw-volume-icon (ptr width height x y muted r g b)
  "A 13x10 speaker with arcs, or a slash when MUTED."
  (loop for dy from 3 to 6
        do (bar-set-pixel ptr width height x (+ y dy) r g b)
           (bar-set-pixel ptr width height (+ x 1) (+ y dy) r g b))
  (loop for dx from 2 to 5
        do (let ((half (1+ (- dx 1))))
             (loop for dy from (- 4 half) to (+ 3 half)
                   do (bar-set-pixel ptr width height
                                     (+ x dx) (+ y 4 dy) r g b))))
  (if muted
      (loop for i from 0 to 5
            do (bar-set-pixel ptr width height (+ x 6 i) (+ y 2 i) r g b))
      (loop for (ar ax) in '((4 7) (6 9))
            do (loop for dy from (- ar) to ar
                     do (let ((dx (round (sqrt (- (* ar ar) (* dy dy))))))
                          (bar-set-pixel ptr width height
                                        (+ x ax) (+ y 4 dy) r g b))))))

(defun bar-draw-wifi-icon (ptr width height x y r g b)
  "A 12x10 wifi glyph: dot plus three ascending arcs."
  (loop for dy from 0 to 1
        do (loop for dx from 0 to 1
                 do (bar-set-pixel ptr width height
                                   (+ x 5 dx) (+ y 8 dy) r g b)))
  (loop for ar in '(3 6 9)
        do (loop for dx from (- ar) to ar
                 do (let ((dy (round (sqrt (- (* ar ar) (* dx dx))))))
                      (bar-set-pixel ptr width height
                                     (+ x 6 dx) (- (+ y 9) dy) r g b)))))

(defun bar-draw-ethernet-icon (ptr width height x y r g b)
  "A 10x8 ethernet jack: bracket with two prongs."
  (loop for dx from 0 to 9
        do (bar-set-pixel ptr width height (+ x dx) y r g b))
  (loop for dy from 0 to 7
        do (bar-set-pixel ptr width height x (+ y dy) r g b)
           (bar-set-pixel ptr width height (+ x 9) (+ y dy) r g b))
  (loop for dy from 4 to 7
        do (bar-set-pixel ptr width height (+ x 3) (+ y dy) r g b)
           (bar-set-pixel ptr width height (+ x 6) (+ y dy) r g b)))

(defun bar-draw-display-icon (ptr width height x y r g b)
  "A 14x10 monitor: screen outline, stand, base."
  ;; screen outline: top, bottom, left, right
  (loop for dx from 0 to 13
        do (bar-set-pixel ptr width height (+ x dx) y r g b)
           (bar-set-pixel ptr width height (+ x dx) (+ y 6) r g b))
  (loop for dy from 0 to 6
        do (bar-set-pixel ptr width height x (+ y dy) r g b)
           (bar-set-pixel ptr width height (+ x 13) (+ y dy) r g b))
  ;; stand
  (loop for dy from 7 to 8
        do (bar-set-pixel ptr width height (+ x 6) (+ y dy) r g b)
           (bar-set-pixel ptr width height (+ x 7) (+ y dy) r g b))
  ;; base
  (loop for dx from 4 to 9
        do (bar-set-pixel ptr width height (+ x dx) (+ y 9) r g b)))

(defun bar-draw-bluetooth-icon (ptr width height x y r g b)
  "The bluetooth rune: a spine with two chevrons meeting at the
right — the angular B, recognizable at 10px."
  (loop for dy from 1 to 8
        do (bar-set-pixel ptr width height (+ x 4) (+ y dy) r g b))
  (loop for i from 0 to 3
        do (bar-set-pixel ptr width height (+ x 5 i) (+ y 2 i) r g b)
           (bar-set-pixel ptr width height (+ x 5 i) (+ y 5 i) r g b))
  (bar-set-pixel ptr width height (+ x 4) (+ y 1) r g b)
  (bar-set-pixel ptr width height (+ x 4) (+ y 9) r g b))

(defun bar-draw-status-icon (ptr width height x y kind flags r g b)
  "Dispatch a status icon; vertically centered in the row."
  (let* ((row-h (font-line-height))
         (icon-h 10)
         (iy (+ y (floor (- row-h icon-h) 2))))
    (case kind
      (:battery (bar-draw-battery-icon
                  ptr width height x iy (getf flags :level 50)
                  (getf flags :charging) r g b))
      (:volume (bar-draw-volume-icon
                 ptr width height x iy (getf flags :muted) r g b))
      (:wifi (bar-draw-wifi-icon ptr width height x iy r g b))
      (:display (bar-draw-display-icon ptr width height x iy r g b))
      (:ethernet (bar-draw-ethernet-icon ptr width height x iy r g b))
      (:bluetooth (bar-draw-bluetooth-icon ptr width height x iy r g b)))))

(defun bar-draw-module (ptr width height x y parts base-r base-g base-b module)
  "Draw one module's PARTS starting at X, using the base color for
parts without an explicit color. Parts may carry :gap and :pill
flags (see bar-module-parts). Records a click hitbox
for MODULE. Returns the x after the module plus gap."
  (let ((start x))
    (dolist (part parts)
      (let* ((text (first part))
             (color (second part))
             (flags (bar-part-flags part))
             (r base-r) (g base-g) (b base-b))
        (when color
          (setf (values r g b) (parse-hex-color color)))
        ;; Status icon before the text (wifi, battery, volume)
        (when (getf flags :icon)
          (bar-draw-status-icon ptr width height x y
                                (getf flags :icon) flags r g b)
          (incf x (bar-icon-width)))
        (bar-draw-text ptr width height text x y r g b)
        (let ((tw (bar-text-width text)))
          ;; A workspace cell's click region: its drawn text plus
          ;; half the gap on either side
          (when (getf flags :cell)
            (let* ((gap (or (getf flags :gap) 0))
                   (half (floor gap 2)))
              (push (list (list :workspace-cell (getf flags :cell))
                          (- x half)
                          (+ x tw (- gap half)))
                    *bar-hitboxes*)))
          ;; The active-workspace marker: a rounded accent PILL
          ;; blended behind the text (radius 4, inset).
          (when (getf flags :pill)
            (let* ((px0 (- x 5))
                   (py0 (+ y 2))
                   (pw (+ tw 10))
                   (ph (- (font-line-height) 4))
                   (radius 4))
              (loop for dy below ph
                    for py = (+ py0 dy)
                    while (< py height) do
                (loop for dx below pw
                      for pxx = (+ px0 dx)
                      while (< pxx width) do
                  ;; rounded-rect containment test (radius on the
                  ;; vertical ends; full height in the middle)
                  (let* ((cx (cond ((< dx radius) radius)
                                   ((> dx (- pw radius 1)) (- pw radius 1))
                                   (t dx)))
                         (cy (cond ((< dy radius) radius)
                                   ((> dy (- ph radius 1)) (- ph radius 1))
                                   (t dy)))
                         (in-corner (or (and (< dx radius) (< dy radius))
                                       (and (< dx radius) (> dy (- ph radius 1)))
                                       (and (> dx (- pw radius 1)) (< dy radius))
                                       (and (> dx (- pw radius 1))
                                            (> dy (- ph radius 1)))))
                         (d (sqrt (+ (expt (- cx dx) 2) (expt (- cy dy) 2)))))
                    (when (and (or (not in-corner) (<= d radius))
                               (>= px0 0))
                      (blend-pixel ptr width height pxx py
                                   r g b :alpha 70)))))))
          (incf x (+ tw (or (getf flags :gap 0) 0))))))
    (let ((end x))
      (when (and module (> end start))
        (push (list module start end) *bar-hitboxes*)))
    (+ x *bar-module-gap*)))

(defun bar-draw-segment-item (ptr width height x y module fr fg fb br bg bb)
  "Draw one module of a bar segment (text or icons); returns the x
after it."
  (cond
    ((tray-module-p module)
     (bar-draw-tray ptr width height x y br bg bb))
    ((icons-module-p module)
     (bar-draw-icons ptr width height x y module br bg bb))
    (t (bar-draw-module ptr width height x y
                         (bar-module-parts module)
                         fr fg fb module))))

(defun %bar-render (state)
  "Render the bar into the shm buffer and commit the surface. The
static layers come from the cache (see bar-static-layer); the active
underline, the modules, and the hover veil are drawn over them, into
the body of a padded surface. Hitboxes are in body coordinates."
  (let ((ptr (gethash :shm-ptr state)))
    (when (or (null ptr) (cffi:null-pointer-p ptr))
      (return-from %bar-render)))
  (let* ((ptr (gethash :shm-ptr state))
         (surface-width (gethash :width state))
         (surface-height (gethash :height state))
         (pad (gethash :pad state 0))
         (width (- surface-width (* 2 pad)))
         (height (- surface-height (* 2 pad)))
         (padding (max (config-getf '(:bar) :padding :default 6)
                       (+ (config-getf '(:bar) :corner-radius :default 10)
                          (config-getf '(:bar) :padding :default 6)))))
    (unless (and (plusp width) (plusp height))
      (return-from %bar-render))
    (let* ((active (bar-ostate-active-p))
           (static (bar-static-layer
                    state (bar-static-spec surface-width surface-height
                                           pad active)))
           (body (if (zerop pad)
                     ptr
                     (bar-body-buffer state width height))))
      (cffi:foreign-funcall "memcpy" :pointer ptr :pointer static
                            :unsigned-long (* 4 surface-width surface-height)
                            :pointer)
      (unless (zerop pad)
        (bar-copy-rows body width height static surface-width surface-height
                       height width :src-x pad :src-y pad))
      (multiple-value-bind (br bg bb) (parse-hex-color
                                       (bar-background-color active))
        (multiple-value-bind (fr fg fb) (theme-rgb :bar-foreground)
          ;; Active-screen indicator: a 2px underline strip on the bar of
          ;; the display commands target (the current output), in the
          ;; accent colour. Other displays' bars stay plain - one glance
          ;; says where MOD+N, the launcher, and new windows go. Not
          ;; drawn under (:bar :active-screen t): the lit body and its
          ;; outline mark that bar, and the strip's square ends would
          ;; overhang the rounded ends.
          (when (and (config-getf '(:bar) :active-underline :default t)
                     (not (config-getf '(:bar) :active-screen :default nil))
                     (eql *bar-render-registry-name*
                          (getf (bar-snapshot) :focused-output)))
            (multiple-value-bind (ur ug ub) (theme-rgb :bar-active-underline)
              (let ((argb (logior (ash 255 24)
                                   (ash ur 16) (ash ug 8) ub)))
                (loop for y from (- height 2) below height
                      do (loop for x below width
                               do (put-pixel-argb body width height
                                                  x y argb))))))
          (let ((y (floor (- height (font-line-height)) 2)))
            (setf *bar-hitboxes* nil)
            ;; Left segment
            (let ((x padding))
              (dolist (module (bar-segment-modules :left))
                (setf x (bar-draw-segment-item body width height x y module
                                              fr fg fb br bg bb))))
            ;; Center segment
            (let* ((modules (bar-segment-modules :center))
                   (total (bar-segment-width modules))
                   (x (floor (- width total) 2)))
              (dolist (module modules)
                (setf x (bar-draw-segment-item body width height x y module
                                              fr fg fb br bg bb))))
            ;; Right segment
            (let* ((modules (bar-segment-modules :right))
                   (total (bar-segment-width modules))
                   (x (- width padding total)))
              (dolist (module modules)
                (setf x (bar-draw-segment-item body width height x y module
                                              fr fg fb br bg bb))))
            ;; Hover: a subtle rounded accent fill under the pointer,
            ;; on the bar that holds the pointer only
            (when (and *bar-pointer-x*
                       (eq state *bar-pointer-ostate*)
                       (>= *bar-pointer-x* 0) (< *bar-pointer-x* width))
              (multiple-value-bind (ar ag ab) (theme-rgb :bar-hover)
                (dolist (hb *bar-hitboxes*)
                  (when (and (<= (second hb) *bar-pointer-x*)
                             (< *bar-pointer-x* (third hb)))
                    (blend-rounded-rect body width height
                                        (second hb) 2
                                        (- (third hb) (second hb)) (- height 4)
                                        ar ag ab :alpha 35 :radius 4))))))))
      (unless (zerop pad)
        (bar-copy-rows ptr surface-width surface-height body width height
                       height width :dst-x pad :dst-y pad)))
    ;; stamp the hovered module even when no veil was drawn, so the
    ;; tick loop re-renders when the pointer leaves the bar
    (setf *bar-hover-rendered* (bar-hover-key))
    (wl:wl-surface.attach (gethash :surface state) (gethash :wl-buffer state) 0 0)
    (wl:wl-surface.damage (gethash :surface state) 0 0
                          surface-width surface-height)
    (wl:wl-surface.commit (gethash :surface state))))

(defparameter *bar-output-registry-names* (make-hash-table)
  "wl_output proxy → its registry global number (the snapshot's
output-workspaces are keyed by the same number).")
(defparameter *bar-render-registry-name* nil
  "This bar render's wl_output registry number - matches the
snapshot's output-workspaces keys.")

(defparameter *bar-render-output* nil
  "The river output this bar render targets: workspace modules read
their display's workspace from the snapshot through it.")

;;; --- Active screen ---
;;;
;;; Under (:bar :active-screen t), with more than one output, the bar
;;; of the output holding keyboard focus takes a lit body and a wider
;;; outline, so it differs from the other bars in lightness and in
;;; shape, not in hue alone. (:bar :active-glow t) adds a glow that
;;; lights the pad under the body, and faintly its sides and top. All
;;; three follow the one test in bar-ostate-active-p.

(defun bar-active-screen-p (&optional (snapshot (bar-snapshot)))
  "True when the bar being rendered is on the output holding keyboard
focus (*bar-render-registry-name* is SNAPSHOT's :focused-output) and
SNAPSHOT lists more than one output."
  (and *bar-render-registry-name*
       (eql *bar-render-registry-name* (getf snapshot :focused-output))
       (> (length (getf snapshot :output-workspaces)) 1)))

(defun bar-ostate-active-p ()
  "True when the bar being rendered takes the active-screen treatment:
(:bar :active-screen) is on and bar-active-screen-p holds. With
(:bar :active-screen) NIL, the default, every bar is inactive."
  (and (config-getf '(:bar) :active-screen :default nil)
       (bar-active-screen-p)
       t))

(defun bar-background-color (active-p)
  "The bar background as \"#rrggbb\": the :bar-background-active
element when ACTIVE-P, otherwise :bar-background-inactive, which
follows :bar-background unless set."
  (theme-color (if active-p
                   :bar-background-active
                   :bar-background-inactive)))

;;; --- Static layers ---
;;;
;;; The bar's background, outline, and active-screen glow change only
;;; when one of these changes:
;;;   - the bar's size
;;;   - the theme
;;;   - the settings
;;;   - the active screen
;;; They are painted once into a cached buffer per ostate; a redraw
;;; copies that buffer and draws the modules over it, so a module
;;; change repaints no rounded shape.

(defun bar-glow-radius ()
  "The active-screen glow width in px: (:bar :active-glow-radius),
clamped to 4 to 12 (8 when unset or not a number), then to one less
than (:bar :margin), so the padded surface stays inside the band the
bar reserves. 0 unless both (:bar :active-screen) and (:bar
:active-glow) are on, and 0 when the margin is 1 or less. The glow is
opt-in: (:bar :active-glow) defaults to NIL."
  (if (and (config-getf '(:bar) :active-screen :default nil)
           (config-getf '(:bar) :active-glow :default nil))
      (let* ((radius (config-getf '(:bar) :active-glow-radius :default 8))
             (wanted (if (realp radius)
                         (max 4 (min 12 (round radius)))
                         8))
             (margin (config-getf '(:bar) :margin :default 8))
             (room (if (realp margin) (1- (round margin)) 0)))
        (max 0 (min wanted room)))
      0))

(defun bar-glow-pad ()
  "Px the bar surface is padded by on every side: one more than the
glow radius, so the glow has faded to nothing before the surface
edge, or 0 with the glow off. Never more than (:bar :margin) (see
bar-glow-radius). Every bar takes the same pad, so a focus change
moves no body."
  (let ((radius (bar-glow-radius)))
    (if (plusp radius) (1+ radius) 0)))

(defun bar-surface-geometry (height margin pad)
  "The layer-surface requests for a bar body HEIGHT px tall, MARGIN px
from the output's edges, on a surface padded by PAD, as (VALUES
SIDE-MARGIN SURFACE-HEIGHT EXCLUSIVE-ZONE). The margins shrink and
the exclusive zone, counted from the top margin, grows by PAD, so the
body and the reserved area stay where they are on an unpadded
surface. With PAD at most MARGIN the surface stays inside the
reserved band."
  (values (- margin pad)
          (+ height (* 2 pad))
          (+ (* 2 margin) height pad)))

(defparameter *bar-glow-strength* 0.5
  "Alpha of the active-screen glow at the bar's bottom edge, 0.0 to 1.0.
Beside and above the body the glow takes a third of it.")

(defvar *bar-static-cache-enabled* t
  "When NIL, every bar render repaints the static layers instead of
copying the cached ones. For measurement and tests.")

(defun bar-static-spec (width height pad active-p)
  "Everything the static layers of a WIDTH x HEIGHT bar surface depend
on, as a plist, with the body inset by PAD on every side. ACTIVE-P
selects the :bar-background-active body and a 1.5 px
:bar-outline-active outline. An inactive bar takes a 1 px :bar-border
outline, or none when it has no corner radius. The glow is drawn on
an active bar only when PAD is non-zero, at *bar-glow-strength*."
  (let ((radius (config-getf '(:bar) :corner-radius :default 10)))
    (list :width width :height height :pad pad :radius radius
          :alpha (bar-surface-alpha)
          :background (multiple-value-list
                       (parse-hex-color (bar-background-color active-p)))
          :outline (multiple-value-list
                    (theme-rgb (if active-p :bar-outline-active :bar-border)))
          :outline-width (if (or active-p (plusp radius))
                             (if active-p 1.5 1)
                             0)
          :glow (and active-p (plusp pad)
                     (multiple-value-list (theme-rgb :bar-outline-active)))
          :glow-radius (max 0 (1- pad))
          :glow-strength *bar-glow-strength*)))

(defun bar-glow-below (cy d height corner)
  "The BELOW argument of bar-glow-alpha, 0.0 to 1.0, for a point at row
centre CY and D px outside a body of HEIGHT with corner radius CORNER:
the sine of the point's angle under the level of the bottom corners'
centres. 1.0 straight below the bottom edge, 0.0 beside or above the
body."
  (declare (type single-float cy d height corner))
  (let ((reach (+ d corner)))
    (if (plusp reach)
        (max 0.0 (min 1.0 (/ (- cy (- height corner)) reach)))
        0.0)))

(defun bar-glow-alpha (d radius peak &optional (below 1.0))
  "Glow alpha (0.0 to 255.0) D px outside the bar body for a glow of
RADIUS px peaking at PEAK. BELOW, 0.0 to 1.0, is how far under the body
the point lies: 1.0 straight below its bottom edge, 0.0 beside or above
it, between the two round the bottom corners.
Straight below, the alpha is PEAK at the edge and falls as the square of
the distance left to RADIUS + 0.5, reaching 0.0 with no slope at the
pad's outermost row, so the fade ends without an edge. Beside and above
the body the glow takes a third of PEAK and half that reach; BELOW
blends the two. 0.0 when RADIUS is not positive."
  (declare (type single-float d radius peak below))
  (if (<= radius 0.0)
      0.0
      (let ((reach (* (+ radius 0.5) (+ 0.5 (* 0.5 below))))
            (x (max d 0.0)))
        (if (>= x reach)
            0.0
            (let ((u (- 1.0 (/ x reach))))
              (* peak (+ (/ 1.0 3.0) (* (/ 2.0 3.0) below)) u u))))))

(defun bar-glow-onto (pixel d f cy height corner radius peak glow)
  "PIXEL, a premultiplied ARGB pixel at fill coverage F, with the glow
colour GLOW, a list (R G B), added at the alpha bar-glow-alpha gives a
glow of RADIUS px peaking at PEAK, for a point at row centre CY and D
px outside a body of HEIGHT with corner radius CORNER.
A function of its own, not inlined: the per-pixel loop of
bar-paint-static runs slower with this code in its body."
  (destructuring-bind (gr gg gb) glow
    (let ((ga (min (- 255 (ldb (byte 8 24) pixel))
                   (round (* (bar-glow-alpha d radius peak
                                             (bar-glow-below cy d height corner))
                             (- 1.0 f))))))
      (if (plusp ga)
          ;; Packed add: the glow alpha is capped at 255 less the body
          ;; alpha, and no premultiplied channel exceeds its alpha, so
          ;; no channel carries into the next.
          (+ pixel (make-argb gr gg gb :alpha ga))
          pixel))))

(defun bar-paint-static (ptr spec)
  "Paint the static layers SPEC describes (see bar-static-spec) into
the buffer at PTR, writing every pixel: the body, inset by :pad, in
:background under an :outline-width px :outline, both at :alpha, and
outside the body the :glow colour falling off over :glow-radius px
from :glow-strength at the bottom edge, fainter and shorter beside and
above the body (see bar-glow-alpha).
One distance field gives the body, outline, and glow coverage, so all
three meet without a seam. Premultiplied.
Within a row a pixel depends only on its distance from the body's
edge, so the last pixel is reused while that distance repeats, which
it does along the top and bottom edges: coverage and glow work grow
with the body's height and corners, not its width.
An unpadded SPEC with no glow and an outline at most 1 px wide is the
plain bar: it is painted with paint-rounded-surface, or with bar-clear
when :radius is 0."
  (when (and (zerop (getf spec :pad))
             (null (getf spec :glow))
             (<= (getf spec :outline-width) 1))
    (destructuring-bind (br bg bb) (getf spec :background)
      (if (plusp (getf spec :radius))
          (destructuring-bind (orr og ob) (getf spec :outline)
            ;; paint-rounded-surface writes only the body: the corners
            ;; outside it would keep whatever the buffer held
            (loop for i below (* (getf spec :width) (getf spec :height))
                  do (setf (cffi:mem-aref ptr :uint32 i) 0))
            (paint-rounded-surface ptr (getf spec :width) (getf spec :height)
                                   br bg bb
                                   :alpha (getf spec :alpha)
                                   :radius (getf spec :radius)
                                   :border-r orr :border-g og :border-b ob))
          (bar-clear ptr (getf spec :width) (getf spec :height) br bg bb)))
    (return-from bar-paint-static))
  (destructuring-bind
      (&key width height pad radius alpha background outline outline-width glow
         glow-radius glow-strength &allow-other-keys)
      spec
    (destructuring-bind (br bg bb) background
      (destructuring-bind (orr og ob) outline
        (let* ((bw (float (- width (* 2 pad)) 1.0))
               (bh (float (- height (* 2 pad)) 1.0))
               (rad (float radius 1.0))
               (corner (max 0.0 (min rad (* 0.5 bw) (* 0.5 bh))))
               (ow (float outline-width 1.0))
               (fpad (float pad 1.0))
               (grad (float glow-radius 1.0))
               (peak (* 255.0 (float (or glow-strength *bar-glow-strength*) 1.0)))
               (body (rounded-surface-pixel 255 0 br bg bb orr og ob alpha))
               (edge (rounded-surface-pixel 255 255 br bg bb orr og ob alpha))
               (last-d nil)
               (last-pixel 0))
          (dotimes (y height)
            (let ((cy (- (+ (float y 1.0) 0.5) fpad)))
              ;; the glow also depends on the row, so no pixel carries
              ;; over from the row above
              (setf last-d nil)
              (dotimes (x width)
                (let ((d (rounded-rect-distance (- (+ (float x 1.0) 0.5) fpad)
                                                cy bw bh rad)))
                  (unless (eql d last-d)
                    (let* ((f (edge-coverage d))
                           (fi (round (* 255 f)))
                           (si (if (plusp ow)
                                   (round (* 255 (- f (edge-coverage (+ d ow)))))
                                   0))
                           (pixel (cond ((zerop fi) 0)
                                        ((and (= fi 255) (zerop si)) body)
                                        ((and (= fi 255) (= si 255)) edge)
                                        (t (rounded-surface-pixel fi si br bg bb
                                                                  orr og ob alpha)))))
                      (when (and glow (< fi 255))
                        (setf pixel (bar-glow-onto pixel d f cy bh corner
                                                   grad peak glow)))
                      (setf last-d d
                            last-pixel pixel)))
                  (put-pixel-argb ptr width height x y last-pixel))))))))))

(defun bar-free-static (state)
  "Release STATE's cached static layers and module scratch buffer."
  (dolist (key '(:static-ptr :body-ptr))
    (let ((ptr (gethash key state)))
      (when (and ptr (not (cffi:null-pointer-p ptr)))
        (cffi:foreign-free ptr))
      (remhash key state)))
  (dolist (key '(:static-spec :static-size :body-size))
    (remhash key state)))

(defun bar-static-layer (state spec)
  "The buffer holding STATE's static layers as SPEC describes them,
repainted only when SPEC differs from the one it was painted for, or
on every call while *bar-static-cache-enabled* is NIL."
  (let ((ptr (gethash :static-ptr state))
        (size (* (getf spec :width) (getf spec :height))))
    (unless (and ptr
                 *bar-static-cache-enabled*
                 (equal spec (gethash :static-spec state)))
      (unless (and ptr (eql size (gethash :static-size state)))
        (bar-free-static state)
        (setf ptr (cffi:foreign-alloc :uint32 :count (max 1 size)
                                              :initial-element 0)
              (gethash :static-ptr state) ptr
              (gethash :static-size state) size))
      (bar-paint-static ptr spec)
      (setf (gethash :static-spec state) spec))
    ptr))

(defun bar-body-buffer (state width height)
  "STATE's WIDTH x HEIGHT scratch buffer for drawing the modules of a
padded bar, allocated on first use and when the size changes."
  (let ((ptr (gethash :body-ptr state))
        (size (* width height)))
    (unless (and ptr (eql size (gethash :body-size state)))
      (when ptr (cffi:foreign-free ptr))
      (setf ptr (cffi:foreign-alloc :uint32 :count (max 1 size))
            (gethash :body-ptr state) ptr
            (gethash :body-size state) size))
    ptr))

(defun bar-copy-rows (dst dst-width dst-height src src-width src-height
                      rows width &key (dst-x 0) (dst-y 0) (src-x 0) (src-y 0))
  "Copy ROWS rows of WIDTH pixels from (SRC-X SRC-Y) of the SRC-WIDTH x
SRC-HEIGHT buffer SRC to (DST-X DST-Y) of the DST-WIDTH x DST-HEIGHT
buffer DST. Signals an error when a row starts outside either buffer
or runs past its right edge."
  (assert (and (<= (+ dst-x width) dst-width) (<= (+ src-x width) src-width)))
  (dotimes (row rows)
    (let ((to (surface-index dst-width dst-height dst-x (+ dst-y row)))
          (from (surface-index src-width src-height src-x (+ src-y row))))
      (assert (and to from))
      (cffi:foreign-funcall "memcpy"
                            :pointer (cffi:inc-pointer dst (* 4 to))
                            :pointer (cffi:inc-pointer src (* 4 from))
                            :unsigned-long (* 4 width)
                            :pointer))))

(defvar *bar-render-lock* (bt:make-lock "bar-render")
  "Serializes bar rendering. Two threads call bar-render: the main
tick loop and the dbus-thread redraws (tray registrations).
Concurrent renders on one shm buffer were always a latent race —
visual glitches and double commits — that the font engine turned
fatal (a freetype face corrupts under concurrent FT_Load_Char, see
font.lisp's *font-lock*).")

(defun bar-render (ostate)
  "Render ONE output's bar into its own buffer; its hitboxes land
in the ostate (dynamically collected — the draw code keeps pushing
to *bar-hitboxes*)."
  (bt:with-lock-held (*bar-render-lock*)
    (let ((*bar-hitboxes* nil)
          (*bar-render-output* (gethash :output ostate))
          (*bar-render-registry-name* (gethash :registry-name ostate)))
      (%bar-render ostate)
      (setf (gethash :hitboxes ostate) *bar-hitboxes*))))

(defun bar-render-all ()
  "Render every open output's bar: same content, each surface its
own buffer and its own hitboxes (segment x-offsets differ per
output width)."
  (dolist (ostate (loop for o being the hash-values of *bar-output-states*
                        collect o))
    (when (gethash :mapped ostate)
      (bar-render ostate))))

(defun bar-any-mapped-p ()
  "Whether any output's bar is mapped."
  (loop for o being the hash-values of *bar-output-states*
        thereis (gethash :mapped o)))

;;; --- Shm buffer management ---

(defun bar-destroy-shm (state)
  "Release the bar's shared memory resources and its cached static
layers."
  (bar-free-static state)
  (when (gethash :wl-buffer state)
    (wl:wl-buffer.destroy (gethash :wl-buffer state)))
  (when (gethash :wl-pool state)
    (wl:wl-shm-pool.destroy (gethash :wl-pool state)))
  (when (and (gethash :shm-ptr state)
             (not (cffi:null-pointer-p (gethash :shm-ptr state))))
    (cffi:foreign-funcall "munmap"
      :pointer (gethash :shm-ptr state)
      :unsigned-long (gethash :shm-size state)
      :int)
    (cffi:foreign-funcall "close" :int (gethash :shm-fd state) :int))
  (setf (gethash :wl-buffer state) nil
        (gethash :wl-pool state) nil
        (gethash :shm-ptr state) nil
        (gethash :shm-fd state) nil
        (gethash :shm-size state) 0))

(defun bar-ensure-shm (state)
  "Create the shm buffer for STATE's current :width and :height,
releasing any buffer STATE already holds first (see bar-destroy-shm).
Return T, or NIL when the shm file or mapping cannot be created."
  (bar-destroy-shm state)
  (let* ((width (gethash :width state))
         (height (gethash :height state))
         (size (* width height 4))
         (filename (format nil "rhizome-bar-~A-~A"
                           (get-universal-time) (random 100000)))
         (path (concatenate 'string "/dev/shm/" filename))
         (fd (cffi:foreign-funcall "open"
               :string path
               :int (logior 2 64)             ; O_RDWR | O_CREAT
               :int 384                        ; 0600
               :int)))
    (when (< fd 0)
      (format t "~&; Rhizome: bar: failed to create shm file~%")
      (return-from bar-ensure-shm nil))
    (cffi:foreign-funcall "unlink" :string path :int)
    (cffi:foreign-funcall "ftruncate" :int fd :long size :int)
    (let ((ptr (cffi:foreign-funcall "mmap"
                  :pointer (cffi:null-pointer)
                  :unsigned-long size
                  :int 3                       ; PROT_READ | PROT_WRITE
                  :int 1                       ; MAP_SHARED
                  :int fd
                  :long 0
                  :pointer)))
      (when (cffi:null-pointer-p ptr)
        (cffi:foreign-funcall "close" :int fd :int)
        (return-from bar-ensure-shm nil))
      (setf (gethash :shm-fd state) fd
            (gethash :shm-ptr state) ptr
            (gethash :shm-size state) size)
      (setf (gethash :wl-pool state)
            (wl:wl-shm.create-pool (gethash :shm state) fd size))
      (setf (gethash :wl-buffer state)
            (wl:wl-shm-pool.create-buffer
              (gethash :wl-pool state) 0 width height (* width 4)
              :argb8888))                    ; premultiplied alpha
      t)))

;;; --- Connection lifecycle ---

(defun bar-bind-global (state registry name interface version)
  "Bind a registry global for the bar."
  (let ((iface-class (wl:find-interface-named interface)))
    (when iface-class
      (cond
        ((string= interface "wl_compositor")
         ;; Cap at version 5, mirroring the WM's bind: wl_surface v6
         ;; added preferred_buffer_scale/transform events our wayflan
         ;; bindings cannot demarshal — one such event desyncs the
         ;; bar's whole event stream ("Malformed Wayland message",
         ;; destroyed proxies, a dead bar). This was the WM-side fix
         ;; (wm-protocol.lisp) that the bar's own connection never
         ;; got.
         (let ((v (min version 5)))
           (setf (gethash :compositor state)
                 (wl:wl-registry.bind registry name iface-class v))))
        ((string= interface "wl_shm")
         (setf (gethash :shm state)
               (wl:wl-registry.bind registry name iface-class version)))
        ((string= interface "zwlr_layer_shell_v1")
         (setf (gethash :layer-shell state)
               (wl:wl-registry.bind registry name iface-class version)))

        ((string= interface "wl_output")
         ;; per-output bars: bind EVERY output (hotplug arrivals
         ;; come through here too — the registry hook keeps firing).
         ;; Store (proxy . registry-name): the snapshot's
         ;; output-workspaces are keyed by the SAME registry number
         (let ((output (wl:wl-registry.bind registry name iface-class
                                            version)))
           (pushnew output (gethash :outputs state))
           ;; track the registry name for per-output workspace lookup
           (setf (gethash output *bar-output-registry-names*) name)
           ))
        ((and (string= interface "wl_seat")
              (null (gethash :seat state)))
         (setf (gethash :seat state)
               (wl:wl-registry.bind registry name iface-class
                                    (min version 5))))))))

(defun bar-set-input-region (ostate)
  "Limit the pointer input of OSTATE's surface to the bar body: the
:width x :height surface less :pad on every side, so pointer input
over the padding passes to the surface below. Takes effect on the
surface's next commit."
  (let* ((pad (gethash :pad ostate 0))
         (region (wl:wl-compositor.create-region
                  (gethash :compositor ostate))))
    (wl:wl-region.add region pad pad
                      (- (gethash :width ostate) (* 2 pad))
                      (- (gethash :height ostate) (* 2 pad)))
    (wl:wl-surface.set-input-region (gethash :surface ostate) region)
    (wl:wl-region.destroy region)))

(defun bar-layer-surface-handler (state layer-surface event-name args)
  "Handle events on the bar's layer surface."
  (case event-name
    (:configure
     (destructuring-bind (serial width height) args
       (let ((w (if (plusp width) width 0))
             (h (+ (config-getf '(:bar) :height :default 28)
                   (* 2 (gethash :pad state 0)))))
         (setf (gethash :width state) w
               (gethash :height state) h)
         (rwm:zwlr-layer-surface-v1.ack-configure layer-surface serial)
         (when (plusp w)
           (bar-ensure-shm state)
           (bar-set-input-region state)
           (bar-render state)
           (setf (gethash :mapped state) t)))))
    (:closed
     ;; River closed this output's layer surface (the output went
     ;; away, or the surface was killed). Drop THIS output's bar;
     ;; the process only dies when no bars remain — the WM's
     ;; supervisor restarts us within 15s if it comes to that.
     (format t "~&; Rhizome: bar: layer surface closed by compositor~%")
     (bar-close-surface state)
     (when (zerop (hash-table-count *bar-output-states*))
       (setf *bar-running* nil)))))

;;; --- Change detection ---
;;;
;;; The bar polls for state changes (WM snapshot file, clock, cached
;;; module values) at the configured :interval and only re-renders the
;;; buffer when something actually changed, so a fast poll is cheap.

(defparameter *bar-last-content* nil
  "Printed representation of the last rendered content.")

(defun bar-content-changed-p ()
  "Whether any configured module's rendered parts changed since the
last commit. Re-renders are skipped when nothing changed."
  (let* ((modules (append (bar-segment-modules :left)
                           (bar-segment-modules :center)
                           (bar-segment-modules :right)))
         (snapshot (bar-snapshot))
         ;; workspace state in the signature EXPLICITLY: the parts-
         ;; based signature alone can miss pill transitions; the
         ;; snapshot's workspace fields are the authoritative state
         (ws-sig (format nil "ws=~A focused-out=~A outs=~A~%"
                        (getf snapshot :workspace)
                        (getf snapshot :focused-output)
                        (getf snapshot :output-workspaces)))
         (sig (with-output-to-string (s)
                (princ ws-sig s)
                (dolist (module modules)
                  (princ module s)
                  (princ " = " s)
                  (prin1 (bar-module-parts module) s)
                  (terpri s)))))
    (unless (equal sig *bar-last-content*)
      (setf *bar-last-content* sig)
      t)))

;;; --- Pointer handling (clickable modules) ---

(defun bar-hover-module-now ()
  "The module under the pointer (or '%none), from the CURRENT
hitboxes and pointer position."
  (or (and *bar-pointer-x*
            (let ((*bar-hitboxes* (bar-pointer-hitboxes)))
              (bar-module-at *bar-pointer-x*)))
      '%none))

(defun bar-hover-key ()
  "What the hover veil depends on: a list of the bar state holding the
pointer and the module under the pointer."
  (list *bar-pointer-ostate* (bar-hover-module-now)))

(defun bar-hover-moved-p ()
  "True when the hover has changed since the last render: another bar
holds the pointer, or another module is under it. Moving between two
bars over modules of the same name counts as a change."
  (not (equal (bar-hover-key) *bar-hover-rendered*)))

(defun bar-module-at (x)
  "The module whose rendered area contains X, or NIL."
  (let ((hit (find-if (lambda (hb)
                        (and (<= (second hb) x)
                             (< x (third hb))))
                      (bar-pointer-hitboxes))))
    (when hit (first hit))))

(defun bar-run-command (command)
  "Run a shell COMMAND asynchronously."
  (handler-case
      (progn
        (format t "~&; Rhizome: bar: running command: ~A~%" command)
        (launch-user-program (list "bash" "-c" command)))
    (error (e)
      (format t "~&; Rhizome: bar: command failed: ~A~%" e))))

(defun bar-module-action (module key)
  "The configured shell command for MODULE's action KEY
(:on-click, :on-scroll-up, :on-scroll-down), if any. Icons-module
entries carry their actions inline."
  (cond (;; an icons entry: (:icon "name" :on-click "command" ...)
         (and (listp module) (getf module :icon))
         (getf module key))
        (t (config-getf (list :modules module) key :default nil))))

(defun bar-handle-click (x)
  "Handle a left click at X: run the module's :on-click command."
  ;; the STORED per-output hitboxes (the pointer's output), never
  ;; the dynamic *bar-hitboxes* — that binding exists only inside
  ;; a render and is empty at click time, so every left click
  ;; missed (the right-click path already did this correctly)
  (let* ((boxes (bar-pointer-hitboxes))
         (hit (find-if (lambda (hb)
                         (and (<= (second hb) x)
                              (< x (third hb))))

                       boxes))
         (module (first hit))
         (cell (find-if (lambda (hb)
                          (and (consp (first hb))
                               (eq (first (first hb)) :workspace-cell)
                               (<= (second hb) x)
                               (< x (third hb))))
                        boxes)))
    (when (or module cell)
      (cond
        ;; Workspace cell: switch to it on this bar's screen via IPC
        (cell
         (destructuring-bind (number connector) (second (first cell))
           (format t "~&; Rhizome: bar: click workspace ~A~%" number)
           (bar-run-command
             (format nil "rhizome-cmd switch-workspace ~A~@[ ~A~]"
                     number connector))))
        ;; Tray item: Activate / SecondaryActivate on the item
        ((and (listp module) (getf module :name))
         (format t "~&; Rhizome: bar: tray click ~A~%" (getf module :name))
         (tray-click module))
        ;; The workspaces module outside any cell does nothing
        ((eq module :workspaces))
        (t
         (format t "~&; Rhizome: bar: click on ~A~%" module)
         (let ((command (bar-module-action module :on-click)))
           (when command
             (bar-run-command command))))))))

(defun bar-handle-right-click (x)
  "Handle a right click at X: a tray item opens its dbusmenu via
the WM's prompt machinery (IPC round-trip: the menu data lives
here, the prompt surfaces live there)."
  (let* ((hit (find-if (lambda (hb)
                         (and (<= (second hb) x)
                              (< x (third hb))))
                       (bar-pointer-hitboxes)))
         (module (first hit)))
    (when (and (listp module) (getf module :name) (getf module :menu))
      (format t "~&; Rhizome: bar: tray menu ~A~%" (getf module :name))
      ;; the Menu property is (o . "/path") — an object-path variant
      (let ((menu-path (if (consp (getf module :menu))
                           (cdr (getf module :menu))
                           (getf module :menu))))
        ;; The click position rides along: the WM's pointer menu
        ;; opens right here (x = click, y = below the bar strip)
        (bar-run-command
          (format nil
                  "rhizome-cmd \"(rhizome:tray-show-menu \\\"~A\\\" \\\"~A\\\" ~D ~D)\""
                  (getf module :name) menu-path
                  (round x)
                  (round (config-getf '(:bar) :height :default 28))))))))

(defun bar-handle-scroll (amount)
  "Handle a vertical scroll gesture over a module."
  (let* ((module (and *bar-pointer-x* (bar-module-at *bar-pointer-x*)))
         (key (if (plusp amount) :on-scroll-up :on-scroll-down))
         (command (and module (bar-module-action module key))))
    (cond
      ;; Tray item: Scroll(delta, vertical) on the item
      ((and (listp module) (getf module :name))
       (tray-scroll module (if (plusp amount) 1 -1)))
      (command
       (bar-run-command command)))))

(defun bar-body-x (ostate x)
  "Surface x X on OSTATE's bar as a body x, the coordinate the
hitboxes use: rounded, less the surface padding."
  (- (round x) (if ostate (gethash :pad ostate 0) 0)))

(defun bar-pointer-event (event-name args)
  "Handle wl_pointer events on the bar surface."
  (handler-case
      (case event-name
        (:enter
         ;; wayflan's arity here has varied by event (the serial may
         ;; ride along); take the LAST three args: surface x y
         (let* ((a (last args 3))
                (surface (first a))
                (x (second a)))
           (setf *bar-pointer-ostate*
                   (gethash surface *bar-surface-states*)
                 *bar-pointer-x* (and x (bar-body-x *bar-pointer-ostate* x)))))
        (:leave
         (destructuring-bind (surface) args
           (declare (ignore surface))
           (setf *bar-pointer-ostate* nil
                 *bar-pointer-x* nil)))
        (:motion
         (destructuring-bind (time x y) args
           (declare (ignore time y))
           (setf *bar-pointer-x* (bar-body-x *bar-pointer-ostate* x))))
        (:button
         (destructuring-bind (serial time button state) args
           (declare (ignore serial time))
           ;; 272 = BTN_LEFT, 273 = BTN_RIGHT
           ;; TEMPORARY click diagnosis: log every press
          (when (eq state :pressed)
             (let ((x *bar-pointer-x*))
               (when x
                 (cond
                   ((= button 272) (bar-handle-click x))
                   ((= button 273) (bar-handle-right-click x))))))))
        (:axis
         (destructuring-bind (time axis value) args
           (declare (ignore time))
           (when (eq axis :vertical-scroll)
             (incf *bar-axis-accumulator* value))))
        (:axis-stop
         ;; Gesture ended: act on the accumulated scroll if it was
         ;; significant, then reset.
         (let ((amount *bar-axis-accumulator*))
           (setf *bar-axis-accumulator* 0)
           (when (>= (abs amount) 10)
             (bar-handle-scroll amount))))
        (t nil))
    (error (e)
      (declare (ignore e))
      nil)))

(defun bar-setup-pointer (state)
  "Set up a wl_pointer on the bar's seat for clickable modules."
  (let ((seat (gethash :seat state)))
    (when seat
      (push (lambda (event-name &rest args)
              (when (eq event-name :capabilities)
                (destructuring-bind (caps) args
                  (when (and (member :pointer caps)
                             (null (gethash :pointer state)))
                    (let ((pointer (wl:wl-seat.get-pointer seat)))
                      (setf (gethash :pointer state) pointer)
                      (push (lambda (event-name &rest args)
                              (bar-pointer-event event-name args))
                            (wl:wl-proxy-hooks pointer)))))))
            (wl:wl-proxy-hooks seat)))))

(defun bar-open-surface (state output)
  "Create the bar's layer surface on OUTPUT, anchored to the top. The
bar body sits (:bar :margin) px from the output's top, left, and right
edges. The surface is the body padded by bar-glow-pad on every side,
with the margins and exclusive zone of bar-surface-geometry; unpadded,
those are the margin and twice the margin plus the height. The
compositor's configure event maps it. Per output: its own state hash
(surface, shm buffer, hitboxes), registered in *bar-output-states* and
*bar-surface-states*."
  (let* ((ostate (make-hash-table))
         (surface (wl:wl-compositor.create-surface
                    (gethash :compositor state)))
         (layer-surface
           (rwm:zwlr-layer-shell-v1.get-layer-surface
             (gethash :layer-shell state) surface
             output :top "rhizome-bar"))
         (margin (config-getf '(:bar) :margin :default 8))
         (height (config-getf '(:bar) :height :default 28))
         (pad (bar-glow-pad)))
    (setf (gethash :output ostate) output
          (gethash :registry-name ostate)
          (gethash output *bar-output-registry-names*)
          (gethash :shm ostate) (gethash :shm state)
          (gethash :compositor ostate) (gethash :compositor state)
          (gethash :pad ostate) pad
          (gethash :height ostate) (+ height (* 2 pad))
          (gethash :surface ostate) surface
          (gethash :layer-surface ostate) layer-surface)
    (setf (gethash output *bar-output-states*) ostate
          (gethash surface *bar-surface-states*) ostate)
    (push (lambda (event-name &rest args)
            (bar-layer-surface-handler ostate layer-surface
                                       event-name args))
          (wl:wl-proxy-hooks layer-surface))
    (rwm:zwlr-layer-surface-v1.set-anchor layer-surface '(:top :left :right))
    (multiple-value-bind (side surface-height zone)
        (bar-surface-geometry height margin pad)
      (rwm:zwlr-layer-surface-v1.set-margin layer-surface side side 0 side)
      (rwm:zwlr-layer-surface-v1.set-exclusive-zone layer-surface zone)
      (rwm:zwlr-layer-surface-v1.set-keyboard-interactivity layer-surface :none)
      (rwm:zwlr-layer-surface-v1.set-size layer-surface 0 surface-height))
    (wl:wl-surface.commit surface)
    ostate))

(defun bar-close-surface (ostate)
  "Destroy one output's bar: layer surface, wl_surface and shm
buffer. River drops that output's exclusive zone with the surface."
  (when (gethash :layer-surface ostate)
    (rwm:zwlr-layer-surface-v1.destroy (gethash :layer-surface ostate)))
  (when (gethash :surface ostate)
    (wl:wl-surface.destroy (gethash :surface ostate)))
  (bar-destroy-shm ostate)
  (when (eq *bar-pointer-ostate* ostate)
    (setf *bar-pointer-ostate* nil *bar-pointer-x* nil))
  (remhash (gethash :output ostate) *bar-output-states*)
  (remhash (gethash :surface ostate) *bar-surface-states*)
  (setf *bar-last-content* nil))

(defun bar-sync-visibility (state)
  "Open or close the bar's surfaces to match :bar-hidden in the WM
snapshot: a bar on EVERY bound output, or none."
  (let ((hidden (getf (bar-snapshot) :bar-hidden))
        (outputs (gethash :outputs state)))
    (cond (hidden
           (dolist (ostate (loop for o being the hash-values
                                    of *bar-output-states*
                                  collect o))
             (bar-close-surface ostate)))
          (t
           (dolist (output outputs)
             (unless (gethash output *bar-output-states*)
               (bar-open-surface state output)))))))

(defun bar-run-loop (state)
  "Open the bar's Wayland connection and drive its tick loop. Each
tick opens or closes the bar's surface to follow the WM snapshot."
  (flet ((safe-roundtrip (display)
           ;; Wayflan raises on events it cannot decode (e.g. wl_shm
           ;; advertises non-standard fourcc formats); skip and carry on.
           (handler-case
               (wl:wl-display-roundtrip display)
             (error (e)
               (format t "~&; Rhizome: bar: ignored event error: ~A~%" e))))
         (safe-dispatch (display)
           (handler-case
               (wl:wl-display-dispatch-event display)
             (error (e)
               (format t "~&; Rhizome: bar: ignored event error: ~A~%" e)))))
    (handler-case
        (wl:with-open-display (display)
          (setf (gethash :display state) display)
          (setf (gethash :height state) (config-getf '(:bar) :height :default 28))
          (let ((registry (wl:wl-display.get-registry display)))
            (push (lambda (event-name &rest args)
                    (when (eq event-name :global)
                      (destructuring-bind (name interface version) args
                        (bar-bind-global state registry name interface version))))
                  (wl:wl-proxy-hooks registry))
            (safe-roundtrip display)
            (unless (and (gethash :compositor state)
                         (gethash :shm state)
                         (gethash :layer-shell state))
              (format t "~&; Rhizome: bar: missing compositor/shm/layer-shell globals~%")
              (return-from bar-run-loop))
            ;; Pointer input for clickable modules
            (bar-setup-pointer state)
            (bar-sync-visibility state)
            (loop for i below 100
                  until (or (bar-any-mapped-p)
                            (null (gethash :outputs state))
                            (not *bar-running*))
                  do (safe-roundtrip display)
                     (sleep 0.05))
            (loop while *bar-running*
                  do (bar-sync-visibility state)
                     (let ((tray-was *tray-changed*))
                       (tray-drain)
                       (when (/= tray-was *tray-changed*)
                         ;; new/removed items: invalidate content
                         (setf *bar-last-content* nil)))
                     (when (and (bar-any-mapped-p)
                                (or (bar-content-changed-p)
                                    (/= *tray-render-stamp*
                                        *tray-changed*)
                                    (bar-hover-moved-p)))
                       (setf *tray-render-stamp* *tray-changed*)
                       (let ((t0 (get-internal-real-time)))
                         (bar-render-all)
                         ;; internal-time units -> milliseconds: DIVIDE by
                         ;; units-per-ms, never multiply (the inverted
                         ;; conversion printed numbers 1e9x too large)
                         (format t "~&; Rhizome [bar-lag]: render took ~D ms~%"
                                 (round (/ (- (get-internal-real-time) t0)
                                           (/ internal-time-units-per-second 1000))))))
                     (loop while (and *bar-running*
                                      (wl:wl-display-listen display))
                           do (safe-dispatch display))
                     (when (display-connection-lost-p display)
                       (format t "~&; Rhizome: bar: compositor connection lost~%")
                       (return))
                     (sleep (config-getf '(:bar) :interval :default 0.15)))
            (dolist (ostate (loop for o being the hash-values
                                     of *bar-output-states* collect o))
              (bar-close-surface ostate))))
      (error (e)
        (format t "~&; Rhizome: bar thread error: ~A~%" e)))))

(defparameter *bar-process-mode* nil
  "T in the bar process itself (set by run-bar BEFORE anything else).
Guards all bar process spawning: the bar loads the user config at
startup, and any (rhizome:configure ...) in it must never reach
bar-apply-config — the bar applying config used to spawn another bar,
which loaded the config and spawned another: exponential bars on
screen. Only the WM process ever manages bar processes.")

(defun run-bar ()
  "Entry point for the standalone bar process. Records the build this
process loaded (see record-bar-build), loads the user config, then runs
the bar's connection loop on this process's main thread, and deletes
the build file when the loop ends or unwinds. Runs in
*bar-process-mode*: this process never spawns or stops bars, no matter
what the user config asks for."
  (setf *bar-process-mode* t)
  (setf *bar-running* t)
  ;; the WM's environment, so the WM's directories; only the WM moves
  ;; files
  (resolve-base-directories)
  (record-bar-build)
  (unwind-protect
       (progn
         (load-user-config)
         (font-ensure-initialized)
         ;; The tray lives here: this process owns the
         ;; StatusNotifierWatcher bus name, serves registrations, and
         ;; renders the items.
         (handler-case (tray-start)
           (error (e)
             (format t "~&; Rhizome: tray: startup failed: ~A~%" e)))
         (let ((state (make-hash-table)))
           (setf *bar-state* state)
           (bar-run-loop state)
           (setf *bar-state* nil)
           (format t "~&; Rhizome: bar loop ended~%")))
    (forget-bar-build)))

;;; --- Process lifecycle (the bar runs as its own process) ---

(defvar *bar-process* nil
  "The running bar process, a uiop:process object. DEFVAR: reloading
  bar.lisp must not orphan a running bar (bar-reserved-height no
  longer depends on this, but toggle-bar still uses it).")

(defvar *bar-start-lock* (bt:make-lock "bar-start")
  "Serializes start-bar's alive check and launch: the supervisor
thread and the main thread both call it.")

(defvar *bar-starting* nil
  "True while start-bar is launching a bar process.")

(defvar *bar-launched-settings* nil
  "The :bar settings, without :enabled, of the last bar launch.")

(defun fnv1a-64-octets (octets hash)
  "Fold OCTETS into the 64-bit FNV-1a HASH and return the new hash."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type (unsigned-byte 64) hash)
           (optimize speed))
  (loop for octet of-type (unsigned-byte 8) across octets
        do (setf hash (logand (* (logxor hash octet) #x100000001b3)
                              #xffffffffffffffff)))
  hash)

(defun read-file-octets (path)
  "The contents of the file at PATH as an octet vector."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun rhizome-source-files ()
  "Pathnames of the rhizome system definition and its Lisp source
files, in component order. NIL when ASDF cannot find the system."
  (let ((system (asdf:find-system "rhizome" nil)))
    (when system
      (cons (asdf:system-source-file system)
            (loop for component in (asdf:component-children system)
                  when (typep component 'asdf:cl-source-file)
                    collect (asdf:component-pathname component))))))

(defun rhizome-build-identity ()
  "A 16-digit lowercase hexadecimal FNV-1a hash over the rhizome system
definition and Lisp source files, or \"unknown\" when none of them can
be read. Each file contributes its length, then its contents, so any
change to a file, or bytes moved between files, changes the result."
  (let ((hash #xcbf29ce484222325)
        (files-read 0))
    (dolist (path (ignore-errors (rhizome-source-files)))
      (let ((octets (handler-case (read-file-octets path)
                      (error () nil))))
        (when octets
          (incf files-read)
          (setf hash (fnv1a-64-octets
                      (map '(simple-array (unsigned-byte 8) (*))
                           #'char-code
                           (format nil "~D:" (length octets)))
                      hash)
                hash (fnv1a-64-octets octets hash)))))
    (if (plusp files-read)
        (format nil "~(~16,'0x~)" hash)
        "unknown")))

(defparameter *rhizome-build* (rhizome-build-identity)
  "Identity of the rhizome build this image loaded, from
rhizome-build-identity at load time. A bar process records it in its
build file (see record-bar-build); start-bar adopts a surviving bar
only when the bar's recorded build equals it, and never when it is
\"unknown\".")

(defun read-environ-file (path)
  "The NAME=VALUE entries of the NUL-separated environment file at PATH,
decoded as UTF-8 with each byte that is not UTF-8 read as #\\?. NIL
when the file cannot be read."
  (let ((env (ignore-errors
               (uiop:read-file-string path
                                      :external-format
                                      '(:utf-8 :replacement #\?)))))
    (when env
      (remove "" (uiop:split-string env :separator (list (code-char 0)))
              :test #'string=))))

(defun bar-process-environ (pid)
  "The environment of process PID as a list of NAME=VALUE strings,
from /proc/PID/environ (see read-environ-file). NIL when that file
cannot be read."
  (read-environ-file (format nil "/proc/~A/environ" pid)))

(defun bar-build-path (pid)
  "Native namestring of the file where bar process PID records its
build: $XDG_RUNTIME_DIR/rhizome-bar-PID.build, or
/tmp/rhizome-bar-UID-PID.build when XDG_RUNTIME_DIR is unset or empty,
the same fallback as ipc-socket-path."
  (let ((runtime (uiop:getenv "XDG_RUNTIME_DIR")))
    (if (plusp (length runtime))
        (format nil "~A/rhizome-bar-~D.build"
                (string-right-trim "/" runtime) pid)
        (format nil "/tmp/rhizome-bar-~D-~D.build"
                (cffi:foreign-funcall "getuid" :int) pid))))

(defun record-bar-build (&optional (pid (cffi:foreign-funcall "getpid" :int)))
  "Write *rhizome-build* to the bar build file of PID, this process by
default (see bar-build-path), mode 0600, through a temporary file
renamed over it. Return the path, or NIL when the write fails; a
failure is logged."
  (let ((path (bar-build-path pid)))
    (handler-case
        (let ((tmp (concatenate 'string path ".tmp")))
          (with-open-file (s (uiop:parse-native-namestring tmp)
                             :direction :output
                             :if-exists :supersede
                             :external-format :utf-8)
            (cffi:foreign-funcall "chmod" :string tmp
                                          :unsigned-int #o600 :int)
            (write-string *rhizome-build* s))
          (unless (zerop (cffi:foreign-funcall "rename" :string tmp
                                                        :string path :int))
            (error "cannot rename ~A to ~A" tmp path))
          path)
      (error (e)
        (format t "~&; Rhizome: bar build file not written: ~A~%" e)
        nil))))

(defun forget-bar-build (&optional (pid (cffi:foreign-funcall "getpid" :int)))
  "Delete the bar build file of PID, this process by default, if there
is one. No-op when PID is NIL."
  (when pid
    (handler-case (delete-file (uiop:parse-native-namestring
                                (bar-build-path pid)))
      (file-error () nil))))

(defun bar-process-build (pid)
  "The build bar process PID recorded in its build file (see
bar-build-path), or NIL when the file is absent, empty, or cannot be
read."
  (let* ((path (bar-build-path pid))
         (text (and path
                    (handler-case
                        (uiop:read-file-string
                         (uiop:parse-native-namestring path))
                      (error () nil))))
         (build (and text
                     (string-trim '(#\Space #\Tab #\Newline #\Return)
                                  text))))
    (and (plusp (length build)) build)))

(defun kill-bar-pid (pid)
  "Send SIGTERM to process PID with kill(1). Errors are ignored."
  (ignore-errors
    (uiop:run-program (list "kill" (princ-to-string pid))
                      :ignore-error-status t)))

(defun stop-bar-pid (pid)
  "Send SIGTERM to bar process PID (see kill-bar-pid) and delete PID's
build file (see forget-bar-build), which a bar killed before its own
cleanup runs leaves behind."
  (kill-bar-pid pid)
  (forget-bar-build pid))

(defun bar-alive-p ()
  "Whether a bar process is running or being launched — our own
child, or one adopted from a previous WM."
  (or *bar-starting*
      (and *bar-process*
           (uiop:process-alive-p *bar-process*))
      (and *adopted-bar-pid*
           (external-pid-alive-p *adopted-bar-pid*))))

(defun bar-settings ()
  "The :bar config group without :enabled."
  (let ((group (copy-list (config-get '(:bar)))))
    (remf group :enabled)
    group))

(defun bar-log-path ()
  "Pathname of the bar process's log file, in the cache directory."
  (merge-pathnames #P"bar.log" (cache-directory)))

(defun rhizome-binary-path ()
  "Pathname of the deployed rhizome binary that spawned us, when we
ARE one (the binary invokes itself as the bar process - no SBCL, no
quickload, no cold-start penalty). NIL when running from source."
  (let ((self (first sb-ext:*posix-argv*)))
    (and self
         (string/= (pathname-name self) "sbcl")
         (probe-file self))))

(defun bar-launch-argv ()
  "The argv that starts the bar process. Deployed binary: the binary
spawns ITSELF with --bar (instant - everything is in the image).
From source: name the running core with --core - without it, the
SBCL runtime loads ./sbcl.core from the working directory in
preference to its installed core."
  (or (let ((bin (rhizome-binary-path)))
        (and bin (list (sb-ext:native-namestring bin) "--bar")))
      (list "sbcl"
            "--core" (sb-ext:native-namestring sb-ext:*core-pathname*)
            "--non-interactive"
            "--eval" "(ql:quickload :rhizome)"
            "--eval" "(rhizome:run-bar)")))

(defun launched-bar-pid (process)
  "The pid of PROCESS, a bar launched with uiop:launch-program, or NIL
when it has none."
  (let ((pid (ignore-errors (uiop:process-info-pid process))))
    (and (integerp pid) pid)))

(defvar *bar-stopped-pids* nil
  "PIDs of the bars the last stop-bar signalled by pid. The next
start-bar neither logs nor signals them again: they may still be
exiting when its pgrep runs.")

(defun start-bar ()
  "Start the bar as its own process (no-op if one is running or being
launched). The WM process only. Only bars of this display (see
external-bar-pids) are considered, and they are stopped by pid, never
by name. A surviving bar whose recorded build equals *rhizome-build*
is adopted, and any extra bars beside it are stopped. When no
surviving bar has this build, each one is stopped, with one log line
naming it, and a fresh bar is launched. An unknown build matches
nothing. A bar the last stop-bar signalled is skipped (see
*bar-stopped-pids*). The launched bar's build file is written here
under its pid, so a successor adopts the bar while it still loads."
  (unless (and (boundp '*wm-process-mode*) *wm-process-mode*)
    (return-from start-bar))
  (when *bar-process-mode*
    (return-from start-bar))
  (bt:with-lock-held (*bar-start-lock*)
    (when (bar-alive-p)
      (return-from start-bar))
    ;; A surviving bar (detach, crash recovery) is adopted rather
    ;; than cold-started: a fresh SBCL is the 40-second black strip.
    ;; Only a bar of this WM's build is adopted: another build can
    ;; read snapshot keys this WM no longer writes.
    (let* ((stopped (shiftf *bar-stopped-pids* nil))
           (pids (remove-if (lambda (pid) (member pid stopped))
                            (external-bar-pids)))
           (same (and (string/= *rhizome-build* "unknown")
                      (find *rhizome-build* pids
                            :key #'bar-process-build :test #'equal))))
      (when same
        (setf *adopted-bar-pid* same
              ;; stamp the settings the adopted bar runs with, or
              ;; apply-config's changed-settings comparison sees
              ;; this WM's nil and restarts it anyway
              *bar-launched-settings* (bar-settings))
        (reap-extra-bars *adopted-bar-pid*)
        (format t "~&; Rhizome: bar adopted (pid ~A)~%" *adopted-bar-pid*)
        (return-from start-bar))
      ;; PIDS holds only bars on this WM's display socket (see
      ;; bar-process-ours-p): a bar on another display, or one whose
      ;; environment cannot be read, is left running
      (dolist (pid pids)
        (format t "~&; Rhizome: bar ~A ~:[has no readable build~;~
                   has another build~], replacing it~%"
                pid (bar-process-build pid))
        (stop-bar-pid pid)))
    (setf *bar-starting* t)
    (unwind-protect
         (progn
           (ensure-directories-exist (bar-log-path))
           (with-open-file (s (bar-log-path) :direction :output
                              :if-exists :supersede))
           ;; A launched bar that has since died can leave the build
           ;; file written for it below
           (when *bar-process*
             (forget-bar-build (launched-bar-pid *bar-process*)))
           (setf *bar-launched-settings* (bar-settings))
           (setf *bar-process*
                 (uiop:launch-program
                   (bar-launch-argv)
                   :output (bar-log-path)
                   :error-output :output))
           ;; The bar records its own build only once loaded, about
           ;; 40 s on; until then this record lets a successor WM
           ;; adopt it rather than replace it
           (let ((pid (launched-bar-pid *bar-process*)))
             (when pid
               (record-bar-build pid)))
           (format t "~&; Rhizome: bar started~%"))
      (setf *bar-starting* nil))))

(defun stop-bar ()
  "Stop the bar process: the tracked bar, the adopted bar by its pid
while that pid is still a bar process (see run-bar-pids), then every
other bar of this display (see external-bar-pids) by pid. Deletes the
build file of the tracked bar and of each bar stopped by pid, and
records the pids signalled in *bar-stopped-pids*. Any other bar, on
another display or with an environment that cannot be read, is left
running. WM process only."
  (unless (and (boundp '*wm-process-mode*) *wm-process-mode*)
    (return-from stop-bar))
  (when *bar-process-mode*
    (return-from stop-bar))
  (when (and *bar-process* (uiop:process-alive-p *bar-process*))
    (handler-case
        (uiop:terminate-process *bar-process*)
      (error (e)
        (format t "~&; Rhizome: error stopping bar: ~A~%" e))))
  (when *bar-process*
    (ignore-errors (uiop:wait-process *bar-process*))
    ;; start-bar wrote this file for the bar at launch
    (forget-bar-build (launched-bar-pid *bar-process*)))
  (let ((stopped '()))
    ;; The adopted bar, even when its display no longer matches this
    ;; WM's; only while it is still a bar process, never a reused pid
    (when (and *adopted-bar-pid*
               (member *adopted-bar-pid* (run-bar-pids)))
      (stop-bar-pid *adopted-bar-pid*)
      (push *adopted-bar-pid* stopped))
    ;; Orphan bars of this display
    (dolist (pid (external-bar-pids))
      (unless (eql pid *adopted-bar-pid*)
        (stop-bar-pid pid)
        (push pid stopped)))
    (setf *bar-stopped-pids* stopped))
  (setf *bar-process* nil
        *adopted-bar-pid* nil)
  (format t "~&; Rhizome: bar stopped~%"))

(defvar *adopted-bar-pid* nil
  "PID of a bar process this WM found already running at startup and
adopted instead of launching a fresh one. A WM restart (detach, crash
recovery) leaves the bar running — the successor adopts it, and the
~40-second cold-start black strip (#9) never happens.")

(defun wayland-socket-path (display runtime-dir)
  "The socket a Wayland client connects to with WAYLAND_DISPLAY set to
DISPLAY and XDG_RUNTIME_DIR set to RUNTIME-DIR: DISPLAY itself when it
is an absolute path, else DISPLAY under RUNTIME-DIR, \"wayland-0\"
standing in for a NIL or empty DISPLAY. NIL for a relative name when
RUNTIME-DIR is NIL or empty: libwayland then connects to nothing."
  (let ((name (if (plusp (length display)) display "wayland-0")))
    (cond ((char= (char name 0) #\/) name)
          ((plusp (length runtime-dir))
           (format nil "~A/~A" (string-right-trim "/" runtime-dir) name))
          (t nil))))

(defun environ-value (environ name)
  "The value of NAME in ENVIRON, a list of NAME=VALUE strings, or NIL."
  (let* ((prefix (concatenate 'string name "="))
         (entry (find-if (lambda (e) (eql 0 (search prefix e))) environ)))
    (and entry (subseq entry (length prefix)))))

(defun bar-process-ours-p (pid)
  "Whether the run-bar process PID belongs to THIS rhizome's Wayland
display: true when PID's WAYLAND_DISPLAY and XDG_RUNTIME_DIR name the
same socket as this process's (see wayland-socket-path). A nested
instance (the dual-output harness) thereby leaves the live session's
bar, whose cmdline is identical, alone, even when both display names
are wayland-0. NIL when PID's environment cannot be read, or when
either socket path cannot be resolved."
  (let ((environ (bar-process-environ pid)))
    (and environ
         (let ((ours (wayland-socket-path (uiop:getenv "WAYLAND_DISPLAY")
                                          (uiop:getenv "XDG_RUNTIME_DIR")))
               (theirs (wayland-socket-path
                        (environ-value environ "WAYLAND_DISPLAY")
                        (environ-value environ "XDG_RUNTIME_DIR"))))
           (and ours theirs (string= ours theirs)))
         t)))

(defun run-bar-pids ()
  "PIDs of every running bar process, of any display, oldest first.
Exact-matches the run-bar eval, never the WM (its arg is
(rhizome:run)). NIL when pgrep cannot run."
  (handler-case
      (let* ((out (uiop:run-program '("pgrep" "-f" "rhizome:run-bar")
                                    :output :string
                                    :ignore-error-status t))
             (lines (uiop:split-string out :separator '(#\newline))))
        (loop for line in lines
              for trimmed = (string-trim " " line)
              for pid = (and (plusp (length trimmed))
                             (parse-integer trimmed :junk-allowed t))
              when pid
                collect pid))
    (error () nil)))

(defun external-bar-pids ()
  "PIDs of running bar processes of this display (see
bar-process-ours-p), oldest first: run-bar-pids filtered."
  (remove-if-not #'bar-process-ours-p (run-bar-pids)))

(defun external-pid-alive-p (pid)
  "Whether the process PID still exists (/proc/PID)."
  (and pid
       (probe-file (make-pathname
                     :directory (list :absolute
                                      "proc" (princ-to-string pid))))
       t))

(defun reap-extra-bars (keep-pid)
  "Stop every bar of this display except KEEP-PID by pid, deleting each
one's build file (extras stack on screen)."
  (dolist (pid (external-bar-pids))
    (unless (= pid keep-pid)
      (stop-bar-pid pid))))

(defvar *bar-non-exclusive-heights* (make-hash-table)
  "Maps each output to the height of its non-exclusive area, as river
last reported it.")

(defun bar-zone-shown-p (&optional output)
  "True when river reports an exclusive zone at least as tall as the
bar. With OUTPUT, on THAT output (no report at all for it counts as
shown — the config fallback); without, on some output."
  (let ((bar-height (config-getf '(:bar) :height :default 28)))
    (if output
        (let ((height (gethash output *bar-non-exclusive-heights*)))
          (or (null height)
              (>= (- (output-height output) height) bar-height)))
        (or (zerop (hash-table-count *bar-non-exclusive-heights*))
            (loop for out being the hash-keys of *bar-non-exclusive-heights*
                    using (hash-value height)
                  thereis (>= (- (output-height out) height) bar-height))))))

(defun bar-reserved-height (&optional output)
  "Vertical pixels the layout must leave for the bar on OUTPUT (or,
with no argument, when any output shows it): margin above + height +
margin below, so windows tile with the same gap under the floating
bar as above it. 0 when the bar is disabled, or when river reports
that output's area but no exclusive zone at least as tall as the bar
(hidden or still starting). The WM reserves this itself in its
layout math because it positions windows explicitly — per output,
so a bar on one output never pads another's layout."
  (if (and (config-getf '(:bar) :enabled :default t)
           (bar-zone-shown-p output))
      (+ (* 2 (config-getf '(:bar) :margin :default 8))
         (config-getf '(:bar) :height :default 28))
      0))

(defun bar-retile ()
  "Rescale every output's frame trees to the current reserved bar
space and request a manage sequence."
  (dolist (out (all-outputs))
    (refit-output-frame-trees out))
  (when *wm-proxy*
    (request-manage-dirty)))

(defun bar-note-non-exclusive-area (output height)
  "Record river's non-exclusive area HEIGHT for OUTPUT, or forget
OUTPUT when HEIGHT is NIL. Re-tile when the reserved bar space
changes."
  (let ((before (bar-reserved-height output)))
    (if height
        (setf (gethash output *bar-non-exclusive-heights*) height)
        (remhash output *bar-non-exclusive-heights*))
    (unless (eql before (bar-reserved-height output))
      (bar-retile))))

(defun toggle-bar ()
  "Hide or show the status bar without restarting its process.
Persists the intent into (:bar :enabled) so the supervisor does not
restart a hidden bar fifteen seconds later.
bar-apply-config passes the intent to the bar and re-tiles."
  (when *bar-process-mode*
    (return-from toggle-bar))
  (unless (and (boundp '*wm-process-mode*) *wm-process-mode*)
    (return-from toggle-bar))
  (configure (list :bar (list :enabled
                              (not (config-getf '(:bar) :enabled
                                                :default t))))))

(defvar *bar-supervisor* nil
  "The WM's bar supervisor thread. The bar's deaths were silent and
manual for far too long.")

(defun start-bar-supervisor ()
  "Keep the bar alive (WM process only, idempotent): every 15
seconds, when the config wants a bar and none is alive, start one
and say why. Honors a deliberate toggle-off because toggle-bar
persists the intent in (:bar :enabled)."
  (when (or *bar-process-mode* *bar-supervisor*)
    (return-from start-bar-supervisor))
  (setf *bar-supervisor*
        (bt:make-thread
          (lambda ()
            (loop
              (handler-case
                  (progn
                    (sleep 15)
                    (when (and (config-getf '(:bar) :enabled :default t)
                               (not (bar-alive-p)))
                      (format t "~&; Rhizome: bar supervisor: bar is down, restarting~%")
                      (start-bar)))
                (error () nil))))
          :name "rhizome-bar-supervisor")))

(defun bar-apply-config ()
  "Apply the current config to the bar. Disabling leaves a running bar
process alive, and the bar reads :bar-hidden from the WM snapshot.
Enabling starts a bar when none is alive, and restarts one only when
the :bar settings differ from those it was launched with. WM-process
only: any other process, the bar process (see *bar-process-mode*) or
a test run included, must never start or stop bars, because stop-bar
would stop the user's live bar."
  (unless (and (boundp '*wm-process-mode*) *wm-process-mode*)
    (return-from bar-apply-config))
  (when *bar-process-mode*
    (return-from bar-apply-config))
  (let ((before (bar-reserved-height)))
    (cond
      ((not (config-getf '(:bar) :enabled :default t)))
      ((not (bar-alive-p))
       (start-bar))
      ((not (equal (bar-settings) *bar-launched-settings*))
       ;; The new process reads height, modules and colours from the
       ;; config file.
       (stop-bar)
       (start-bar)))
    (when *wm-proxy*
      (update-wm-snapshot))
    (unless (eql before (bar-reserved-height))
      (bar-retile))))
