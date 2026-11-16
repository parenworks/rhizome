;;; Window management for Rhizome
;;;
;;; Each river_window_v1 is wrapped in a rhizome-window CLOS instance
;;; that tracks the window's state (dimensions, title, app_id, focus,
;;; tiling frame assignment, etc.)

(in-package #:rhizome)

(defvar *window-registration-count* 0
  "Windows registered so far; each new window takes the next value as its
registration number.")

(defclass rhizome-window ()
  ((proxy       :initarg :proxy       :accessor window-proxy)
   (node        :initarg :node        :accessor window-node :initform nil)
   (title       :initarg :title       :accessor window-title :initform nil)
   (app-id      :initarg :app-id      :accessor window-app-id :initform nil)
   (width       :initarg :width       :accessor window-width :initform 0)
   (height      :initarg :height      :accessor window-height :initform 0)
   (x           :initarg :x           :accessor window-x :initform 0)
   (y           :initarg :y           :accessor window-y :initform 0)
   (output      :initarg :output      :accessor window-output :initform nil)
   (frame       :initarg :frame       :accessor window-frame :initform nil)
   (fullscreen  :initarg :fullscreen  :accessor window-fullscreen-p :initform nil)
   (fullscreen-request-output :initarg :fullscreen-request-output
                              :accessor window-fullscreen-request-output
                              :initform nil
                              :documentation "Output proxy named by the client's
fullscreen request, or NIL for no preference.")
   (hidden      :initarg :hidden      :accessor window-hidden-p :initform nil)
   (focused     :initarg :focused     :accessor window-focused-p :initform nil)
   (floating    :initarg :floating    :accessor window-floating-p :initform nil)
   (float-x     :initarg :float-x     :accessor window-float-x :initform nil)
   (float-y     :initarg :float-y     :accessor window-float-y :initform nil)
   (float-width :initarg :float-width :accessor window-float-width :initform nil)
   (float-height :initarg :float-height :accessor window-float-height :initform nil)
   (maximized  :initarg :maximized  :accessor window-maximized-p :initform nil)
   (maximize-prev :initarg :maximize-prev :accessor window-maximize-prev :initform nil)
   (hint-min-width  :initarg :hint-min-width  :accessor window-hint-min-width :initform nil)
   (hint-min-height :initarg :hint-min-height :accessor window-hint-min-height :initform nil)
   (hint-max-width  :initarg :hint-max-width  :accessor window-hint-max-width :initform nil)
   (hint-max-height :initarg :hint-max-height :accessor window-hint-max-height :initform nil)
   (capture-sessions :initarg :capture-sessions
                     :accessor window-capture-sessions :initform 0)
   (identifier :initarg :identifier :accessor window-identifier
               :initform nil)
   (unreliable-pid :initarg :unreliable-pid :accessor window-unreliable-pid
                   :initform nil)
   (decoration-hint :initarg :decoration-hint
                    :accessor window-decoration-hint :initform nil
                    :documentation "Latest decoration_hint keyword, or NIL.")
   (decoration-sent :accessor window-decoration-sent :initform nil
                    :documentation "Last decoration request sent: :ssd, :csd, or NIL.")
   (decoration-stale :accessor window-decoration-stale-p :initform nil
                     :documentation "True when a hint arrived since the last request.")
   (registration :reader window-registration
                 :initform (incf *window-registration-count*)
                 :documentation "Registration number: higher is newer."))
  (:documentation "Represents a managed window in the river compositor."))

(defvar *last-registered-window* nil
  "The most recently registered window, for auto-focus.")

(defvar *window-parents* (make-hash-table :test #'eq)
  "WINDOW -> the river_window_v1 proxy its last parent event named.")

(defun window-has-parent-p (win)
  "True when WIN's client set a parent window (a dialog or transient)."
  (and (gethash win *window-parents*) t))

(defun window-parent (win)
  "The managed window WIN's client named as its parent, or NIL when it
named none or the parent is not managed."
  (let ((proxy (gethash win *window-parents*)))
    (when proxy
      (gethash proxy *windows*))))

(defun forget-window-parent (win)
  "Drop WIN's parent record."
  (remhash win *window-parents*)
  nil)

;;; --- Window numbering (StumpWM-style 1..9, then 0) ---

(defvar *window-number-map* (make-hash-table)
  "Maps windows to their numbers (window-number / C-t ' prompt).")
(defvar *window-number-overflow* 10
  "Numbers handed out when 1..9 and 0 are all taken.")

(defun window-number (win)
  "WIN's number, or NIL."
  (gethash win *window-number-map*))

(defun assign-window-number (win)
  "Give WIN the lowest free number (1..9, then 0), or a fresh
overflow number beyond 10 when they're all taken."
  (let* ((taken (loop for n being the hash-values of *window-number-map*
                      collect n))
         (n (loop for c in '(1 2 3 4 5 6 7 8 9 0)
                  thereis (and (not (member c taken)) c))))
    (setf (gethash win *window-number-map*)
          (or n (prog1 *window-number-overflow*
                  (incf *window-number-overflow*))))))

(defun release-window-number (win)
  "Forget WIN's number (window closed)."
  (remhash win *window-number-map*))

(defun find-window-by-number (n &optional (output (current-output))
                                      (workspace (current-workspace output)))
  "The window with number N on OUTPUT's WORKSPACE, if any."
  (find-if (lambda (win)
             (and (eql (window-number win) n)
                  (eq (window-output win) output)
                  (eql (window-workspace win) workspace)))
           (all-windows)))

(defun renumber-windows (&optional (output (current-output))
                             (workspace (current-workspace output)))
  "Renumber the workspace's windows from 1 in number order
(StumpWM's renumber)."
  (let* ((wins (sort (windows-on-workspace output workspace)
                     #'<
                     :key (lambda (w) (or (window-number w) 999)))))
    (loop for win in wins
          for n from 1
          do (setf (gethash win *window-number-map*) n))))

(defun repack-window-numbers (&optional (output (current-output))
                               (workspace (current-workspace output)))
  "Fill gaps in the workspace's window numbers, keeping relative
order (StumpWM's repack-window-numbers)."
  (renumber-windows output workspace))

(defun select-window-by-number (n)
  "Focus the window with number N on the current workspace, moving
frame focus there with it (StumpWM's select-window-by-number)."
  (let* ((out (current-output))
         (ws (current-workspace out))
         (win (find-window-by-number n out ws)))
    (cond ((null win)
           (message "no window ~D" n))
          ((window-floating-p win)
           (dolist (seat (all-seats)) (focus-window win seat))
           (request-manage-dirty))
          (t
           (when (window-frame win)
             (setf (gethash (frame-key out ws) *current-frames*)
                   (window-frame win)))
           (dolist (seat (all-seats)) (focus-window win seat))
           (request-manage-dirty)))))

;;; --- Window marks (StumpWM: mark / gmove-marked) ---

(defvar *marked-windows* (make-hash-table)
  "Windows tagged with C-t #; commands can act on all of them at once
(move-marked, clear-window-marks).")

(defun window-marked-p (win)
  "Whether WIN carries a mark."
  (gethash win *marked-windows*))

(defun toggle-window-mark (win)
  "Tag (or untag) WIN so mark commands act on it (StumpWM's mark,
C-t #)."
  (if (gethash win *marked-windows*)
      (progn
        (remhash win *marked-windows*)
        (message "unmarked: ~A"
                 (or (window-title win) (window-app-id win) "window")))
      (progn
        (setf (gethash win *marked-windows*) t)
        (message "marked: ~A"
                 (or (window-title win) (window-app-id win) "window")))))

(defun toggle-mark-focused ()
  "Mark/unmark the focused window."
  (let ((win (find-if #'window-focused-p (all-windows))))
    (if win
        (toggle-window-mark win)
        (message "no focused window"))))

(defun clear-window-marks ()
  "Remove every window mark."
  (clrhash *marked-windows*)
  (message "marks cleared"))

(defun marked-windows ()
  "All marked windows."
  (loop for win being the hash-keys of *marked-windows* collect win))

(defun release-window-mark (win)
  "Drop WIN's mark (window closed)."
  (remhash win *marked-windows*))

;;; --- Fullscreen (WM- and client-initiated) ---

(defvar *pending-fullscreen-requests* nil
  "Windows whose fullscreen state waits for the next manage sequence.
The river_window_v1 fullscreen and exit_fullscreen requests are
manage-sequence requests.")

(defun fullscreen-output (win)
  "Output proxy to make WIN fullscreen on, or NIL when no output is known.
Order: the client-requested output, then WIN's output, then
FIND-OUTPUT-FOR-WINDOW. Each candidate must still be in *OUTPUTS*."
  (let ((requested (window-fullscreen-request-output win))
        (own (window-output win)))
    (cond ((and requested (gethash requested *outputs*))
           requested)
          ((and own (eq (gethash (output-proxy own) *outputs*) own))
           (output-proxy own))
          (t
           (let ((fallback (find-output-for-window win)))
             (and fallback (output-proxy fallback)))))))

(defun queue-fullscreen-request (win fullscreen-p &optional output)
  "Set WIN's fullscreen flag to FULLSCREEN-P and queue the request for
the next manage pass. OUTPUT is the output proxy a client asked for,
or NIL for no preference."
  (setf (window-fullscreen-p win) fullscreen-p
        (window-fullscreen-request-output win) (and fullscreen-p output))
  (pushnew win *pending-fullscreen-requests*)
  (request-manage-dirty))

(defun displace-fullscreen-windows (pending)
  "Clear the fullscreen flag of every window that would share an
output and workspace with another fullscreen window, so that at
most one is fullscreen on each. A window in PENDING with the flag
claims its output and workspace. PENDING is newest first, and the
newest claim wins.
Return the windows to send: the displaced ones, then PENDING."
  (let ((claims '())
        (displaced '()))
    (labels ((slot (win)
               (let ((output (fullscreen-output win)))
                 (and output (cons output (window-workspace win)))))
             (claimed-p (slot)
               (and slot (assoc slot claims :test #'equal)))
             (demote (win)
               (setf (window-fullscreen-p win) nil
                     (window-fullscreen-request-output win) nil)))
      (dolist (win pending)
        (when (window-fullscreen-p win)
          (let ((slot (slot win)))
            (cond ((null slot))
                  ((claimed-p slot) (demote win))
                  (t (push (cons slot win) claims))))))
      (dolist (win (all-windows))
        (when (and (window-fullscreen-p win)
                   (not (member win pending))
                   (claimed-p (slot win)))
          (demote win)
          (push win displaced)))
      (append (nreverse displaced) pending))))

(defun flush-fullscreen-requests ()
  "Send each queued window's fullscreen state to river and empty the
queue. Call inside a manage sequence.
A window with the fullscreen flag gets fullscreen on FULLSCREEN-OUTPUT
and inform_fullscreen.
Any other window gets exit_fullscreen and inform_not_fullscreen.
A window going fullscreen takes the output and workspace over: any
other fullscreen window there leaves fullscreen in the same pass
(see DISPLACE-FULLSCREEN-WINDOWS).
A fullscreen request with no known output is dropped, and the
window's fullscreen flag and requested output are cleared.
A request that signals an error is logged and dropped."
  (let ((queue (handler-case
                   (displace-fullscreen-windows *pending-fullscreen-requests*)
                 (error (e)
                   (format t "~&; Rhizome: fullscreen handover failed: ~A~%" e)
                   *pending-fullscreen-requests*))))
    (setf *pending-fullscreen-requests* nil)
    (dolist (win queue)
      (handler-case
          (let ((proxy (window-proxy win)))
            (if (window-fullscreen-p win)
                (let ((output (fullscreen-output win)))
                  (cond (output
                         (rwm:river-window-v1.fullscreen proxy output)
                         (rwm:river-window-v1.inform-fullscreen proxy))
                        (t
                         ;; River never saw it: match its state
                         (setf (window-fullscreen-p win) nil
                               (window-fullscreen-request-output win) nil)
                         (format t "~&; Rhizome: no output for fullscreen request~%"))))
                (progn
                  (rwm:river-window-v1.exit-fullscreen proxy)
                  (rwm:river-window-v1.inform-not-fullscreen proxy))))
        (error (e)
          (format t "~&; Rhizome: fullscreen request failed: ~A~%" e))))))

(defun toggle-fullscreen (win)
  "Toggle WIN's fullscreen (StumpWM's C-t F11) on the next manage pass.
Does nothing when WIN is NIL."
  (when win
    (queue-fullscreen-request win (not (window-fullscreen-p win)))))

(defun register-window (proxy)
  "Register a new river_window_v1 proxy and set up event handlers."
  (let ((win (make-instance 'rhizome-window :proxy proxy)))
    (setf (gethash proxy *windows*) win
          *last-registered-window* win
          *pending-autofocus* win)
    (assign-window-number win)
    (push (lambda (event-name &rest args)
            (apply #'handle-window-event win event-name args))
          (wl:wl-proxy-hooks proxy))
    (run-hook :window-created win)
    (format t "~&; Rhizome: new window registered~%")))

(defun handle-window-event (win event-name &rest args)
  "Dispatch river_window_v1 events for WIN."
  (handler-case
      (case event-name
        (:dimensions
         (destructuring-bind (width height) args
           (setf (window-width win) width
                 (window-height win) height)
           ;; A fresh floating window has no float size yet: adopt the
           ;; dimensions the window chose for itself (e.g. a GIMP
           ;; toolbox) so subsequent manage passes re-propose them.
           (when (and (window-floating-p win)
                      (not (window-float-width win)))
             (setf (window-float-width win) width
                   (window-float-height win) height))))

        (:dimensions-hint
         (destructuring-bind (min-w min-h max-w max-h) args
           (setf (window-hint-min-width win) min-w
                 (window-hint-min-height win) min-h
                 (window-hint-max-width win) max-w
                 (window-hint-max-height win) max-h)))

        (:decoration-hint
         ;; May arrive several times. The request it prompts is
         ;; manage-state: sync-window-decorations sends it.
         (destructuring-bind (hint) args
           (setf (window-decoration-hint win) hint
                 (window-decoration-stale-p win) t)
           (request-manage-dirty)))

        (:parent
         ;; A null parent clears it
         (destructuring-bind (parent) args
           (if parent
               (progn
                 (setf (gethash win *window-parents*) parent)
                 ;; A parent named just after map still makes a dialog
                 (float-late-dialog win))
               (remhash win *window-parents*))
           (request-manage-dirty)))

        (:title
         (destructuring-bind (title) args
           (setf (window-title win) title)
           (format t "~&; Rhizome: window title: ~A~%" title)
           ;; Window rules may match on title
           (apply-window-rules win)))

        (:app-id
         (destructuring-bind (app-id) args
           (setf (window-app-id win) app-id)
           ;; Window rules may match on app-id
           (apply-window-rules win)))

        (:closed
         (format t "~&; Rhizome: window closed~%")
         (run-hook :window-closed win)
         ;; Remember the placement (identifier windows) before we forget
         (handler-case (remember-window-state win)
           (error () nil))
         ;; Seats focused on the closing window move to a live one
         (handler-case (refocus-after-close win)
           (error (e)
             (format t "~&; Rhizome: refocus after close failed: ~A~%" e)))
         ;; A dying window must not keep the animation pump alive:
         ;; nothing renders it, so its offset would never clear
         (remhash win *animations*)
         (remhash (window-proxy win) *windows*)
         (remhash win *window-workspace*)
         (remhash win *minimized-windows*)
         (release-window-number win)
         (release-window-mark win))

        (:fullscreen-requested
         (destructuring-bind (output) args
           (queue-fullscreen-request win t output)))

        (:exit-fullscreen-requested
         (queue-fullscreen-request win nil))

        (:maximize-requested
         ;; Client wants to be maximized: honor it as a float
         ;; covering the output's usable area (floating.lisp).
         (maximize-window win))

        (:unmaximize-requested
         (unmaximize-window win))

        (:minimize-requested
         (setf (window-hidden-p win) t)
         (setf (window-minimized-p win) t)
         (request-manage-dirty))

        (:capture-sessions
         ;; v5: how many active screen captures (screencasts, portals)
         ;; target this window. Feeds the bar's recording indicator.
         (destructuring-bind (count) args
           (setf (window-capture-sessions win) count)
           (request-manage-dirty)))

        (:identifier
         ;; v4: a stable identifier for this window, sent once at
         ;; creation. Remembers the window across WM restarts:
         ;; restore the previously saved placement first, then let
         ;; config rules override if they match.
         (destructuring-bind (id) args
           (setf (window-identifier win) id)
           (handler-case
               (progn
                 (restore-window-state win)
                 (apply-window-rules win)
                 ;; Hot-swap: the live session arrangement wins over
                 ;; both remembered placements and config rules
                 (restore-takeover-placement win))
             (error (e)
               (format t "~&; Rhizome: window state restore failed: ~A~%"
                       e)))))

        (:unreliable-pid
         ;; v2: the creating process's PID, racy (PID reuse). A
         ;; window from a program launch-into-frame started takes its
         ;; target here, before any manage pass places it.
         (destructuring-bind (pid) args
           (setf (window-unreliable-pid win) pid)
           (handler-case (launch-claim-match win)
             (error (e)
               (format t "~&; Rhizome: launch claim match failed: ~A~%"
                       e)))))

        (:pointer-move-requested
         (destructuring-bind (seat-proxy) args
           (let ((seat (gethash seat-proxy *seats*)))
             (when seat
               ;; float-op-request is redefined by floating.lisp
               (float-op-request win seat :move)))))

        (:pointer-resize-requested
         (destructuring-bind (seat-proxy edges) args
           (let ((seat (gethash seat-proxy *seats*)))
             (when seat
               (float-op-request win seat :resize edges)))))

        (:show-window-menu-requested
         ;; v4: a client (CSD titlebar, GTK menu button) asked for
         ;; its window menu. We have one now (menus.lisp) — open
         ;; it on the seat that most recently saw the pointer.
         (when (and (gethash (window-proxy win) *windows*)
                    (menus-available-p))
           (let ((seat (first (all-seats))))
             (when seat
               (menu-open win seat)))))

        (t
         (format t "~&; Rhizome: unhandled window event ~A~%" event-name)))
    (error (e)
      (format t "~&; Rhizome: error handling window event ~A: ~A~%" event-name e))))

(defun all-windows ()
  "Return a list of all registered windows."
  (loop for win being the hash-values of *windows* collect win))

(defun windows-on-output (output)
  "Return windows assigned to OUTPUT, including hidden ones."
  (remove-if (lambda (win)
               (not (eq (window-output win) output)))
             (all-windows)))

(defvar *pending-focus-requests* nil
  "Focus requests queued for the next manage sequence, newest per
seat. Each entry is (WINDOW . SEAT); a NIL WINDOW clears that seat's
focus. focus_window is a window-management-state request: river 0.5
TERMINATES the client for sending it outside a manage sequence,
and switch-workspace (a keybinding path) is always outside one.")

(defvar *focus-generation* 0
  "Count of keyboard focus changes. focus-window, queue-clear-focus,
and clear-focus each add one; reassert-seat-focus resends unchanged
focus and adds none. focus-output and move-window-to-output change
the current output through focus-window or queue-clear-focus, so the
count also moves when the current output does. Two equal readings
mean no focus change in between.")

(defun note-focus-change ()
  "Count a keyboard focus change in *focus-generation*. Returns the
new count."
  (incf *focus-generation*))

(defun queue-focus-request (win seat)
  "Queue a focus request for WIN on SEAT for the next manage sequence.
One request per seat: the newest replaces any queued for SEAT. A NIL
WIN queues a focus clear."
  (setf *pending-focus-requests*
        (remove seat *pending-focus-requests* :key #'cdr :test #'eq))
  (push (cons win seat) *pending-focus-requests*))

(defvar *workspace-last-focus* (make-hash-table :test 'equal)
  "The window last given keyboard focus on each workspace, keyed
(OUTPUT . WORKSPACE). Entries may name a window since closed or moved;
readers check that it still lives there.")

(defun focus-window (win seat)
  "Give keyboard focus to WIN on SEAT. The river request is queued
and flushed during the next manage sequence (flush-focus-requests
in the manage pass); the internal slots update immediately so
borders/bars react at once. WIN becomes its workspace's entry in
*workspace-last-focus*."
  (when (and (window-proxy win) (seat-proxy seat))
    ;; Clear focus on all other windows
    (dolist (w (all-windows))
      (unless (eq w win)
        (setf (window-focused-p w) nil)))
    (queue-focus-request win seat)
    (note-focus-change)
    (setf (window-focused-p win) t
          (seat-focused-window seat) win
          ;; multi-monitor: focus follows the clicked window's display
          ;; (*selected-output* persists it for heads.lisp's
          ;; current-output when keyboard focus later clears)
          *selected-output* (window-output win)
          (gethash (cons (window-output win) (window-workspace win))
                   *workspace-last-focus*)
          win)
    (run-hook :focus-changed win)))

(defun queue-clear-focus (seat)
  "Take keyboard focus away from every window on SEAT. Like
focus-window, the river request (clear_focus) is queued for the
next manage sequence; the internal slots update at once."
  (when (seat-proxy seat)
    (dolist (w (all-windows))
      (setf (window-focused-p w) nil))
    (queue-focus-request nil seat)
    (note-focus-change)
    (setf (seat-focused-window seat) nil)))

(defvar *pending-pointer-warps* nil
  "Queued pointer warps ((:warp X Y)), flushed in the manage pass —
pointer_warp modifies window management state, sequence-only.")

(defun flush-focus-requests ()
  "Send queued focus requests and pointer warps (manage-sequence
context: called from the manage pass). Dead windows are dropped.
A queued NIL window sends clear_focus for its seat."
  (dolist (r (nreverse *pending-focus-requests*))
    (let ((win (car r)) (seat (cdr r)))
      (cond ((null win)
             (when (seat-proxy seat)
               (rwm:river-seat-v1.clear-focus (seat-proxy seat))))
            ((and (gethash (window-proxy win) *windows*)
                  (seat-proxy seat))
             (rwm:river-seat-v1.focus-window (seat-proxy seat)
                                             (window-proxy win))))))
  (setf *pending-focus-requests* nil)
  ;; Queued window closes (MOD+Q): close is manage-state too
  (dolist (win (nreverse *pending-close-requests*))
    (when (and win (window-proxy win))
      (rwm:river-window-v1.close (window-proxy win))))
  (setf *pending-close-requests* nil)
  ;; Pointer warps (switch-workspace) — all seats, all queued warps
  (dolist (w (nreverse *pending-pointer-warps*))
    (when (eq (first w) :warp)
      (dolist (seat (all-seats))
        (handler-case
            (rwm:river-seat-v1.pointer-warp (seat-proxy seat)
                                           (second w) (third w))
          (error ()
            ;; Pre-v3 river or transient seat state: no warp, no crash
            nil)))))
  (setf *pending-pointer-warps* nil))

(defun close-successor (win)
  "Return the live window that takes keyboard focus when WIN closes,
or NIL. A candidate is registered, is not WIN, is not minimized, and
has WIN's output and workspace; that workspace must be the one the
output shows. Rules, first match wins:
  1. WIN in a frame: the candidate after WIN in frame order, wrapping
     (where cycle-frame-window moves from WIN).
  2. WIN a scroll ribbon column: the candidate column after WIN, else
     the last one.
  3. The candidate with the highest registration number, which is the
     one registered most recently, whatever registered after it on
     other workspaces or outputs."
  (let ((output (window-output win))
        (workspace (window-workspace win)))
    (unless (and output workspace
                 (eql workspace (current-workspace output)))
      (return-from close-successor nil))
    (labels ((candidate-p (w)
               (and (not (eq w win))
                    (gethash (window-proxy w) *windows*)
                    (not (window-minimized-p w))
                    (eq (window-output w) output)
                    (eql (window-workspace w) workspace)))
             (pick-after (sequence wrap)
               (let* ((kept (remove-if-not
                             (lambda (w) (or (eq w win) (candidate-p w)))
                             sequence))
                      (pos (position win kept :test #'eq))
                      (candidates (remove win kept :test #'eq)))
                 (when (and pos candidates)
                   (if wrap
                       (nth (mod pos (length candidates)) candidates)
                       (or (nth pos candidates)
                           (car (last candidates))))))))
      (let ((frame (window-frame win))
            (columns (getf (scroll-state output workspace) :columns)))
        (or (and frame (pick-after (frame-windows frame) t))
            (and (member win columns :test #'eq)
                 (pick-after columns nil))
            (let ((wins (remove-if-not #'candidate-p
                                       (windows-on-workspace output
                                                             workspace))))
              (when wins
                (reduce (lambda (a b)
                          (if (> (window-registration b)
                                 (window-registration a))
                              b
                              a))
                        wins))))))))

(defun refocus-after-close (win)
  "Move every seat focused on WIN to (close-successor WIN), or clear
its focus when there is none or the move does not take, then unmark
WIN as focused. Request a manage sequence when any seat moved. Return
the successor or NIL. Call while WIN is still registered."
  (let ((successor (close-successor win))
        (moved nil))
    (dolist (seat (all-seats))
      (when (eq (seat-focused-window seat) win)
        (setf moved t)
        (when successor
          (focus-window successor seat))
        ;; focus-window is a no-op for a seat without a proxy
        (when (eq (seat-focused-window seat) win)
          (clear-focus seat))))
    (setf (window-focused-p win) nil)
    (when moved
      (request-manage-dirty))
    successor))

(defun reassert-seat-focus ()
  "Queue each seat's live focused window again for the next manage
sequence, and request one when anything was queued. Return the number
of requests queued. Focus state and the :focus-changed hook are left
as they are. River leaves keyboard focus unassigned when a
keyboard-exclusive layer surface goes away, and ignores focus requests
while one holds the keyboard."
  (let ((queued 0))
    (dolist (seat (all-seats))
      (let ((win (seat-focused-window seat)))
        (when (and win
                   (seat-proxy seat)
                   (gethash (window-proxy win) *windows*))
          (queue-focus-request win seat)
          (incf queued))))
    (when (plusp queued)
      (request-manage-dirty))
    queued))

(defvar *pending-close-requests* nil
  "Windows whose close request is queued for the next manage
sequence — close is manage-state, and MOD+Q arrives outside any
sequence. River 0.5 currently tolerates it; queued so rhizome is
proof against enforcement being tightened.")

(defun close-window (win)
  "Request that WIN be closed. Sent inside the next manage
sequence (flush-close-requests)."
  (when (and win (window-proxy win))
    (unless (member win *pending-close-requests* :test #'eq)
      (push win *pending-close-requests*))
    t))

(defparameter *kill-client-signals* '((:term . 15) (:kill . 9))
  "Signals kill-client sends, as (keyword . Linux signal number).")

(defun send-process-signal (pid signo)
  "Send signal number SIGNO to process PID with kill(2). Return 0 on
success and -1 on failure."
  (cffi:foreign-funcall "kill" :int pid :int signo :int))

(defun socket-peer-pid (fd)
  "Return the process id of the peer on Unix socket FD, read with
getsockopt SO_PEERCRED, or NIL when the call fails or reports no
process. SOL_SOCKET 1 and SO_PEERCRED 17 are the Linux asm-generic
values (x86-64 and arm64, for example), and struct ucred holds pid,
uid, and gid as 32-bit integers. On MIPS, SPARC, and Alpha the call
fails, and the compositor check is skipped. On PowerPC option 17 is
SO_SNDLOWAT: the call succeeds and returns 1 in place of a pid, which
kill-client-refusal already refuses as id 1 or lower."
  (cffi:with-foreign-objects ((cred :int32 3) (len :uint32))
    (setf (cffi:mem-ref len :uint32) (* 3 4))
    (and (zerop (cffi:foreign-funcall "getsockopt"
                                      :int fd :int 1 :int 17
                                      :pointer cred :pointer len :int))
         (let ((pid (cffi:mem-aref cred :int32 0)))
           (and (plusp pid) pid)))))

(defvar *compositor-pid-cache* nil
  "(DISPLAY . PID): the compositor's process id, or NIL, as DISPLAY's
socket reported it. Each connection is asked once.")

(defun compositor-pid ()
  "Return the process id of the compositor at the other end of
*DISPLAY*'s Wayland socket, or NIL when there is no display or the
socket does not report one. Cache the answer, NIL included, for the
current display."
  (let ((display *display*)
        (cache *compositor-pid-cache*))
    (if (and display cache (eq (car cache) display))
        (cdr cache)
        (let* ((fd (and display (display-socket-fd display)))
               (pid (and fd (socket-peer-pid fd))))
          (when display
            (setf *compositor-pid-cache* (cons display pid)))
          pid))))

(defun kill-client-refusal (pid signal)
  "The reason kill-client refuses to send SIGNAL to PID, or NIL."
  (cond ((not (assoc signal *kill-client-signals*))
         (format nil "unknown signal ~S" signal))
        ((not (integerp pid)) "the window has no process id")
        ((<= pid 1) (format nil "process id ~D is not a client" pid))
        ((= pid (cffi:foreign-funcall "getpid" :int))
         (format nil "process id ~D is the window manager" pid))
        ((eql pid (compositor-pid))
         (format nil "process id ~D is the compositor" pid))
        ((= pid (cffi:foreign-funcall "getppid" :int))
         (format nil "process id ~D is the window manager's parent process"
                 pid))
        ((not (probe-file (format nil "/proc/~D/" pid)))
         (format nil "no process ~D" pid))))

(defun kill-client (win &key (signal :term))
  "Send SIGNAL, :term (the default) or :kill, to the process that owns
WIN, and return T.
The process id comes from river's unreliable_pid event: it may be stale,
and the number may since belong to another process. Killing the process
ends every window it owns.
Send nothing and return NIL when:
  - the id is unknown, or 1 or lower;
  - the id is the window manager's own;
  - the id is the compositor's, as the Wayland socket's peer
    credentials report it (skipped when the socket reports none);
  - the id is the window manager's parent process, which is the
    session's respawn loop when one runs rhizome;
  - /proc has no entry for the id;
  - SIGNAL is neither :term nor :kill.
Return NIL too when kill(2) fails. On every NIL return, log the
reason and show it in a message."
  (let* ((pid (and win (window-unreliable-pid win)))
         (refusal (kill-client-refusal pid signal)))
    (cond (refusal
           (format t "~&; Rhizome: kill refused: ~A~%" refusal)
           (message "kill refused: ~A" refusal)
           nil)
          ((zerop (send-process-signal
                   pid (cdr (assoc signal *kill-client-signals*))))
           (format t "~&; Rhizome: sent ~A to process ~D~%" signal pid)
           t)
          (t
           (format t "~&; Rhizome: kill of process ~D failed~%" pid)
           (message "kill of process ~D failed" pid)
           nil))))

(defun decoration-mode ()
  "The configured (:windows :decorations) mode: :server (the default)
or :client. Any value other than :client reads as :server."
  (if (eq (config-getf '(:windows) :decorations :default :server) :client)
      :client
      :server))

(defun window-decoration-request (win)
  "The decoration request WIN needs: :ssd, :csd, or NIL for none.
A window with no hint yet, or one that only supports CSD, needs none.
Under :client, only a window previously sent :ssd needs :csd."
  (let ((hint (window-decoration-hint win)))
    (cond ((member hint '(nil :only-supports-csd)) nil)
          ((eq (decoration-mode) :client)
           (and (eq (window-decoration-sent win) :ssd) :csd))
          (t :ssd))))

(defun sync-window-decorations ()
  "Send use_ssd or use_csd to every window whose decoration request
differs from the last one sent, or that sent a hint since. Call only
inside a manage sequence: river 0.5 terminates a client that sends
either request outside one."
  (dolist (win (all-windows))
    (let ((want (window-decoration-request win)))
      (when (and want
                 (window-proxy win)
                 (or (window-decoration-stale-p win)
                     (not (eq want (window-decoration-sent win)))))
        (if (eq want :ssd)
            (rwm:river-window-v1.use-ssd (window-proxy win))
            (rwm:river-window-v1.use-csd (window-proxy win)))
        (setf (window-decoration-sent win) want))
      (setf (window-decoration-stale-p win) nil))))

(defun propose-window-dimensions (win width height)
  "Propose dimensions for WIN during a manage sequence."
  (rwm:river-window-v1.propose-dimensions (window-proxy win) width height))

(defun recommend-dimension-bounds (win)
  "Recommend that WIN keep within its output's usable area
(manage-sequence request, river_window_v1 >= 4). River forwards it
to the window as xdg_toplevel configure_bounds, so apps stop
opening larger than the screen. A hint — windows may ignore it."
  (when (and (boundp '*wm-proxy-version*)
             (>= *wm-proxy-version* 4)
             (window-output win))
    (multiple-value-bind (ux uy uw uh) (output-usable-area (window-output win))
      (declare (ignore ux uy))
      (when (and (plusp uw) (plusp uh))
        (rwm:river-window-v1.set-dimension-bounds (window-proxy win) uw uh)))))

(defun set-window-position (win x y)
  "Set the render position of WIN during a render sequence.
Requires that the window's node has been created."
  (when (window-node win)
    (rwm:river-node-v1.set-position (window-node win) x y)))

(defun set-window-borders (win edges width r g b a)
  "Set borders on WIN during a render sequence. R G B A are 32-bit
pre-multiplied values (see BORDER-RGBA32), not bytes."
  (rwm:river-window-v1.set-borders (window-proxy win) edges width r g b a))

(defun set-window-clip-box (win x y width height)
  "Clip WIN (content + borders + decorations) to a box in
WINDOW-LOCAL coordinates, during a render sequence
(river_window_v1 v5). A 0 width or height DISABLES clipping. The
clip is ignored while the window is fullscreen."
  (when (and (boundp '*wm-proxy-version*)
             (>= *wm-proxy-version* 5)
             (window-proxy win))
    (rwm:river-window-v1.set-clip-box (window-proxy win)
                                       x y width height)))

(defun show-window (win)
  "Show WIN (un-hide it) during a render sequence."
  (rwm:river-window-v1.show (window-proxy win))
  (setf (window-hidden-p win) nil))

(defun hide-window (win)
  "Hide WIN during a render sequence."
  (rwm:river-window-v1.hide (window-proxy win))
  (setf (window-hidden-p win) t))

(defun make-window-node (win)
  "Create the render list node for WIN. Must be called once per window."
  (unless (window-node win)
    (let ((node (rwm:river-window-v1.get-node (window-proxy win))))
      (setf (window-node win) node))))

(defun set-window-tiled-state (win edges)
  "Tell WIN which EDGES it is tiled on (manage-sequence request).
(:none) means the window is not part of the tiling."
  (rwm:river-window-v1.set-tiled (window-proxy win) edges))

(defun mark-window-tiled (win)
  "Tell WIN it is tiled on all four edges (manage-sequence request).
Every side of a tiled window faces a neighbour or the output edge."
  (set-window-tiled-state win '(:top :bottom :left :right)))

(defun place-node-above (node other-node)
  "Place render NODE directly above OTHER-NODE (z-order,
render-sequence request)."
  (rwm:river-node-v1.place-above node other-node))

(defun place-node-top (node)
  "Place render NODE above every other node (z-order, render-sequence
request)."
  (rwm:river-node-v1.place-top node))

(defun float-op-request (win seat type &optional edges)
  "Record a client-requested interactive move/resize of WIN on SEAT.
Placeholder: redefined by floating.lisp, which loads later."
  (declare (ignore win seat type edges))
  nil)
