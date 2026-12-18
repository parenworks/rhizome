;;; Workspaces for Rhizome
;;;
;;; StumpWM-style workspaces (groups): each output has its own number
;;; of workspaces (see workspace-numbers.lisp), windows are stamped
;;; with the workspace they were opened on, and switching workspaces
;;; changes which windows the tiling engine lays out (windows on other
;;; workspaces are hidden by the render pass, like monocle overflow).
;;;
;;; The current workspace per output is exported to the bar via the
;;; WM snapshot file (see update-wm-snapshot in wm-protocol.lisp).

(in-package #:rhizome)

(defparameter *workspace-count* 9
  "Number of workspaces on an output that neither (:workspaces
:count) nor a (:workspaces :screens) entry sets.")

(defparameter *workspace-layouts* (make-hash-table :test 'equal)
  "Frame-key → the workspace's tiling layout name (master-stack,
even, monocle). Per-workspace: switching layouts no longer
clobbers every workspace on the output. DEFVAR: reloading must
not forget layouts.")

(defvar *output-workspace* (make-hash-table)
  "Maps outputs to their current workspace index (1-based, up to the
output's workspace-count).")

(defvar *window-workspace* (make-hash-table)
  "Maps windows to their workspace index.")

(defvar *minimized-windows* (make-hash-table)
  "Windows the user minimized. Distinguished from windows hidden
because they are on another workspace.")

;;; --- Accessors ---

(defun current-workspace (output)
  "The current workspace index of OUTPUT (1-based)."
  (let ((ws (gethash output *output-workspace*)))
    (if (and ws (<= 1 ws (workspace-count output)))
        ws
        1)))

(defun window-workspace (win)
  "The workspace index of WIN, or NIL if unassigned."
  (gethash win *window-workspace*))

(defun workspace-layout (output workspace)
  "The workspace's tiling layout name: the per-workspace override
if one was set, else the configured default
((:workspaces :default-layout), :master-stack). The output's
current layout is only a mirror of whatever workspace is showing —
using it as a fallback would let one workspace's layout leak into
every unconfigured one."
  (or (gethash (frame-key output workspace) *workspace-layouts*)
      (config-getf '(:workspaces) :default-layout :default :master-stack)))

(defun (setf workspace-layout) (layout output workspace)
  (setf (gethash (frame-key output workspace) *workspace-layouts*)
        layout))

(defun window-minimized-p (win)
  "Whether WIN was minimized by the user."
  (gethash win *minimized-windows*))

(defun (setf window-minimized-p) (value win)
  (setf (gethash win *minimized-windows*) value))

(defun windows-on-workspace (output workspace)
  "Windows on OUTPUT assigned to WORKSPACE (including hidden ones)."
  (remove-if (lambda (win)
               (or (not (eq (window-output win) output))
                   (not (eql (window-workspace win) workspace))))
             (all-windows)))

;;; --- Workspace operations ---

(defun assign-window-workspace (win workspace)
  "Stamp WIN as belonging to WORKSPACE."
  (setf (gethash win *window-workspace*) workspace))

(defun workspace-focus-target (output workspace)
  "The window that takes focus when OUTPUT shows WORKSPACE, or NIL when
the workspace has no unminimized window. The window last focused there
wins while it is registered, unminimized, and still on OUTPUT and
WORKSPACE; otherwise the unminimized window there with the highest
registration number (the newest)."
  (let ((wins (remove-if #'window-minimized-p
                         (windows-on-workspace output workspace)))
        (last (gethash (cons output workspace) *workspace-last-focus*)))
    (cond ((and last
                (gethash (window-proxy last) *windows*)
                (member last wins :test #'eq))
           last)
          (wins
           (reduce (lambda (a b)
                     (if (> (window-registration b) (window-registration a))
                         b
                         a))
                   wins)))))

(defun switch-workspace (workspace &optional (output (current-output)))
  "Switch OUTPUT to WORKSPACE (1-based) and focus its window on every
seat (see workspace-focus-target). When WORKSPACE has no unminimized
window, each
seat focused on a window of OUTPUT has its focus cleared."
  (unless (and output (valid-workspace-p output workspace))
    (return-from switch-workspace))
  (format t "~&; Rhizome [debug]: switch-workspace ~A on output ~A (was ~A)~%"
          workspace (or (output-wl-output-name output) "?")
          (gethash output *output-workspace*))
  (let ((old-workspace (gethash output *output-workspace*)))
    (setf (gethash output *output-workspace*) workspace)
    ;; The target workspace's layout (or its scroll ribbon) is what
    ;; the output now shows — layouts are per-workspace
    (setf (output-current-layout output)
          (if (scroll-workspace-p output workspace)
              :scroll
              (workspace-layout output workspace)))
    ;; Slide-in: the new workspace's windows glide in from the edge
    ;; (direction = old → new). Pure rendering polish — the layout
    ;; math is untouched; the animation decays the offset to zero.
    ;; Floating windows glide too: the float render path runs the
    ;; same animation-apply (and its clip math) as the tiling.
    (when (and (animations-enabled-p) old-workspace)
      (let ((dir (if (> workspace old-workspace) 1 -1))
            (slide (output-width output)))
        (dolist (win (windows-on-workspace output workspace))
          (unless (window-minimized-p win)
            (animation-start win :dx (- (* dir slide))
                                    :duration (workspace-slide-duration))))))
    (format t "~&; Rhizome: switched to workspace ~D~%" workspace)
    (message "workspace ~A" (workspace-label output workspace))
    (run-hook :workspace-changed workspace output)
    ;; Focus the workspace's window; with none, no seat may keep a
    ;; window the output no longer shows
    (let ((target (workspace-focus-target output workspace)))
      (dolist (seat (all-seats))
        (cond (target
               (focus-window target seat))
              ((and (seat-focused-window seat)
                    (eq (window-output (seat-focused-window seat)) output))
               (setf (window-focused-p (seat-focused-window seat)) nil)
               (clear-focus seat)
               (note-keyboard-output output)))))
    ;; The explicit focus stands; don't let a pending auto-focus override it
    (setf *pending-autofocus* nil)
    ;; Warp the pointer to the output center so it lands on the new
    ;; workspace's windows (river_seat_v1.pointer_warp, protocol >= 3).
    ;; pointer_warp MODIFIES WINDOW MANAGEMENT STATE — river 0.5
    ;; terminates the client for sending it outside a manage
    ;; sequence (the "invalid modification" death), so the request
    ;; is queued and flushed from the manage pass, like focus.
    ;; Config: (:pointer (:warp-on-switch t)).
    (when (config-getf '(:pointer) :warp-on-switch :default t)
      (let ((cx (+ (output-x output) (floor (output-width output) 2)))
            (cy (+ (output-y output) (floor (output-height output) 2))))
        (push (list :warp cx cy)
              *pending-pointer-warps*)))
    (request-manage-dirty)))

(defun move-window-to-workspace (win workspace &optional output)
  "Move WIN to WORKSPACE (1-based), switching to it if OUTPUT is given."
  (unless (valid-workspace-p (or output (window-output win)
                                 (first (all-outputs)))
                             workspace)
    (return-from move-window-to-workspace))
  ;; Leave the old workspace's frame tree; adopted into the target
  ;; workspace's current frame on its next manage pass
  (frame-remove-window win)
  (assign-window-workspace win workspace)
  ;; A focused WIN becomes WORKSPACE's last focused window, which
  ;; switch-workspace focuses there
  (when (window-focused-p win)
    (setf (gethash (cons (window-output win) workspace)
                   *workspace-last-focus*)
          win))
  ;; Moving a minimized window restores it
  (setf (window-minimized-p win) nil)
  (format t "~&; Rhizome: moved window to workspace ~D~%" workspace)
  (when output
    (switch-workspace workspace output)))

(defun move-focused-window-to-workspace (workspace)
  "Move the focused window to WORKSPACE and follow it."
  (let* ((seats (all-seats))
         (focused (and seats (seat-focused-window (first seats)))))
    (when focused
      (move-window-to-workspace focused workspace
                                (window-output focused)))))

(defun move-marked-to-workspace (workspace)
  "Move every marked window to WORKSPACE and clear the marks
(StumpWM's gmove-marked). The view stays put. A seat focused on a
marked window that leaves its output's visible workspace moves to that
window's close-successor among the windows that stay, or has its focus
cleared when none is left (see refocus-after-close)."
  (let ((marked (marked-windows)))
    (if (null marked)
        (message "no marked windows")
        (flet ((leaves-view-focused-p (win)
                 (and (window-focused-p win)
                      (window-output win)
                      (eql (window-workspace win)
                           (current-workspace (window-output win)))
                      (not (eql workspace (window-workspace win))))))
          (let* ((live (remove-if-not (lambda (win)
                                        (gethash (window-proxy win) *windows*))
                                      marked))
                 (focused (remove-if-not #'leaves-view-focused-p live)))
            ;; Unfocused windows leave first, so no successor is a
            ;; window that is about to leave too
            (dolist (win (set-difference live focused :test #'eq))
              (move-window-to-workspace win workspace))
            (dolist (win focused)
              (refocus-after-close win)
              (move-window-to-workspace win workspace)))
          (clear-window-marks)
          (message "~D moved to workspace ~D"
                   (length marked) (workspace-to-display workspace))))))

;;; --- Window rules ---
;;;
;;; Configure applications to open on specific workspaces, optionally
;;; switching the output's layout and following the window there.
;;; Rules live in the config and match a regex against the window's
;;; app-id (default) or title:
;;;
;;;   (rhizome:configure
;;;     '(:window-rules ((:match "vivaldi" :workspace 2 :follow t)
;;;                      (:match "emacs" :workspace 3 :layout :monocle)
;;;                      (:match "gimp" :float t)
;;;                      (:match "steam" :output 2))))

(defun window-rule-matches-p (win rule)
  "Whether WIN matches RULE's :wse expression (if given), else its
:match regex."
  (let ((wse (getf rule :wse)))
    (if wse
        (wse-matches-p win wse)
        (let* ((pattern (getf rule :match))
               (key (getf rule :key :app-id))
               (candidates
                 (case key
                   (:app-id (list (window-app-id win)))
                   (:title (list (window-title win)))
                   (:identifier (list (window-identifier win)))
                   (:any (list (window-app-id win) (window-title win)))
                   (t (list (window-app-id win))))))
              (and pattern
                   (some (lambda (candidate)
                           (and candidate
                                (cl-ppcre:scan (concatenate 'string
                                                            "(?i)" pattern)
                                               candidate)))
                         candidates))))))

(defun all-outputs-sorted ()
  "Outputs in stable left-to-right, top-to-bottom order."
  (sort (all-outputs)
        #'<
        :key (lambda (o) (+ (* (output-y o) 65536) (output-x o)))))

(defun apply-window-rule-layout (win layout-name)
  "Give the workspace WIN is on the layout LAYOUT-NAME, for a window
rule's :layout. The output is WIN's own, else find-output-for-window's;
the workspace is WIN's own, else that output's current one. A WIN with
no output or workspace yet is stamped with them first, so it takes a
frame in the rebuilt tree. Does nothing when LAYOUT-NAME is not a
defined layout. Leaves the frames alone when the workspace shows the
scroll ribbon or already has that layout set: rules fire on every title
change."
  (let* ((output (or (window-output win) (find-output-for-window win)))
         (workspace (and output
                         (or (window-workspace win)
                             (current-workspace output)))))
    (when (and output (gethash layout-name *layouts*))
      (unless (window-output win)
        (setf (window-output win) output))
      (unless (window-workspace win)
        (assign-window-workspace win workspace))
      (unless (or (scroll-workspace-p output workspace)
                  (eq (gethash (frame-key output workspace)
                               *workspace-layouts*)
                      layout-name))
        (apply-layout-to-workspace output workspace layout-name)
        (when (eql workspace (current-workspace output))
          (run-hook :layout-changed output layout-name))))))

(defvar *window-rules-applied* (make-hash-table :test 'eq :weakness :key)
  "Window -> the rule applied to it. A rule applies once per window:
river resends app-id and title, and clients retitle at will.")

(defun apply-window-rules (win)
  "Apply the first matching window rule to WIN, once per window:
assign its workspace or output, optionally give its workspace a
layout (see apply-window-rule-layout) and/or follow the window.
Returns the matched rule, or NIL once a rule has applied to WIN.
A :workspace rule from 1 to *WORKSPACE-COUNT* also sets the output
(the :output rule's, else the one find-output-for-window returns),
so the manage pass keeps the workspace instead of adopting the
window onto the one showing; a :workspace outside that range is
ignored. On a workspace its output is not showing, a tiled window
joins that workspace's frame tree hidden and focus stays put;
:follow switches the output there and focuses the window."
  (when (gethash win *window-rules-applied*)
    (return-from apply-window-rules nil))
  (dolist (rule (config-get '(:window-rules)))
    (when (window-rule-matches-p win rule)
      (setf (gethash win *window-rules-applied*) rule)
      (let ((workspace (getf rule :workspace))
            (layout (getf rule :layout))
            (follow (getf rule :follow))
            (float (getf rule :float))
            (fullscreen (getf rule :fullscreen))
            (output-spec (getf rule :output)))
        (when float
          ;; GIMP-style: never in the tiling (see floating.lisp)
          (float-window win))
        (when fullscreen
          ;; Fullscreen covers layer-shell bars (wlr-layer-shell puts
          ;; fullscreen above TOP) — screenshot selectors etc. The
          ;; request itself is flushed by the manage pass
          ;; (flush-fullscreen-requests); rules fire on events, so
          ;; never send it directly.
          (unless (window-fullscreen-p win)
            (setf (window-fullscreen-p win) t)
            (pushnew win *pending-fullscreen-requests*)))
        (when output-spec
          (let ((target
                  (etypecase output-spec
                    (integer
                     ;; 1-based index into the sorted outputs
                     (nth (1- output-spec) (all-outputs-sorted)))
                    (string
                     ;; the output's CONNECTOR name, e.g. "eDP-2" -
                     ;; resolved through the output-management heads;
                     ;; the raw wl_output name is a registry number
                     ;; (#32). Connector names survive output
                     ;; reordering and replug; indices do not
                     (find output-spec (all-outputs-sorted)
                           :key #'output-connector-name
                           :test #'string=)))))
            (when target
              (setf (window-output win) target))))
        (when workspace
          ;; :workspace is a display number or a name
          (setf workspace (window-rule-workspace win workspace)))
        (when (and workspace (<= 1 workspace (workspace-count (or (window-output win) (find-output-for-window win)))))
          (let ((out (or (window-output win) (find-output-for-window win))))
            ;; Leave any tree the window already joined
            (unless (and (eql (window-workspace win) workspace)
                         (eq (window-output win) out))
              (frame-remove-window win))
            (when out
              (setf (window-output win) out))
            (assign-window-workspace win workspace)
            (setf (window-minimized-p win) nil)
            (when (and out
                       (not follow)
                       (not (eql workspace (current-workspace out))))
              ;; Not showing: join its tree now, hidden by the render
              ;; pass, and leave the seats' focus where it is
              (when (eq *pending-autofocus* win)
                (setf *pending-autofocus* nil))
              (unless (or (window-floating-p win)
                          (window-frame win)
                          (floating-workspace-p out workspace)
                          (scroll-workspace-p out workspace))
                (frame-adopt-window win out workspace)))))
        ;; :layout and :follow act on the output the window opens on

        (when layout
          (apply-window-rule-layout win (find-layout-symbol layout)))
        (when (and follow workspace)
          (let ((out (or (window-output win) (find-output-for-window win))))
            (when out
              (switch-workspace workspace out))))
        (request-manage-dirty)
        (format t "~&; Rhizome: window rule ~S applied to ~A~%"
                rule (or (window-app-id win) (window-title win) win))
        (return rule)))))

(defun find-layout-symbol (layout)
  "Normalize a rule's :layout value (keyword or string) to a layout name."
  (typecase layout
    (string (intern (string-upcase layout) :keyword))
    (t layout)))

;;; --- Window state persistence (identifier-based) ---
;;;
;;; river v4 gives each window a stable identifier, sent once at
;;; creation. Rhizome remembers where such windows were placed
;;; (workspace, floating state) and restores the placement after a
;;; WM restart or relogin — the "rules survive restarts" mechanism.
;;; Config rules still win: restore runs first, rules second.

(defparameter *window-state* (make-hash-table :test 'equal)
  "Identifier → plist (:workspace N :float T) for remembered
windows. DEFVAR: reloading this file must not forget placements.")

(defparameter *window-state-path* nil
  "Where the remembered window placements live, or NIL for
window-state.sexp in the state directory. LET-bindable for tests.")

(defun window-state-path ()
  "Pathname of the remembered window placements file."
  (or *window-state-path*
      (merge-pathnames #P"window-state.sexp" (state-directory))))

(defun window-state-changed-p ()
  "Whether (:window-state :enabled) is on."
  (config-getf '(:window-state) :enabled :default t))

(defun save-window-state ()
  "Persist remembered placements (atomic write, like the snapshot)."
  (when (window-state-changed-p)
    (handler-case
        (let ((entries
                (loop for id being the hash-keys of *window-state*
                      collect (cons id (gethash id *window-state*)))))
          (ensure-directories-exist (window-state-path))
          (with-open-file (s (window-state-path)
                             :direction :output :if-exists :supersede)
            (write entries :stream s)))
      (error (e)
        (format t "~&; Rhizome: window state save failed: ~A~%" e)))))

(defun load-window-state ()
  "Load remembered placements. Missing file = nothing remembered."
  (when (window-state-changed-p)
    (handler-case
        (when (probe-file (window-state-path))
          (clrhash *window-state*)
          (with-open-file (s (window-state-path))
            (dolist (entry (read s))
              (setf (gethash (car entry) *window-state*) (cdr entry)))))
      (error (e)
        (format t "~&; Rhizome: window state load failed: ~A~%" e)))))

(defun window-output-connector-name (win)
  "The connector name of WIN's output (OUTPUT-CONNECTOR-NAME), or NIL.
A name taken from a matching output-management head names the same
head after a WM or river restart. When no head matches, the name is
the wl_output name as a string, such as \"61\", which after a river
restart can name another output."
  (output-connector-name (window-output win)))

(defun remember-window-state (win)
  "Record WIN's placement under its identifier (v4 windows only).
Called when the window closes — one hook point captures both the
final workspace and the floating state."
  (when (and (window-identifier win) (window-state-changed-p))
    (setf (gethash (window-identifier win) *window-state*)
          (list :workspace (window-workspace win)
                :output (window-output-connector-name win)
                :float (window-floating-p win)))
    (save-window-state)))

(defun restore-window-output (win output-name)
  "Put WIN on the registered output whose connector name is OUTPUT-NAME.
With no such output, WIN keeps its registered output, else takes the
current output; a numeric OUTPUT-NAME from an older file counts as no
such output. WIN leaves the frame it holds when its output changes.
Return the output WIN ends on, or NIL when no output exists."
  (let* ((own (and (live-output-p (window-output win)) (window-output win)))
         (target (or (find-output-by-connector output-name)
                     own
                     (current-output))))
    (when (and target (not (eq target (window-output win))))
      (frame-remove-window win)
      (setf (window-output win) target))
    target))

(defun restore-window-state (win)
  "Restore WIN's remembered placement, if any. Runs before config
rules so explicit rules override what was remembered. The output
is stamped too: without it the manage pass treats the window as
unassigned and re-adopts it onto the CURRENT workspace — the
takeover/relogin clustering bug."
  (when (and (window-identifier win) (window-state-changed-p))
    (let ((state (gethash (window-identifier win) *window-state*)))
      (when state
        (when (and (getf state :float)
                   (not (window-floating-p win)))
          (float-window win :animate nil))
        (when (getf state :workspace)
          ;; Stamp the output so the manage pass adopts the window
          ;; onto ITS remembered output and workspace; the workspace
          ;; is fitted to the output WIN ends on
          (let ((output (restore-window-output win (getf state :output))))
            (assign-window-workspace
              win (fit-saved-workspace (getf state :workspace)
                                       (or output (first (all-outputs))))))
          (setf (window-minimized-p win) nil))
        (request-manage-dirty)
        (format t "~&; Rhizome: restored placement for ~A (workspace ~A)~%"
                (window-identifier win) (getf state :workspace))))))
