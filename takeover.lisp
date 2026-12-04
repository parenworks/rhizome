;;; WM hot-swap: takeover state for the river stop/finished handoff
;;;
;;; detach-wm (session.lisp) completes river's stop/finished
;;; handshake and exits; a supervisor loop in river-init relaunches
;;; rhizome; the fresh WM binds (river re-registers every output,
;;; seat, and window with their stable identifiers) and THIS module
;;; puts the session back: per-window placements, per-output
;;; current workspaces, per-workspace frame trees, and focus.
;;;
;;; Numbers are TRANSLATION KEYS, not identities: river may
;;; re-register windows in a different order after the swap, so
;;; the new WM assigns different numbers — trees are rewritten
;;; through the identifier → old-number → new-number map before
;;; restore. The takeover file is consumed (deleted) once applied:
;;; a later fresh boot must not resurrect stale session state.

(in-package #:rhizome)

(defparameter *takeover-state-path* nil
  "Where the hot-swap session state lives, or NIL for takeover.sexp in
the state directory. LET-bindable for tests.")

(defun takeover-state-path ()
  "Pathname of the hot-swap session state file."
  (or *takeover-state-path*
      (merge-pathnames #P"takeover.sexp" (state-directory))))

(defvar *takeover-state* nil
  "The loaded takeover state, or NIL (fresh boot / consumed).")

(defvar *takeover-manage-passes* 0
  "Manage passes seen while waiting for takeover windows to
settle — bounds the wait when some windows never return.")

(defparameter *output-name-pass-limit* 20
  "Manage passes a saved output may wait for its connector name before
restore gives up on it. Bounds the wait when the output manager never
names a head.")

(defparameter *output-name-wait-seconds* 2
  "Seconds after the first manage pass of a takeover that restore waits
for windows to re-register and for connector names. Each wait also
ends on a pass count, whichever comes first: more than 5 passes for
windows (TAKEOVER-SETTLED-P), *OUTPUT-NAME-PASS-LIMIT* for connector
names. An idle session runs no manage passes, so the main loop
requests one once this time is up (TAKEOVER-WAIT-DRAIN).")

(defvar *takeover-wait-start* nil
  "Internal real time of the first manage pass of the takeover now
waiting, or NIL before that pass.")

;;; --- Writing (the outgoing WM, at detach) ---

(defun frame-tree-has-windows (tree)
  "Whether TREE's frames hold any window at all (empty workspaces
are not worth serializing)."
  (labels ((walk (frame)
             (if (frame-first-child frame)
                 (or (walk (frame-first-child frame))
                     (walk (frame-second-child frame)))
                 (and (frame-windows frame) t))))
    (and tree (walk tree))))

(defun takeover-output-name (output)
  "The key a takeover file records OUTPUT under: its connector name,
or its wl_output name, kept an integer, when OUTPUT matches no head.
River keeps wl_output names across a WM swap, so FIND-SAVED-OUTPUT
finds OUTPUT by it; the integer holds for one river session only and
never matches a connector name. NIL when OUTPUT is NIL."
  (when output
    (or (output-head-name output)
        (output-wl-output-name output))))

(defun takeover-window-entry (win)
  "WIN's takeover entry, keyed by its stable identifier. :output is
the key TAKEOVER-OUTPUT-NAME records WIN's output under.
:fullscreen is true when WIN is fullscreen."
  (cons (window-identifier win)
        (list :workspace (window-workspace win)
              :output (takeover-output-name (window-output win))
              :fullscreen (window-fullscreen-p win)
              :float (window-floating-p win)
              :float-x (window-float-x win)
              :float-y (window-float-y win)
              :float-width (window-float-width win)
              :float-height (window-float-height win)
              :minimized (window-minimized-p win)
              :number (window-number win))))

(defun write-takeover-state ()
  "Serialize the whole session for the successor WM. Called from
detach-wm BEFORE the stop request — windows still exist, so
geometry and trees are live values."
  (let ((state
          (list
            :outputs
            (loop for out in (all-outputs-sorted)
                  for name = (takeover-output-name out)
                  when name
                    collect (cons name (gethash out *output-workspace*)))
            :windows
            (loop for win in (all-windows)
                  when (window-identifier win)
                    collect (takeover-window-entry win))
            :focused
            (let ((f (find-if #'window-focused-p (all-windows))))
              (and f (window-identifier f)))
            :trees
            (loop for out in (all-outputs-sorted)
                  for name = (takeover-output-name out)
                  when name
                    append (loop for ws from 1 to (workspace-count out)
                                 for tree = (ignore-errors
                                              (frame-tree-for out ws))
                                 when (and tree
                                           (frame-tree-has-windows tree))
                                   collect (cons (cons name ws)
                                                 (frame-tree-to-sexp tree)))))))
    (handler-case
        (let ((path (takeover-state-path)))
          (ensure-directories-exist path)
          ;; atomic: write beside, rename over (SBCL's rename-file
          ;; does not overwrite — delete the old target first)
          (let ((tmp (merge-pathnames "takeover.sexp.tmp" path)))
            (with-open-file (s tmp :direction :output
                               :if-exists :supersede)
              (write state :stream s :readably t))
            (when (probe-file path)
              (delete-file path))
            (rename-file tmp path))
          (format t "~&; Rhizome: takeover state written (~D windows)~%"
                  (length (getf state :windows))))
      (error (e)
        (format t "~&; Rhizome: takeover state write failed: ~A~%" e)))))

;;; --- Loading (the incoming WM, at boot) ---

(defun load-takeover-state ()
  "Read the takeover file at boot. Missing or unreadable means a
fresh boot (or a crash) — normal behavior, no takeover."
  (setf *takeover-state* nil
        *takeover-manage-passes* 0
        *takeover-wait-start* nil)
  (handler-case
      (when (probe-file (takeover-state-path))
        (with-open-file (s (takeover-state-path))
          (setf *takeover-state* (read s)))
        (format t "~&; Rhizome: takeover state found (~D windows) — hot swap~%"
                (length (getf *takeover-state* :windows))))
    (error (e)
      (format t "~&; Rhizome: takeover state unreadable: ~A~%" e)
      (setf *takeover-state* nil))))

(defun consume-takeover-state ()
  "Forget the takeover entirely — applied, or too old to matter.
The file is deleted so a later fresh boot sees nothing."
  (setf *takeover-state* nil
        *takeover-manage-passes* 0
        *takeover-wait-start* nil)
  (ignore-errors (delete-file (takeover-state-path))))

(defun saved-outputs-awaited-p ()
  "True while a takeover is unapplied, so a restore may still be
waiting on connector names."
  (and *takeover-state* t))

(defun find-output-by-wl-name (name)
  "The output whose wl_output global name is NAME, or NIL. The name
holds for the life of one river session only."
  (find name (loop for out being the hash-values of *outputs*
                   collect out)
        :key #'output-wl-output-name :test #'equal))

(defun find-saved-output (key)
  "The registered output a takeover :outputs or :trees KEY names, or
NIL. A string KEY is a connector name (FIND-OUTPUT-BY-CONNECTOR). An
integer KEY is a wl_output global name, as older files record it
(FIND-OUTPUT-BY-WL-NAME); river keeps those names across a WM swap."
  (if (integerp key)
      (find-output-by-wl-name key)
      (find-output-by-connector key)))

(defun takeover-tree-numbers (sexp)
  "The window numbers a dumped frame tree SEXP holds, in frame order."
  (if (eq (first sexp) :frame)
      (copy-list (cddr sexp))
      (append (takeover-tree-numbers (fourth sexp))
              (takeover-tree-numbers (fifth sexp)))))

(defun takeover-entry-output (entry)
  "The output key takeover ENTRY was saved under: its :output, or, for
an entry with none, as older files write them, the key of the saved
tree that holds its :number. NIL when neither names one."
  (or (getf entry :output)
      (let ((number (getf entry :number)))
        (and number
             (car (car (find-if (lambda (tree-entry)
                                  (member number
                                          (takeover-tree-numbers
                                           (cdr tree-entry))))
                                (getf *takeover-state* :trees))))))))

(defun takeover-restore-output-workspaces ()
  "Boot-time: put every output back on the workspace it was
showing, before the first layout renders. Missing outputs (a
monitor unplugged mid-swap) are skipped."
  (when *takeover-state*
    (dolist (pair (getf *takeover-state* :outputs))
      (let ((out (find-saved-output (car pair))))
        (when (and out (integerp (cdr pair)) (<= 1 (cdr pair)))
          (setf (gethash out *output-workspace*)
                (fit-saved-workspace (cdr pair) out))
          (format t "~&; Rhizome: takeover: output ~A → workspace ~D~%"
                  (car pair) (cdr pair)))))))

(defun restore-takeover-output (win key)
  "Put WIN on the output takeover KEY names (FIND-SAVED-OUTPUT), as
RESTORE-WINDOW-OUTPUT does for a connector name. Return the output
WIN ends on."
  (let ((output (find-saved-output key)))
    (restore-window-output win (and output (output-connector-name output)))))

(defun on-saved-output-p (win key)
  "True when WIN is on the output takeover KEY names
(FIND-SAVED-OUTPUT); a connector name compares without case."
  (let ((output (find-saved-output key)))
    (and output (eq output (window-output win)) t)))

(defun takeover-float-keeps-position-p (entry output)
  "True when takeover ENTRY carries a saved float position that belongs
to OUTPUT: OUTPUT is the saved output, or the centre of the saved
rectangle lies on OUTPUT."
  (let ((x (getf entry :float-x))
        (y (getf entry :float-y)))
    (and x y output
         (or (eq output (find-saved-output (takeover-entry-output entry)))
             (let ((cx (+ x (floor (or (getf entry :float-width) 0) 2)))
                   (cy (+ y (floor (or (getf entry :float-height) 0) 2))))
               (and (<= (output-x output) cx)
                    (< cx (+ (output-x output) (output-width output)))
                    (<= (output-y output) cy)
                    (< cy (+ (output-y output) (output-height output)))))))))

(defun centre-float-on-output (win output)
  "Centre WIN's float rectangle on OUTPUT. Does nothing when OUTPUT is
NIL or WIN's float size is unknown."
  (let ((width (window-float-width win))
        (height (window-float-height win)))
    (when (and output width height)
      (setf (window-float-x win)
            (+ (output-x output) (floor (- (output-width output) width) 2))
            (window-float-y win)
            (+ (output-y output) (floor (- (output-height output) height) 2))))))

(defun restore-takeover-placement (win)
  "Per-window restore, called from the :identifier handler AFTER
the remembered placements and config rules (the live session
arrangement wins over both). Applies workspace, floating
geometry, minimized state, and fullscreen. The recorded output wins
when it is registered; see RESTORE-TAKEOVER-OUTPUT. A float with a
saved position keeps it and skips first placement when it lands on
the output the position belongs to (TAKEOVER-FLOAT-KEEPS-POSITION-P);
otherwise it is centred on the output it lands on and placed as a new
float, as is one without a saved position. WIN takes no autofocus on
map: the focus saved in the takeover state stands. Logs the saved
output, marked pending while WIN is not yet on it."
  (when (and *takeover-state* (window-identifier win))
    (let* ((entry (cdr (assoc (window-identifier win)
                               (getf *takeover-state* :windows)
                               :test #'equal))))
      (when entry
        (handler-case
            (let ((saved (takeover-entry-output entry)))
              ;; APPLY-TAKEOVER-TREES restores the saved focus; an
              ;; autofocus on map would take it once WIN shows
              (when (eq *pending-autofocus* win)
                (setf *pending-autofocus* nil))
              ;; Stamp the output so the manage pass adopts the
              ;; window onto its remembered output and workspace,
              ;; not the current ones
              (restore-takeover-output win saved)
              (when (and (integerp (getf entry :workspace))
                         (<= 1 (getf entry :workspace)))
                (assign-window-workspace
                  win (fit-saved-workspace
                       (getf entry :workspace) (window-output win)
                       ;; While heads are unnamed, settle fits it
                       ;; again and logs any clamp that still applies
                       (not (and *output-manager*
                                 (output-names-pending-p))))))
              (when (getf entry :minimized)
                (setf (window-minimized-p win) t))
              (when (getf entry :float)
                (unless (window-floating-p win)
                  (float-window win :animate nil))
                (when (getf entry :float-width)
                  (setf (window-float-width win) (getf entry :float-width)))
                (when (getf entry :float-height)
                  (setf (window-float-height win) (getf entry :float-height)))
                (cond ((takeover-float-keeps-position-p entry (window-output win))
                       ;; A saved position supersedes first placement
                       ;; (FLOAT-PLACE-NEW), which would centre the window
                       (setf (window-float-x win) (getf entry :float-x)
                             (window-float-y win) (getf entry :float-y))
                       (remhash win *float-centre-pending*))
                      ((and (getf entry :float-x) (getf entry :float-y))
                       ;; The saved position belongs to another output:
                       ;; centre WIN on the output it landed on until
                       ;; first placement, so no render moves it to
                       ;; the output under the saved position
                       (centre-float-on-output win (window-output win))
                       (setf (gethash win *float-centre-pending*) t))))
              ;; Fullscreen only once WIN is on its recorded output;
              ;; APPLY-TAKEOVER-TREES requests it for the rest
              (when (and (getf entry :fullscreen)
                         (not (window-fullscreen-p win))
                         (on-saved-output-p win saved))
                (queue-fullscreen-request win t))
              (request-manage-dirty)
              (format t "~&; Rhizome: takeover: ~A → output ~A~:[~; (pending)~] workspace ~A~%"
                      (window-identifier win)
                      (or saved (window-output-connector-name win))
                      (and saved (not (on-saved-output-p win saved)))
                      (getf entry :workspace)))
          (error (e)
            (format t "~&; Rhizome: takeover placement failed: ~A~%" e)))))))

;;; --- Settle detection and tree/focus application ---

(defun takeover-unresolved-connectors ()
  "The connector names the takeover state records, for outputs,
windows and trees, that resolve to no registered output, without
duplicates. Non-string names from older files are ignored."
  (let ((names (append (mapcar #'car (getf *takeover-state* :outputs))
                       (loop for pair in (getf *takeover-state* :windows)
                             collect (getf (cdr pair) :output))
                       (mapcar #'caar (getf *takeover-state* :trees)))))
    (remove-duplicates
     (remove-if (lambda (name)
                  (or (not (stringp name))
                      (find-output-by-connector name)))
                names)
     :test #'equal :from-end t)))

(defun takeover-wait-expired-p ()
  "True once *OUTPUT-NAME-WAIT-SECONDS* have passed since the first
manage pass of the takeover now waiting."
  (and *takeover-wait-start*
       (>= (- (get-internal-real-time) *takeover-wait-start*)
           (* *output-name-wait-seconds* internal-time-units-per-second))))

(defun takeover-settled-p ()
  "Whether the takeover can be applied: every takeover window has
re-registered (or more than 5 manage passes went by; windows closed
during the gap never return), and every output the state names by
connector name resolves. An integer key, a wl_output name, never holds
the wait: FIND-SAVED-OUTPUT resolves it by that name, and
TAKEOVER-UNRESOLVED-CONNECTORS skips it. An output that does not
resolve is waited for while an output manager is bound and connector
names are not yet known, for at most *OUTPUT-NAME-PASS-LIMIT* passes.
Either wait ends once *OUTPUT-NAME-WAIT-SECONDS* have passed since the
first pass. Settling with an output unresolved logs its connector
name."
  (when (= (incf *takeover-manage-passes*) 1)
    (setf *takeover-wait-start* (get-internal-real-time)))
  (let ((ids (loop for pair in (getf *takeover-state* :windows)
                   collect (car pair)))
        (expired (takeover-wait-expired-p)))
    ;; 5 passes is enough: phantom IDs (stale files, test
    ;; windows that no longer exist) will never re-register, and
    ;; 30 passes of waiting on them meant stale state lingered
    ;; across WM restarts — placing windows on the wrong
    ;; workspace (the 2026-11-04 MOD+D bug)
    (when (or (> *takeover-manage-passes* 5)
              expired
              (every (lambda (id)
                       (find id (loop for w being the hash-values of *windows*
                                      when (window-identifier w)
                                        collect (window-identifier w))
                             :test #'equal))
                     ids))
      (let ((unresolved (takeover-unresolved-connectors)))
        (cond ((null unresolved) t)
              ;; With no output manager no head is ever named
              ((or (null *output-manager*) (not (output-names-pending-p)))
               (format t "~&; Rhizome: takeover: no output ~{~A~^, ~}~%"
                       unresolved)
               t)
              ((or expired
                   (> *takeover-manage-passes* *output-name-pass-limit*))
               (format t "~&; Rhizome: takeover: outputs unresolved ~:[after ~D passes~;when time ran out~*~]: ~{~A~^, ~}~%"
                       expired (1- *takeover-manage-passes*) unresolved)
               t))))))

(defun takeover-manage-pass ()
  "The takeover step of a manage pass: apply the waiting takeover once
it has settled (TAKEOVER-SETTLED-P). An error abandons the takeover:
it is logged and the state consumed, so no later pass retries it. A
manage pass is then requested for the windows already placed."
  (when *takeover-state*
    (handler-case
        (when (takeover-settled-p)
          (apply-takeover-trees))
      (error (e)
        (format t "~&; Rhizome: takeover abandoned: ~A~%" e)
        (consume-takeover-state)
        (request-manage-dirty)))))

(defun takeover-wait-drain ()
  "Request a manage pass when a takeover is still unapplied past
*OUTPUT-NAME-WAIT-SECONDS* and none is pending, so an idle session
still settles it. Called once per main-loop iteration."
  (when (and *takeover-state*
             *wm-proxy*
             (not *pending-manage*)
             (takeover-wait-expired-p))
    (request-manage-dirty)))

(defun translate-tree-numbers (sexp number-map)
  "Rewrite a dump sexp's window numbers through NUMBER-MAP
(old-number → new-number). Windows the map doesn't know (closed
during the gap) are dropped from their frames; restore skips
them anyway, but dropping keeps the trees honest. A split's trailing
options, such as the :user mark, carry through unchanged."
  (flet ((map-nums (nums)
           (loop for n in nums
                 for new = (gethash n number-map)
                 when new collect new)))
    (if (eq (first sexp) :frame)
        (list* :frame (second sexp)
               (map-nums (cddr sexp)))
        (list* :split (second sexp) (third sexp)
               (translate-tree-numbers (fourth sexp) number-map)
               (translate-tree-numbers (fifth sexp) number-map)
               (nthcdr 5 sexp)))))

(defun settle-takeover-window (win entry)
  "Put WIN, restored from takeover ENTRY, on its saved output once the
takeover settles, and fit its saved workspace to the output it ends
on: the per-screen count there, not the count of the output it
arrived on. When the saved output is still unresolved, because its
head is gone or the wait ran out before the head was named, WIN keeps
its output. WIN leaves the frame it holds when its workspace changes.
A float that moves here onto the output its saved position belongs to
takes that position. Return true when WIN ends on its saved output."
  (let ((saved (takeover-entry-output entry))
        (workspace (getf entry :workspace))
        (before (window-output win)))
    (when saved
      (restore-takeover-output win saved))
    (let ((output (window-output win)))
      (when (and output (integerp workspace) (<= 1 workspace))
        (let ((fitted (fit-saved-workspace workspace output)))
          (unless (eql fitted (window-workspace win))
            (frame-remove-window win)
            (assign-window-workspace win fitted))))
      (when (and (window-floating-p win)
                 (not (eq output before))
                 (takeover-float-keeps-position-p entry output))
        (setf (window-float-x win) (getf entry :float-x)
              (window-float-y win) (getf entry :float-y))
        (remhash win *float-centre-pending*))
      (on-saved-output-p win saved))))

(defun apply-takeover-trees ()
  "The settled moment: rebuild every workspace's frame tree and restore
focus, then consume the takeover state. A recorded fullscreen window
back on its recorded output, and not yet fullscreen, gets a
fullscreen request; one that settles elsewhere, because its head is
gone or was still unnamed when the wait ran out, stays windowed. When
the saved focused window did not return, or none was saved, and no
seat holds a focused window, the window WORKSPACE-FOCUS-TARGET names
for the current output takes focus."
  (when *takeover-state*
    ;; Heads unnamed at boot may be named by now. A head can still be
    ;; unnamed when the wait ends or with no output manager; an output
    ;; saved under that head's connector name is then skipped
    (takeover-restore-output-workspaces)
    (let ((number-map (make-hash-table)))
      ;; old-number → new-number, through identifiers. A window whose
      ;; output was not yet registered when it re-registered moves to
      ;; it now, on its saved workspace, so its tree below finds it.
      (loop for pair in (getf *takeover-state* :windows)
            for id = (car pair)
            for old-number = (getf (cdr pair) :number)
            for win = (find id (loop for w being the hash-values of *windows*
                                     when (window-identifier w)
                                       collect w)
                             :key #'window-identifier :test #'equal)
            for on-saved-output = (and win
                                       (settle-takeover-window win (cdr pair)))
            ;; Only on the recorded head: fullscreen on a fallback head
            ;; would push that head's fullscreen window out of it
            when (and on-saved-output (getf (cdr pair) :fullscreen)
                      (not (window-fullscreen-p win)))
              do (queue-fullscreen-request win t)
            when (and old-number win)
              do (setf (gethash old-number number-map)
                       (window-number win)))
      (dolist (tree-entry (getf *takeover-state* :trees))
        (let* ((key (car tree-entry))
               (out (find-saved-output (car key)))
               (ws (cdr key)))
          (unless out
            (format t "~&; Rhizome: takeover tree skipped: no output ~A~%"
                    (car key)))
          (when (and out ws)
            (handler-case
                (progn
                  (restore-workspace-from-sexp
                    out ws (translate-tree-numbers (cdr tree-entry)
                                                   number-map))
                  (format t "~&; Rhizome: takeover: tree restored ~A ws ~D~%"
                          (car key) ws))
              (error (e)
                (format t "~&; Rhizome: takeover tree restore failed: ~A~%"
                        e))))))
      ;; Focus the remembered window, if it returned; else, when no
      ;; seat holds focus, the window a workspace switch would focus
      ;; on the current output. Restored windows take no autofocus,
      ;; so without this nothing has focus
      (let* ((focused-id (getf *takeover-state* :focused))
             (win (or (and focused-id
                           (find focused-id
                                 (loop for w being the hash-values of *windows*
                                       when (window-identifier w)
                                         collect w)
                                 :key #'window-identifier :test #'equal))
                      (let ((output (current-output)))
                        (and output
                             (notany (lambda (seat)
                                       (let ((held (seat-focused-window seat)))
                                         (and held
                                              (gethash (window-proxy held)
                                                       *windows*))))
                                     (all-seats))
                             (workspace-focus-target
                              output (current-workspace output)))))))
        (when win
          (dolist (seat (all-seats))
            (focus-window win seat))))
      (request-manage-dirty)
      (consume-takeover-state)
      (format t "~&; Rhizome: takeover complete~%"))))
