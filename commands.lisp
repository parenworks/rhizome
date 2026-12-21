;;; Command dispatch for Rhizome
;;;
;;; Commands can be triggered by:
;;;   - Keyboard bindings (via river-xkb-bindings-v1, future)
;;;   - Pointer bindings (via river_seat_v1.get_pointer_binding)
;;;   - The REPL (via SLY - the StumpWM way)
;;;
;;; From the REPL:
;;;   (rhizome:execute-command output :focus-next nil)
;;;   (rhizome:execute-command output :switch-layout '("even"))

(in-package #:rhizome)

(defvar *command-table* (make-hash-table)
  "Maps command keywords to handler functions.")

(defvar *command-docs* (make-hash-table)
  "Maps command keywords to their docstrings (describe-command).")

(defmacro define-command (name (output args) &body body)
  "Register a handler under NAME (a keyword) for execute-command, the
IPC dispatcher, and the command palette. The handler takes OUTPUT and
ARGS, a list of the arguments as strings or integers, and its value is
the command's reply. A leading docstring in BODY is the text
describe-command shows. Redefining NAME replaces the handler and the
docstring."
  (let ((doc (and (stringp (first body)) (rest body) (first body))))
    `(progn
       (setf (gethash ,name *command-table*)
             (lambda (,output ,args)
               ,@body))
       ,(if doc
            `(setf (gethash ,name *command-docs*) ,doc)
            `(remhash ,name *command-docs*))
       ,name)))

(defvar *command-aliases* (make-hash-table)
  "Maps alias keywords to the command keywords they run.")

(defun command-alias-target (name)
  "Return the command keyword the alias NAME (a keyword) runs, or NIL."
  (values (gethash name *command-aliases*)))

(defun find-command (name)
  "Return the handler registered under NAME (a keyword), else the
handler of the command the alias NAME runs, else NIL. A command name
takes precedence over an alias of the same name."
  (values (or (gethash name *command-table*)
              (let ((target (command-alias-target name)))
                (and target (gethash target *command-table*))))))

(defun define-command-alias (alias command)
  "Make ALIAS (a keyword) run COMMAND (a keyword) at execute-command,
the IPC dispatcher, and the command palette. Return ALIAS. Redefining
ALIAS replaces its command. Signal an error when ALIAS names a
registered command: a registered command name always runs that
command."
  (check-type alias keyword)
  (check-type command keyword)
  (when (gethash alias *command-table*)
    (error "alias ~(~A~) names a registered command" alias))
  (setf (gethash alias *command-aliases*) command)
  alias)

(defun command-alias-names ()
  "Return the alias names (keywords), sorted by name."
  (sort (loop for k being the hash-keys of *command-aliases* collect k)
        #'string<))

(defun canonical-command-name (name)
  "Return the command keyword NAME runs: NAME when it is a registered
command or no alias, else the command the alias NAME runs."
  (if (gethash name *command-table*)
      name
      (or (command-alias-target name) name)))

(defun command-names ()
  "Return the registered command names (keywords), sorted by name."
  (sort (loop for k being the hash-keys of *command-table* collect k)
        #'string<))

(defun execute-command (output command args)
  "Run the handler registered under COMMAND (a keyword) with OUTPUT and
ARGS and return its value. An unknown COMMAND is logged and returns NIL."
  (let ((handler (find-command command)))
    (if handler
        (funcall handler output args)
        (format t "~&; Rhizome: unknown command ~A~%" command))))

(defvar *rest-of-line-commands* nil
  "Commands that take the rest of an IPC command line as one string
argument, spaces included, instead of one argument per word.")

;; A running WM already has this binding. Register new built-ins on
;; every load without discarding commands registered by user modules.
(dolist (name '(:wse :putsel :colon :eval :exec))
  (pushnew name *rest-of-line-commands*))

(defun command-integer-argument (arg)
  "ARG as an integer, or NIL. An integer is returned unchanged and a
string is parsed with junk allowed: IPC hands handlers integers, and
Lisp callers of execute-command may pass strings."
  (typecase arg
    (integer arg)
    (string (parse-integer arg :junk-allowed t))))

(defun command-direction-argument (arg)
  "ARG (a string or symbol, any case) as one of :left :right :up
:down, or NIL."
  (when (typep arg '(or string symbol))
    (find (string-upcase (string arg)) '(:left :right :up :down)
          :test #'string=)))

(defun describe-command-prompt ()
  "Prompt for a command name and show its documentation."
  (prompt-open "Describe command"
              :candidates
              (mapcar #'string-downcase (command-names))
              :on-complete
              (lambda (name)
                (let* ((k (find-symbol (string-upcase name) :keyword))
                       (doc (and k (gethash k *command-docs*))))
                  (if doc
                      (message "~A: ~A" name doc)
                      (message "~A: no documentation" name))))))

;;; --- Built-in commands --

(define-command :switch-layout (output args)
  "Switch to a named layout. Usage: switch-layout <name>"
  (when args
    (let ((layout-name (intern (string-upcase (first args)) :keyword)))
      (switch-layout output layout-name))))

(define-command :split-horizontal (output args)
  "Split the current frame horizontally."
  (declare (ignore args))
  (split-horizontal output)
  nil)

(define-command :split-vertical (output args)
  "Split the current frame vertically."
  (declare (ignore args))
  (split-vertical output)
  nil)

(define-command :remove-split (output args)
  "Remove the current frame split."
  (declare (ignore args))
  (remove-split output)
  nil)

(define-command :resize-split (output args)
  "Move the current split's dividing line by ARG pixels (default +30)."
  (resize-current-split output (current-workspace output)
                        (or (and args
                                 (command-integer-argument (first args)))
                            30)))

(define-command :grow-frame (output args)
  "Grow the current frame into the frame beside it. Usage: grow-frame
left|right|up|down. The neighbour must share the frame's whole edge;
its windows queue behind the shown window. A frame already covering
more than 3/4 of the screen width (left, right) or height (up, down)
grows straight to the screen edge, as grow-frame-to-edge does, and
takes the single step only when that is refused. A frame spanning the whole screen width (left, right) or height
(up, down) splits in half: the shown window moves to the half on that
side and the other half shows the next hidden window. A frame that
only touches that screen edge is left unchanged."
  (let ((direction (command-direction-argument (first args)))
        (output (or output (current-output))))
    (if direction
        (grow-current-frame output (current-workspace output) direction)
        (progn (message "grow-frame: direction must be left, right, up or down")
               nil))))

(define-command :grow-frame-to-edge (output args)
  "Grow the current frame to the screen edge, absorbing every frame in
the way. Usage: grow-frame-to-edge left|right|up|down. Their windows
queue behind the shown window. A frame already spanning the whole
screen width (left, right) or height (up, down) splits in half as
grow-frame does."
  (let ((direction (command-direction-argument (first args)))
        (output (or output (current-output))))
    (if direction
        (grow-current-frame-to-edge output (current-workspace output)
                                    direction)
        (progn (message "grow-frame-to-edge: direction must be left, right, ~
                         up or down")
               nil))))

(define-command :focus-left (output args)
  "Move frame focus left."
  (declare (ignore args))
  (focus-frame-direction output (current-workspace output) :left))

(define-command :focus-right (output args)
  "Move frame focus right."
  (declare (ignore args))
  (focus-frame-direction output (current-workspace output) :right))

(define-command :focus-up (output args)
  "Move frame focus up."
  (declare (ignore args))
  (focus-frame-direction output (current-workspace output) :up))

(define-command :focus-down (output args)
  "Move frame focus down."
  (declare (ignore args))
  (focus-frame-direction output (current-workspace output) :down))

(define-command :toggle-float (output args)
  "Float/tile the focused window (GIMP-style floats)."
  (declare (ignore output args))
  (toggle-float-focused))

(define-command :goto-last-dialog (output args)
  "Show and focus the last dialog that opened on a hidden workspace."
  (declare (ignore output args))
  (goto-last-dialog)
  nil)

(define-command :focus-next (output args)
  "Cycle to the next window in the current frame."
  (declare (ignore args))
  (focus-next output)
  nil)

(define-command :focus-previous (output args)
  "Cycle to the previous window in the current frame."
  (declare (ignore args))
  (focus-previous output)
  nil)

(define-command :fnext (output args)
  "Focus the next frame across every output: the focused output's
frames in tree order, then those of the outputs after it in screen
order (top row first, left to right within a row), wrapping. Empty
frames are included unless (:frames (:cycle-skips-empty t)) is set.
An output showing fullscreen windows has them as its only stops.
Otherwise an output showing a ribbon or a floating workspace, or the
output expose is open on, has no stop."
  (declare (ignore args))
  (focus-next-frame output)
  nil)

(define-command :fprev (output args)
  "Focus the previous frame across every output: the stops of fnext
in reverse, wrapping. Empty frames are included unless
(:frames (:cycle-skips-empty t)) is set."
  (declare (ignore args))
  (focus-previous-frame output)
  nil)

(define-command :list-layouts (output args)
  "List available layouts."
  (declare (ignore output args))
  (format t "~&; Rhizome: available layouts:~%")
  (maphash (lambda (name fn)
             (declare (ignore fn))
             (format t "~&;   ~A~%" name))
           *layouts*))

(define-command :help (output args)
  "Show available commands."
  (declare (ignore output args))
  (format t "~&; Rhizome commands:~%")
  (maphash (lambda (name fn)
             (declare (ignore fn))
             (format t "~&;   ~A~%" name))
           *command-table*))

;;; --- StumpWM quick-win commands ---

(define-command :lastmsg (output args)
  "Redisplay the most recent message (StumpWM: lastmsg)."
  (declare (ignore output args))
  (lastmsg))

(define-command :time (output args)
  "Show the current date and time (StumpWM: time)."
  (declare (ignore output args))
  (time-message))

(define-command :select-window (output args)
  "Focus the window with number N. Usage: select-window <n>"
  (when args
    (select-window-by-number (or (command-integer-argument (first args))
                                 -1))
    nil))

(define-command :pull (output args)
  "Pull the window with number N into the current frame.
Usage: pull <n>"
  (when args
    (pull-window-by-number (or (command-integer-argument (first args))
                               -1)
                           output
                           (current-workspace output))
    nil))

(define-command :pull-next (output args)
  "Pull the next hidden window into the current frame
(StumpWM: pull-hidden-next)."
  (declare (ignore args))
  (pull-hidden-next output (current-workspace output) 1)
  nil)

(define-command :pull-prev (output args)
  "Pull the previous hidden window into the current frame
(StumpWM: pull-hidden-previous)."
  (declare (ignore args))
  (pull-hidden-next output (current-workspace output) -1)
  nil)

(define-command :renumber (output args)
  "Renumber the workspace's windows from 1 (StumpWM: renumber)."
  (declare (ignore args))
  (renumber-windows output (current-workspace output))
  "renumbered")

(define-command :repack-window-numbers (output args)
  "Fill gaps in the workspace's window numbers (StumpWM: repack)."
  (declare (ignore args))
  (repack-window-numbers output (current-workspace output))
  "repacked")

(define-command :toggle-fullscreen (output args)
  "Toggle the focused window's fullscreen (StumpWM: fullscreen)."
  (declare (ignore args))
  (let ((win (find-if #'window-focused-p (all-windows))))
    (if win
        (toggle-fullscreen win)
        (message "no focused window"))
    nil))

(define-command :delete (output args)
  "Ask the focused window to close (StumpWM: delete)."
  (declare (ignore output args))
  (let ((win (find-if #'window-focused-p (all-windows))))
    (cond (win (close-window win)
               (request-manage-dirty)
               "closing")
          (t (message "no focused window")
             nil))))

(define-command :command-mode (output args)
  "Keep the prefix armed for successive commands until Escape
(StumpWM: command-mode)."
  (declare (ignore output args))
  (enter-command-mode))

(define-command :iresize (output args)
  "Interactive resize: arrows move the split until Enter/Esc
(StumpWM: iresize)."
  (declare (ignore output args))
  (enter-iresize-mode))

(define-command :mark (output args)
  "Mark/unmark the focused window for mark commands (StumpWM: mark)."
  (declare (ignore output args))
  (toggle-mark-focused))

(define-command :clear-window-marks (output args)
  "Remove every window mark (StumpWM: clear-window-marks)."
  (declare (ignore output args))
  (clear-window-marks))

(define-command :move-marked (output args)
  "Move every marked window to WORKSPACE and clear the marks
(StumpWM: gmove-marked). Usage: move-marked <workspace>"
  (when args
    (let ((ws (or (command-integer-argument (first args))
                  -1)))
      ;; WS is a display number.
      (move-marked-to-workspace (workspace-from-display ws)))))

(define-command :dump-frame (output args)
  "Save the current workspace's frame layout to a file.
Usage: dump-frame <name> (files live in frame-dumps/ in the data directory,
by default ~/.local/share/rhizome/frame-dumps/)"
  (when args
    (dump-frame output (current-workspace output)
                (frame-dump-pathname (first args)))))

(define-command :restore-frame (output args)
  "Restore a saved frame layout into the current workspace.
Usage: restore-frame <name>"
  (when args
    (let ((file (frame-dump-pathname (first args))))
      (if (probe-file file)
          (restore-frame output (current-workspace output) file)
          (message "no such dump: ~A" (first args))))))

(define-command :set-prefix-key (output args)
  "Change the prefix key at runtime (StumpWM: set-prefix-key).
Usage: set-prefix-key <spec>  e.g. set-prefix-key C-z"
  (when args
    (set-prefix-key (first args))))

(define-command :enable-minor-mode (output args)
  "Enable a minor mode: its prefix bindings take precedence.
Usage: enable-minor-mode <name>"
  (declare (ignore output))
  (when args
    (enable-minor-mode (intern (string-upcase (first args)) :keyword))))

(define-command :disable-minor-mode (output args)
  "Disable a minor mode. Usage: disable-minor-mode <name>"
  (declare (ignore output))
  (when args
    (disable-minor-mode (intern (string-upcase (first args)) :keyword))))

(define-command :list-minor-modes (output args)
  "List the enabled minor modes."
  (declare (ignore output args))
  (format nil "enabled: ~{~A~^, ~}" (enabled-minor-modes)))

(define-command :wse (output args)
  "List windows matching a selection expression.
Usage: wse <expr>  e.g. wse (:and (:app-id \"firefox\") (:float t))
or, without the outer parentheses, wse :app-id \"firefox\""
  (declare (ignore output))
  (when args
    (let* ((text (string-trim " " (princ-to-string (first args))))
           (wins (wse-windows (read-from-string
                               (if (and (plusp (length text))
                                        (char= (char text 0) #\())
                                   text
                                   (format nil "(~A)" text))))))
      (format nil "~D: ~{~A~^, ~}"
              (length wins)
              (mapcar (lambda (w) (or (window-title w)
                                      (window-app-id w) "?"))
                      wins)))))

(define-command :only (output args)
  "Collapse the workspace to a single frame (StumpWM: only)."
  (declare (ignore args))
  (frame-only output (current-workspace output)))

(define-command :scroll-toggle (output args)
  "Toggle the niri-style scroll ribbon on the current workspace."
  (declare (ignore args))
  (scroll-toggle output))

(define-command :scroll-focus-left (output args)
  "Focus the ribbon column to the left; the viewport follows."
  (declare (ignore args))
  (scroll-focus-left output))

(define-command :scroll-focus-right (output args)
  "Focus the ribbon column to the right; the viewport follows."
  (declare (ignore args))
  (scroll-focus-right output))

(define-command :scroll-viewport-left (output args)
  "Scroll the ribbon viewport left (half a screen)."
  (declare (ignore args))
  (scroll-viewport-left output))

(define-command :scroll-viewport-right (output args)
  "Scroll the ribbon viewport right (half a screen)."
  (declare (ignore args))
  (scroll-viewport-right output))

(define-command :tray-show-menu (output args)
  "Open a tray item's dbusmenu as a selection prompt (bar right-click)."
  (apply #'rhizome::tray-show-menu args))

;;; --- Clipboard (via wl-clipboard) ---

(defun getsel ()
  "The Wayland clipboard/primary selection contents, as a string."
  (string-right-trim '(#\newline #\return #\space)
                     (uiop:run-program '("wl-paste" "--no-newline")
                                       :output :string
                                       :ignore-error-status t)))

(defun putsel (text)
  "Put TEXT on the Wayland clipboard."
  (uiop:run-program '("wl-copy")
                    :input (format nil "~A" text)
                    :ignore-error-status t))

(defun copy-last-message ()
  "Copy the most recent on-screen message to the clipboard
(StumpWM: copy-last-message)."
  (when *last-message*
    (putsel *last-message*))
  "copied")

(define-command :getsel (output args)
  "Show the clipboard contents (StumpWM: getsel)."
  (declare (ignore output args))
  (message "~A" (getsel)))

(define-command :putsel (output args)
  "Put ARGS on the clipboard. Usage: putsel <text>"
  (declare (ignore output))
  (when args
    (putsel (first args))
    "copied"))

(define-command :copy-last-message (output args)
  "Copy the most recent message to the clipboard."
  (declare (ignore output args))
  (copy-last-message))

;;; --- Power management ---

(define-command :suspend (output args)
  "Suspend the machine (systemctl suspend)."
  (declare (ignore output args))
  (message "suspending")
  (uiop:launch-program '("systemctl" "suspend"))
  "suspending")

(define-command :hibernate (output args)
  "Hibernate the machine (systemctl hibernate)."
  (declare (ignore output args))
  (message "hibernating")
  (uiop:launch-program '("systemctl" "hibernate"))
  "hibernating")

(define-command :lock (output args)
  "Lock the session with the configured locker
((:lock :command \"swaylock\" :args ...) — sudo pacman -S swaylock)."
  (declare (ignore output args))
  (lock-screen)
  "locking")

(define-command :logout (output args)
  "End the river session; the display manager's greeter returns."
  (declare (ignore output args))
  (logout-confirm))

;;; --- IPC-facing commands (see ipc.lisp) ---

(define-command :switch-workspace (output args)
  "Switch to workspace N, a display number or a workspace name, on
the screen with connector CONNECTOR if given.
Usage: switch-workspace <n|name> [connector]"
  (when args
    (let ((target (command-target-output output (second args))))
      (if (null target)
          (format nil "no output ~A" (second args))
          (let ((workspace (workspace-from-designator (first args) target)))
            (if (valid-workspace-p target workspace)
                (progn
                  (switch-workspace workspace target)
                  (format nil "workspace ~A"
                          (workspace-label target workspace)))
                (workspace-range-text target (first args))))))))

(define-command :current-workspace (output args)

  "Report the current workspace's display number, on the screen with
connector CONNECTOR if given. Usage: current-workspace [connector]"
  (let ((target (command-target-output (or output (first (all-outputs)))
                                       (first args))))
    (if (and (null target) args)
        (format nil "no output ~A" (first args))
        (format nil "~A" (workspace-to-display (current-workspace target))))))

(define-command :add-workspace (output args)
  "Add a workspace to the screen with connector CONNECTOR, or the
current screen, until the next restart or reload-config.
Usage: add-workspace [connector]"
  (let ((target (command-target-output output (first args))))
    (if target
        (format nil "~D workspaces" (add-workspace target))
        (format nil "no output ~A" (first args)))))

(define-command :remove-workspace (output args)
  "Remove the last workspace of the screen with connector CONNECTOR,
or the current screen, until the next restart or reload-config. Its
windows move to the workspace before it; a screen keeps at least one.
Usage: remove-workspace [connector]"
  (let ((target (command-target-output output (first args))))
    (if target
        (format nil "~D workspaces"
                (or (remove-workspace target) (workspace-count target)))
        (format nil "no output ~A" (first args)))))

(define-command :gnext (output args)
  "Show the next workspace of the current output, wrapping (StumpWM's
gnext)."
  (declare (ignore args))
  (cycle-workspace (or output (current-output)) 1))

(define-command :gprev (output args)
  "Show the previous workspace of the current output, wrapping
(StumpWM's gprev)."
  (declare (ignore args))
  (cycle-workspace (or output (current-output)) -1))

(define-command :gnext-with-window (output args)
  "Show the next workspace of the current output, wrapping, and take
the focused window along, still focused (StumpWM's gnext-with-window).
With no focused window, act as gnext."
  (declare (ignore args))
  (cycle-workspace (or output (current-output)) 1 :with-window t))

(define-command :gprev-with-window (output args)
  "Show the previous workspace of the current output, wrapping, and
take the focused window along, still focused (StumpWM's
gprev-with-window). With no focused window, act as gprev."
  (declare (ignore args))
  (cycle-workspace (or output (current-output)) -1 :with-window t))

;;; --- Multiple outputs (heads.lisp) ---


(define-command :focus-next-output (output args)
  "Focus the next output, wrapping (StumpWM's snext). An empty
output becomes current, so the next new window opens there."
  (declare (ignore output args))
  (focus-next-output)
  "ok")

(define-command :focus-previous-output (output args)
  "Focus the previous output, wrapping (StumpWM's sprev)."
  (declare (ignore output args))
  (focus-previous-output)
  "ok")

(define-command :focus-output-left (output args)
  "Focus the output to the left of the current one."
  (declare (ignore output args))
  (focus-output-left)
  "ok")

(define-command :focus-output-right (output args)
  "Focus the output to the right of the current one."
  (declare (ignore output args))
  (focus-output-right)
  "ok")

(define-command :move-window-next-output (output args)
  "Move the focused window to the next output, wrapping; focus
follows it."
  (declare (ignore output args))
  (move-window-next-output)
  "ok")

(define-command :move-window-previous-output (output args)
  "Move the focused window to the previous output, wrapping; focus
follows it."
  (declare (ignore output args))
  (move-window-previous-output)
  "ok")

(define-command :move-window-output-left (output args)
  "Move the focused window to the output on its left."
  (declare (ignore output args))
  (move-window-output-left)
  "ok")

(define-command :move-window-output-right (output args)
  "Move the focused window to the output on its right."
  (declare (ignore output args))
  (move-window-output-right)
  "ok")

(define-command :display-layout (output args)
  "Lay out the outputs from (:displays :layout) now."
  (declare (ignore output args))
  (ecase (display-apply-layout)
    (:applied "display layout: applied")
    (:unchanged "display layout: already in place")
    (:pending "display layout: queued behind a pending layout")
    (:no-layout "display layout: no (:displays :layout) configured")
    (:no-manager "display layout: no output manager")))

(define-command :toggle-bar (output args)
  "Toggle the status bar."
  (declare (ignore output args))
  (toggle-bar)
  "ok")

(define-command :colon (output args)
  "Open the command palette, with ARGS as the start of the command
line. Usage: colon [text]"
  (declare (ignore output))
  (command-palette (format nil "~{~A~^ ~}" args))
  nil)

(define-command :detach (output args)
  "Detach rhizome from the session: stop managing and exit without
ending the compositor (river's WM hot-swap). Another window
manager can bind river_window_manager_v1 and take over live;
restart rhizome itself from a terminal with sbcl --eval
'(ql:quickload :rhizome)' --eval '(rhizome:run)'."
  (declare (ignore output args))
  (detach-wm)
  "detaching")

(define-command :maximize (output args)  "Toggle the focused window's maximize (float covering the
output's usable area). Client-initiated maximize requests are
honored automatically."
  (declare (ignore output args))
  (let ((win (focused-window)))
    (if win
        (progn (toggle-maximize win) "ok")
        "no focused window")))

(define-command :screenshot (output args)
  "Take a screenshot; use arg REGION for a region capture."
  (declare (ignore output))
  (take-screenshot :region (and args (string-equal (first args) "region")))
  "ok")

(define-command :list-windows (output args)
  "List window titles."
  (declare (ignore output args))
  (format nil "~{~A~^, ~}"
          (mapcar (lambda (win) (or (window-title win) (window-app-id win) "?"))
                  (all-windows))))

(define-command :quit (output args)
  "Stop the window manager (the river session keeps running)."
  (declare (ignore output args))
  (stop)
  "stopping")

;;; --- Power management ---

(defun shutdown-machine ()
  "Power off the machine. Works from an active session (polkit
grants login1 power-off to active local sessions)."
  (format t "~&; Rhizome: powering off~%")
  (uiop:launch-program '("systemctl" "poweroff")))

(defun reboot-machine ()
  "Reboot the machine."
  (format t "~&; Rhizome: rebooting~%")
  (uiop:launch-program '("systemctl" "reboot")))

;;; --- Screenshot ---

(defun take-screenshot (&key (region nil))
  "Capture a screenshot with grim, saving it to
~/Pictures/Screenshots/ and copying it to the Wayland clipboard.
With :region t, select the area with slurp first."
  (let* ((dir (merge-pathnames #P"Pictures/Screenshots/"
                                (user-homedir-pathname)))
         (path (merge-pathnames
                 (multiple-value-bind (sec min hour day month year)
                     (get-decoded-time)
                   (format nil "~4,'0D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D.png"
                           year month day hour min sec))
                 dir))
         (path-str (namestring path))
         (cmd (if region
                  (format nil "grim -g \"$(slurp)\" ~S && wl-copy < ~S"
                          path-str path-str)
                  (format nil "grim ~S && wl-copy < ~S" path-str path-str))))
    (ensure-directories-exist dir)
    (launch-user-program (list "bash" "-c" cmd))
    (format t "~&; Rhizome: screenshot ~A-> ~A~%"
            (if region "region " "") path-str)))

(defparameter *stumpwm-command-aliases*
  '((:gselect . :switch-workspace)
    (:hsplit . :split-horizontal)
    (:vsplit . :split-vertical)
    (:remove . :remove-split)
    (:fullscreen . :toggle-fullscreen)
    (:pull-hidden-next . :pull-next)
    (:pull-hidden-previous . :pull-prev)
    (:pull-window-by-number . :pull)
    (:select-window-by-number . :select-window)
    (:next-in-frame . :focus-next)
    (:prev-in-frame . :focus-previous)
    (:snext . :focus-next-output)
    (:sprev . :focus-previous-output)
    (:mode-line . :toggle-bar)
    (:balance-frames . :balance)
    (:delete-window . :delete))
  "StumpWM command names and the closest matching rhizome command for
each. An alias runs its rhizome command with the arguments given, so
it behaves as that command does, not as StumpWM's. Names StumpWM
shares with rhizome are commands, not aliases.
balance runs only once the rhizome-display module is loaded.")

(loop for (alias . command) in *stumpwm-command-aliases*
      do (define-command-alias alias command))
