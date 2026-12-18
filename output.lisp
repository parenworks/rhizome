;;; Output (monitor) management for Rhizome
;;;
;;; Each river_output_v1 is wrapped in a rhizome-output CLOS instance
;;; that tracks the output's position, dimensions, and assigned windows.

(in-package #:rhizome)

;;; --- Presentation mode (VRR / tearing, river_output_v1 v4) ---
;;;
;;; river_output_v1.set_presentation_mode is a RENDER-sequence
;;; request: :vsync (0, default) page-flips at vblank; :async (1)
;;; flips immediately — tearing with lowest latency, what gamers
;;; want on a 144Hz panel. The WM sends it once per output and
;;; resends whenever the config changes.

(defparameter *presentation-mode-sent* (make-hash-table)
  "Output → the presentation mode last sent to river. DEFVAR:
reloading this file must not cause a re-send storm.")

(defun apply-presentation-mode (output)
  "Send the configured presentation mode for OUTPUT if it differs
from what river last received. Called from the render sequence
(set_presentation_mode may only be made there)."
  (when (and (boundp '*wm-proxy-version*) (>= *wm-proxy-version* 4))
    (let* ((desired (config-getf '(:output) :presentation-mode
                                 :default :vsync))
           (value (ecase desired
                    ((:vsync 0) 0)
                    ((:async 1) 1)))
           (sent (gethash output *presentation-mode-sent*)))
      (unless (eql sent value)
        (handler-case
            (progn
              (rwm:river-output-v1.set-presentation-mode
                (output-proxy output) value)
              (setf (gethash output *presentation-mode-sent*) value)
              (format t "~&; Rhizome: presentation mode ~A on output~%"
                      desired))
          (error ()
            ;; Transient (no proxy yet): retry on the next render
            nil))))))

(defun output-apply-config ()
  "React to (:output ...) config changes: the next render sequence
re-sends the presentation mode (apply-presentation-mode diffs it)."
  (clrhash *presentation-mode-sent*)
  (when *wm-proxy*
    (request-manage-dirty)))

(defclass rhizome-output ()
  ((proxy    :initarg :proxy    :accessor output-proxy)
   (x        :initarg :x        :accessor output-x :initform 0)
   (y        :initarg :y        :accessor output-y :initform 0)
   (width    :initarg :width    :accessor output-width :initform 0)
   (height   :initarg :height   :accessor output-height :initform 0)
   (wl-output-name :initarg :wl-output-name :accessor output-wl-output-name :initform nil)
   (geometry-pending :initarg :geometry-pending
                     :accessor output-geometry-pending :initform nil
                     :documentation "The geometry events (:position,
:dimensions) river has not sent yet. Until both arrive, X, Y, WIDTH
and HEIGHT are defaults, not facts.")
   (current-layout :initarg :current-layout :accessor output-current-layout :initform :master-stack)
   (capture-sessions :initarg :capture-sessions
                     :accessor output-capture-sessions :initform 0)
   (windows  :initarg :windows  :accessor output-windows :initform nil))
  (:documentation "Represents a logical output (monitor) managed by rhizome."))

(defun register-output (proxy)
  "Register a new river_output_v1 proxy and set up event handlers."
  (let ((output (make-instance 'rhizome-output
                               :proxy proxy
                               :geometry-pending (list :position
                                                       :dimensions))))
    (setf (gethash proxy *outputs*) output)
    ;; every output starts on workspace 1 - without this, windows
    ;; dragged to a newly-registered output land on NIL and vanish
    (setf (gethash output *output-workspace*) 1)
    (push (lambda (event-name &rest args)
            (apply #'handle-output-event output event-name args))
          (wl:wl-proxy-hooks proxy))
    (run-hook :output-created output)
    (format t "~&; Rhizome: new output registered~%")
    ;; Register with river_layer_shell_v1 if available
    (when *river-layer-shell*
      (handler-case
          (let ((ls-output (rwm:river-layer-shell-v1.get-output
                             *river-layer-shell* proxy)))
            (push (lambda (event-name &rest args)
                    (case event-name
                      (:non_exclusive_area
                       (destructuring-bind (x y w h) args
                         (declare (ignore x y w))
                         (bar-note-non-exclusive-area output h)))))
                  (wl:wl-proxy-hooks ls-output))
            (format t "~&; Rhizome: registered output with river_layer_shell_v1~%"))
          (error (e)
            (format t "~&; Rhizome: failed to register output with layer shell: ~A~%" e))))))

(defun run-deferred-workspace-fit ()
  "Run a workspace count fit deferred while connector names were
pending (workspace-numbers.lisp, which loads later). Called when an
output's position or dimensions arrive and when an output is removed.
Errors are logged, not signalled."
  (when (fboundp 'reconcile-deferred-workspace-counts)
    (handler-case (funcall 'reconcile-deferred-workspace-counts)
      (error (e)
        (format t "~&; Rhizome: deferred workspace fit failed: ~A~%" e)))))

(defun handle-output-event (output event-name &rest args)
  "Dispatch river_output_v1 events for OUTPUT."
  (case event-name
    (:position
     (destructuring-bind (x y) args
       (setf (output-x output) x
             (output-y output) y
             (output-geometry-pending output)
             (remove :position (output-geometry-pending output))))
     (run-deferred-workspace-fit))

    (:capture-sessions
     ;; v5: active screen captures (screencasts, portals) on this
     ;; output. Feeds the bar's recording indicator via the snapshot.
     (destructuring-bind (count) args
       (setf (output-capture-sessions output) count)
       (when *wm-proxy*
         (request-manage-dirty))))

    (:dimensions
     (destructuring-bind (width height) args
       (setf (output-width output) width
             (output-height output) height
             (output-geometry-pending output)
             (remove :dimensions (output-geometry-pending output)))
       ;; Frame trees cache their geometry: rescale them to the new
       ;; size and re-tile (defined in frames.lisp, which loads later)
       (handler-case
           (progn
             (refit-output-frame-trees output)
             (when *wm-proxy*
               (request-manage-dirty)))
         (error (e)
           (format t "~&; Rhizome: error refitting frame trees: ~A~%" e)))
       (run-deferred-workspace-fit)))

    (:wl-output
     (destructuring-bind (name) args
       (setf (output-wl-output-name output) name)))

    (:removed
     (format t "~&; Rhizome: output removed~%")
     ;; Drop the dead output's wl_output from the registry-name pairs:
     ;; a stale pair hands the launcher a destroyed proxy
     (let ((pair (find (output-proxy output) *wl-output-proxies*
                       :key #'car :test #'eq)))
       (when pair
         (setf *wl-output-proxies*
                 (remove pair *wl-output-proxies* :test #'eq))))
     (handler-case (migrate-output-windows output)
       (error (e)
         (format t "~&; Rhizome: window migration failed: ~A~%" e)))
     ;; Drop the dead output's frame trees: keys are (output . n)
     (maphash (lambda (key root)
                (declare (ignore root))
                (when (eq (car key) output)
                  (remhash key *frame-trees*)))
              *frame-trees*)
     (remhash (output-proxy output) *outputs*)
     ;; A done that dropped this output's head may have deferred a
     ;; fit; with the output gone the remaining names can settle
     (run-deferred-workspace-fit)
     (bar-note-non-exclusive-area output nil)
     (when *wm-proxy*
       (request-manage-dirty)))

    (t
     (format t "~&; Rhizome: unhandled output event ~A~%" event-name))))

(defun migrate-output-windows (output)
  "P4, the hotplug lifecycle: move every window on a REMOVED output
to a surviving one. Windows keep their workspace number and
floating geometry; the manage pass rebuilds the target's frame
trees with them. With no survivor (the last output went away)
there is nothing to do but let them go."
  (let ((survivors (remove output (all-outputs))))
    (when survivors
      (let ((target (first survivors))
            (moved 0))
        (dolist (win (windows-on-output output))
          (setf (window-output win) target)
          (frame-remove-window win)
          (incf moved))
        (format t "~&; Rhizome: migrated ~A window~:P to ~A~%"
                moved (or (output-wl-output-name target)
                          (output-proxy target)))))))

(defun all-outputs ()
  "Return a list of all registered outputs."
  (loop for output being the hash-values of *outputs* collect output))

(defun adopt-orphaned-windows ()
  "Self-healing invariant, run at the START of every manage sequence:
any window whose output is not a live output (an unplug raced its
registration, a takeover restored it onto a dead output, a migration
list was stale) is re-stamped onto the current output, keeping its
workspace. Without this, such a window sits on NOBODY'S render pass -
never hidden, never laid out, visible on every workspace."
  (let ((live (all-outputs))
        (fallback (current-output)))
    (when (and live fallback)
      (dolist (win (all-windows))
        (let ((out (window-output win)))
          (when (and out (not (member out live :test #'eq)))
            (format t "~&; Rhizome: adopting orphaned window ~A onto ~A~%"
                    (or (window-app-id win) "?")
                    (or (output-connector-name fallback) "?"))
            (setf (window-output win) fallback)
            (frame-remove-window win)))))))

(defun find-output-for-window (win)
  "The output a new, unplaced WIN opens on: the manage pass's arrival
output when one is bound, else the current output (heads.lisp)."
  (declare (ignore win))
  (or (and *arrival-output* (live-output-p *arrival-output*)
           *arrival-output*)
      (current-output)))

(defun window-arrives-on-p (win output)
  "True when the unplaced WIN opens on OUTPUT: OUTPUT is its arrival
output, no output claims it, or OUTPUT is not registered, as in a
pass run outside the manage loop, which then adopts WIN."
  (let ((target (find-output-for-window win)))
    (or (null target)
        (eq target output)
        (not (live-output-p output)))))

