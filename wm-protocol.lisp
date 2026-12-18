;;; Core river-window-management-v1 protocol handling for Rhizome
;;;
;;; This module implements the manage/render sequence loop that is the
;;; heart of river's window management protocol. The flow is:
;;;
;;;   1. Server sends state change events (new window, output, seat, etc.)
;;;   2. Server sends manage_start
;;;   3. Client sends window management requests (propose dimensions, focus, etc.)
;;;   4. Client sends manage_finish
;;;   5. Server sends window dimensions events
;;;   6. Server sends render_start
;;;   7. Client sends rendering requests (set position, borders, z-order)
;;;   8. Client sends render_finish
;;;   9. Loop back to 1 or 5 as needed

(in-package #:rhizome)

;;; --- State --

(defvar *display* nil)
(defvar *wm-proxy* nil)
(defvar *wm-proxy-version* 0
  "river_window_manager_v1 version river advertised at bind time.
Gates versioned requests (exit_session needs >= 4).")
(defvar *running* nil)
(defvar *registry* nil
  "The wl_registry proxy, kept for binding new globals.")
(defvar *compositor* nil
  "wl_compositor proxy for creating surfaces.")
(defvar *shm* nil
  "wl_shm proxy for shared memory buffers.")
(defvar *layer-shell* nil
  "zwlr_layer_shell_v1 proxy for layer surfaces.")
(defvar *river-layer-shell* nil
  "river_layer_shell_v1 proxy - river's WM-side layer shell support.")

(defparameter *wl-output-proxies* nil
  "Bound wl_outputs as (proxy . registry-name) pairs - the registry
name is the SAME number river reports as the output's
wl-output-name, making the match exact.")
(defparameter *wl-output-modes* (make-hash-table)
  "wl_output proxy → (width . height) from the mode event.")
(defparameter *wl-output-positions* (make-hash-table)
  "wl_output proxy → (x . y) global position, from the geometry
event. For matching to river outputs by position.")

(defvar *windows* (make-hash-table)
  "Maps river_window_v1 proxy objects to rhizome-window instances.")

(defvar *outputs* (make-hash-table)
  "Maps river_output_v1 proxy objects to rhizome-output instances.")

(defvar *seats* (make-hash-table)
  "Maps river_seat_v1 proxy objects to rhizome-seat instances.")

(defvar *wm-snapshot* '(:layout nil :windows 0 :focused nil)
  "Cached WM state for the bar thread, refreshed by update-wm-snapshot.")

(defvar *bar-echo* nil
  "Text the bar shows in place of its centre segment, or NIL. Carried
to the bar process as the snapshot's :echo.")

(defvar *wm-process-mode* nil
  "T only in the window manager process (set by run). Guards bar
process management: a test process loading rhizome and calling
(rhizome:configure '(:bar (:enabled nil))) used to flow through
apply-config into stop-bar's `pkill -f rhizome:run-bar` — silently
killing the user's live bar on every test run. Only the WM process
may start, stop, or reap bars.")

(defun snapshot-pathname ()
  "Pathname of the WM snapshot file read by the bar process, in the
cache directory."
  (merge-pathnames #P"snapshot.sexp" (cache-directory)))

(defun bar-write-snapshot (snapshot)
  "Persist the WM snapshot for the bar process (atomic write).
Rename over the target directly: POSIX rename replaces atomically,
so the bar can never see a missing or half-written file (the old
delete-then-rename had a window where the file didn't exist — the
bar read the empty fallback, re-rendered, and each bar commit
opened a new river sequence: a render->snapshot->bar->render
feedback storm)."
  (handler-case
      (let ((tmp (merge-pathnames #P"snapshot.sexp.tmp"
                                  (snapshot-pathname))))
        (ensure-directories-exist tmp)
        (with-open-file (s tmp :direction :output
                           :if-exists :supersede)
          (write snapshot :stream s))
        ;; Plain POSIX rename (replaces atomically). Note: SBCL's
        ;; RENAME-FILE takes no :if-exists keyword — the previous
        ;; call errored on every write and the handler-case swallowed
        ;; it, so the snapshot file never actually existed and the
        ;; bar ran on its fallback forever.
        (rename-file tmp (snapshot-pathname)))
    (error (e)
      (declare (ignore e))
      nil)))

(defvar *pending-autofocus* nil
  "Newly registered window awaiting auto-focus in the next manage
sequence. Focus is applied once per new window, not on every manage
cycle (which would fight the user for focus).")

(defvar *arrival-output* nil
  "The output new windows open on, bound for the duration of one
manage pass so every output's pass uses the same one. NIL outside a
pass, where find-output-for-window calls current-output instead.")

(defun update-wm-snapshot ()
  "Refresh the snapshot read by the bar thread. Called from the WM
thread during manage and render sequences. Writes only when the
snapshot actually changed: rewriting the file on every render pass
kept the bar re-reading and re-committing its surface, which river
answered with another sequence — a self-sustaining churn."
  (let ((snapshot
          (list :layout (let ((outs (all-outputs)))
                          (when outs (output-current-layout (first outs))))
                :windows (hash-table-count *windows*)
                :workspace (let ((outs (all-outputs)))
                             (when outs (current-workspace (first outs))))

                :focused-output (let ((cur (current-output)))
                                  (and cur (output-wl-output-name cur)))
                :output-workspaces (mapcar (lambda (o)
                                             (cons (or (output-wl-output-name o)
                                                       (output-x o))
                                                   (current-workspace o)))
                                           (all-outputs))
                :workspace-count *workspace-count*
                :workspace-count (workspace-count)
                ;; Per output: count, labels, occupancy, for the bar
                ;; on that output (see workspace-screens-snapshot)
                :screens (workspace-screens-snapshot)

                :bar-hidden (not (config-getf '(:bar) :enabled :default t))
                :echo *bar-echo*
                :occupied (let ((occ nil))
                            (dolist (win (all-windows))
                              (let ((ws (window-workspace win)))
                                (when (and ws (not (window-minimized-p win)))
                                  (pushnew ws occ))))
                            (sort occ #'<))
                :focused (let ((focused (find-if #'window-focused-p (all-windows))))
                           (when focused (window-title focused)))
                :recording (or (some (lambda (win)
                                       (plusp (window-capture-sessions win)))
                                     (all-windows))
                               (some (lambda (out)
                                       (plusp (output-capture-sessions out)))
                                     (all-outputs))))))
    (unless (equal snapshot *wm-snapshot*)
      (setf *wm-snapshot* snapshot)
      (format t "~&; Rhizome [lag]: snapshot write at ~D~%"
              (get-internal-real-time))
      (bar-write-snapshot snapshot))))

;;; --- Sequence state machine --
;;;
;;; The protocol requires strict ordering of manage and render sequences.
;;; We track the current state to enforce this.

(defvar *dispatch-error-logged-p* nil
  "The first event-dispatch error is logged; destroyed-proxy repeats
stay quiet (the late event stream after an output unplug).")

(defvar *sequence-state* :idle
  "Current state in the manage/render sequence loop.
One of :idle, :managing, :waiting-render, :rendering.")

(defvar *pending-manage* nil
  "If non-nil, a manage sequence is pending after the current render sequence.")

(defun sequence-state-enter (new-state)
  (setf *sequence-state* new-state))

;;; --- Registry handling --

(defun handle-registry-global (registry name interface version)
  "Handle wl_registry.global events - bind to river protocols."
  (cond
    ((string= interface "river_window_manager_v1")
     (let ((iface-class (wl:find-interface-named interface)))
       (unless iface-class
         (format t "~&; Rhizome: interface ~A not found!~%" interface)
         (return-from handle-registry-global))
       (setf *wm-proxy*
             (wl:wl-registry.bind registry name iface-class version)
             *wm-proxy-version* version)
       (format t "~&; Rhizome: bound river_window_manager_v1 (version ~D)~%" version)
       (setup-wm-hooks *wm-proxy*)))
    ((string= interface "river_xkb_bindings_v1")
     (setup-xkb-bindings registry name interface version))
    ((string= interface "river_input_manager_v1")
     (setup-input-management registry name interface version))
    ((string= interface "river_libinput_config_v1")
     (setup-libinput-config registry name interface version))
    ((string= interface "zwlr_output_manager_v1")
     (display-manager-init registry name version))
    ((string= interface "wl_output")
     ;; The layer shell needs a wl_output to target a surface at a
     ;; display. CAPPED AT VERSION 3: v4 added name/description
     ;; events our wayflan bindings cannot demarshal - one such
     ;; event desyncs the entire event stream (the documented
     ;; WM-killer; the v4 attempt was the black-screen bug). v3 has
     ;; only geometry/mode/done/scale.
     (let ((iface-class (wl:find-interface-named interface)))
       (when iface-class
         (let ((proxy (wl:wl-registry.bind registry name iface-class
                                            (min version 3))))
       (push (cons proxy name) *wl-output-proxies*)
       (push (lambda (event-name &rest args)
               (case event-name
                 (:geometry
                  ;; global position
                  (setf (gethash proxy *wl-output-positions*)
                        (cons (first args) (second args))))
                 (:mode
                  (destructuring-bind (flags w h refresh) args
                    (declare (ignore flags refresh))
                    (when (and (plusp w) (plusp h))
                      (setf (gethash proxy *wl-output-modes*)
                            (cons w h)))))))
             (wl:wl-proxy-hooks proxy))
         (format t "~&; Rhizome: bound wl_output v~A global~%"
                 (min version 3))))))
    ((string= interface "wl_compositor")
     (let ((iface-class (wl:find-interface-named interface)))
       (when iface-class
         ;; Cap at version 5: wl_surface v6 added the
         ;; preferred_buffer_scale / preferred_buffer_transform
         ;; events, which our wayflan bindings cannot demarshal —
         ;; river sending them desynchronizes the whole event
         ;; stream (every layer-surface configure rolled the dice
         ;; on a desync; the scroll-mode toggle hit the fatal one).
         ;; Binding at v5 suppresses them: the protocol only sends
         ;; events the bound version defines.
         (let ((v (min version 5)))
           (setf *compositor* (wl:wl-registry.bind registry name iface-class v))
           (format t "~&; Rhizome: bound wl_compositor (version ~D)~%" v)))))
    ((string= interface "wl_shm")
     (let ((iface-class (wl:find-interface-named interface)))
       (when iface-class
         (setf *shm* (wl:wl-registry.bind registry name iface-class version))
         (format t "~&; Rhizome: bound wl_shm (version ~D)~%" version))))
    ((string= interface "zwlr_layer_shell_v1")
     (let ((iface-class (wl:find-interface-named interface)))
       (when iface-class
         (setf *layer-shell* (wl:wl-registry.bind registry name iface-class version))
         (format t "~&; Rhizome: bound zwlr_layer_shell_v1 (version ~D)~%" version))))
    ((string= interface "river_layer_shell_v1")
     (let ((iface-class (wl:find-interface-named interface)))
       (when iface-class
         (setf *river-layer-shell* (wl:wl-registry.bind registry name iface-class version))
         (format t "~&; Rhizome: bound river_layer_shell_v1 (version ~D)~%" version))))
    (t
     ;; We don't bind wl_output/wl_seat directly - river_output_v1 and
     ;; river_seat_v1 provide the corresponding wl_output/wl_seat names
     ;; via their events.
     nil)))

(defun handle-registry-global-remove (name)
  "Forget the wl_output bound from registry global NAME when that global
goes away: remove it from *WL-OUTPUT-PROXIES*, *WL-OUTPUT-MODES*, and
*WL-OUTPUT-POSITIONS*, and release the proxy. A wl_output bound below
version 3 has no release request and is only forgotten. Other globals
are ignored."
  (let ((entry (find name *wl-output-proxies* :key #'cdr :test #'eql)))
    (when entry
      (let ((proxy (car entry)))
        (setf *wl-output-proxies* (remove entry *wl-output-proxies*))
        (remhash proxy *wl-output-modes*)
        (remhash proxy *wl-output-positions*)
        (handler-case
            (when (>= (wl:wl-proxy-version proxy) 3)
              (wl:wl-output.release proxy))
          (error (e)
            (format t "~&; Rhizome: releasing wl_output ~A failed: ~A~%" name e)))
        (format t "~&; Rhizome: wl_output global ~A removed~%" name)))))

(defun handle-registry-event (registry event-name &rest args)
  "Handle a wl_registry event on REGISTRY: :global binds the global
through HANDLE-REGISTRY-GLOBAL, and :global-remove forgets it through
HANDLE-REGISTRY-GLOBAL-REMOVE."
  (case event-name
    (:global
     (destructuring-bind (name interface version) args
       (handle-registry-global registry name interface version)))
    (:global-remove
     (handle-registry-global-remove (first args)))))

;;; --- Window manager event handling --

(defun setup-wm-hooks (wm)
  "Set up event handlers on the river_window_manager_v1 proxy."
  (push (lambda (event-name &rest args)
          (apply #'handle-wm-event event-name args))
        (wl:wl-proxy-hooks wm)))

(defun debug-events-p ()
  "Whether per-event [debug] logging is on. OFF by default: the
animation pump drives manage/render sequences at frame cadence, and
a format per event is hundreds of log lines per second of glide —
synchronous stdout writes at 60fps are real CPU and I/O. Turn on
with (:debug (:events t)) when diagnosing."
  (config-getf '(:debug) :events :default nil))

(defun handle-wm-event (event-name &rest args)
  "Dispatch river_window_manager_v1 events."
  (when (debug-events-p)
    (format t "~&; Rhizome [debug]: WM event ~A ~S~%" event-name args))
  (case event-name
    (:unavailable
     (format t "~&; Rhizome: window management unavailable (another WM is running?)~%")
     (stop))

    (:finished
     ;; river confirmed our stop request (a detach) or the session is
     ;; ending. Destroy the manager object before the connection
     ;; closes, as the protocol's stop/finished handshake requires.
     (format t "~&; Rhizome: server finished~%")
     (when *detach-pending*
       (format t "~&; Rhizome: detach confirmed — exiting, another WM may take over~%"))
     (setf *detach-pending* nil)
     (handler-case
         (when *wm-proxy*
           (rwm:river-window-manager-v1.destroy *wm-proxy*))
       (error () nil))
     (setf *running* nil))

    (:manage-start
     (handle-manage-start))

    (:render-start
     (handle-render-start))

    (:window
     (destructuring-bind (window-proxy) args
       (register-window window-proxy)))

    (:output
     (destructuring-bind (output-proxy) args
       (register-output output-proxy)))

    (:seat
     (destructuring-bind (seat-proxy) args
       (register-seat seat-proxy)))

    (:session-locked
     (format t "~&; Rhizome: session locked~%"))

    (:session-unlocked
     (format t "~&; Rhizome: session unlocked~%"))

    (t
     (format t "~&; Rhizome: unhandled WM event ~A~%" event-name))))

;;; --- Manage sequence --

(defmacro with-sequence-step ((sequence step) &body body)
  "Run BODY as STEP of a manage or render SEQUENCE. On an error, log
SEQUENCE, STEP, and the condition, and return NIL. River waits for
manage_finish / render_finish with no timeout and processes no input
until it arrives, so a step that signals an error must not leave the
pass before the finish request."
  `(handler-case (progn ,@body)
     (error (e)
       (format t "~&; Rhizome: error in ~A step ~A: ~A~%" ,sequence ,step e)
       nil)))

(defun handle-manage-start ()
  "Begin a manage sequence. Process all pending state changes and send
window management decisions to the compositor."
  (sequence-state-enter :managing)

  ;; Self-heal first: windows on dead outputs (unplug races, stale
  ;; takeover state) get adopted before any placement decisions
  (with-sequence-step ("manage" "adopt-orphaned-windows")
    (adopt-orphaned-windows))

  ;; Let the tiling engine apply window management decisions
  ;; (propose dimensions, set focus, set tiled state, etc.)
  (on-manage-sequence)

  ;; Refresh the WM snapshot for the bar
  (with-sequence-step ("manage" "update-wm-snapshot")
    (update-wm-snapshot))

  ;; Finish the manage sequence
  (rwm:river-window-manager-v1.manage-finish *wm-proxy*)

  ;; If we requested a manage_dirty during this sequence, another
  ;; manage sequence will follow. Otherwise we wait for render_start.
  (if *pending-manage*
      (progn
        (setf *pending-manage* nil)
        (sequence-state-enter :idle))
      (sequence-state-enter :waiting-render)))

(defun on-manage-sequence ()
  "Hook called during a manage sequence. The tiling engine and command
handlers should make window management requests here. Each step runs
under WITH-SEQUENCE-STEP: a step that signals an error is logged and
the remaining steps still run."
  (when (debug-events-p)
    (format t "~&; Rhizome [debug]: on-manage-sequence - ~D outputs, ~D windows~%"
            (hash-table-count *outputs*) (hash-table-count *windows*)))

  ;; Sync key grabs with the keymaps (builds the defaults once; never
  ;; writes user bindings)
  (with-sequence-step ("manage" "install-keybindings-if-needed")
    (install-keybindings-if-needed))

  ;; Enable the Alt+drag pointer bindings (defined in seat.lisp,
  ;; which loads later — same forward reference as keybindings)
  (with-sequence-step ("manage" "enable-pointer-bindings-if-needed")
    (enable-pointer-bindings-if-needed))

  ;; Mouse focus policy: under :sloppy the window the pointer crossed
  ;; into takes keyboard focus (seat.lisp)
  (with-sequence-step ("manage" "pointer-focus-manage-pass")
    (pointer-focus-manage-pass))

  ;; Focus requests queued by keybindings/interactions: focus_window
  ;; is manage-state, only legal inside a sequence
  (with-sequence-step ("manage" "flush-focus-requests")
    (flush-focus-requests))

  ;; use_ssd / use_csd answer decoration hints: manage-state too
  (with-sequence-step ("manage" "sync-window-decorations")
    (sync-window-decorations))

  ;; New windows open on the current output; bind it once so every
  ;; per-output pass uses the same output while focus moves. NIL on
  ;; an error falls back to the live current output per window.
  (let ((*arrival-output* (with-sequence-step ("manage" "current-output")
                            (current-output))))
    (maphash (lambda (output-proxy output)
               (declare (ignore output-proxy))
               (with-sequence-step ("manage" "apply-layout-for-output")
                 (when (debug-events-p)
                   (format t "~&; Rhizome [debug]: output ~A dims ~Ax~A~%"
                           output (output-width output) (output-height output)))
                 (apply-layout-for-output output)))
             *outputs*))

  ;; Advance interactive float move/resize operations (op-start,
  ;; op-delta application, op-end). Placeholder: redefined by
  ;; floating.lisp, which loads later.
  (with-sequence-step ("manage" "float-op-manage-pass")
    (float-op-manage-pass))

  ;; Flush pending fullscreen requests from the WM and from clients
  ;; (river_window_v1.fullscreen is a manage-sequence request)
  (with-sequence-step ("manage" "flush-fullscreen-requests")
    (flush-fullscreen-requests))

  ;; Auto-focus: focus a newly registered window once (not every
  ;; manage cycle), and only if it lives on the current workspace
  (with-sequence-step ("manage" "auto-focus")
    (let ((win *pending-autofocus*))
      (when (and win
                 (gethash (window-proxy win) *windows*)
                 ;; A new float goes where it lands first
                 (not (window-placement-pending-p win))
                 (let ((out (window-output win)))
                   (or (null out)
                       (eql (window-workspace win) (current-workspace out)))))
        (setf *pending-autofocus* nil)
        (dolist (seat (all-seats))
          (format t "~&; Rhizome [debug]: auto-focusing window ~A on seat ~A~%" win seat)
          (focus-window win seat)))))

  ;; Hot-swap takeover: once every remembered window has
  ;; re-registered (or enough passes passed — windows closed during
  ;; the gap never return), rebuild the frame trees and focus
  (with-sequence-step ("manage" "takeover")
    (takeover-manage-pass)))

;;; --- Render sequence --

(defun handle-render-start ()
  "Begin a render sequence. Send rendering decisions (positions, borders,
z-ordering) to the compositor."
  (sequence-state-enter :rendering)

  ;; Let the tiling engine apply rendering decisions
  (on-render-sequence)

  ;; Refresh the WM snapshot for the bar
  (with-sequence-step ("render" "update-wm-snapshot")
    (update-wm-snapshot))

  ;; Finish the render sequence
  (rwm:river-window-manager-v1.render-finish *wm-proxy*)

  (if *pending-manage*
      (progn
        (setf *pending-manage* nil)
        (sequence-state-enter :idle))
      (sequence-state-enter :idle)))

(defun float-op-manage-pass ()
  "Start/apply/end interactive float move/resize operations during a
manage sequence. Placeholder: redefined by floating.lisp."
  nil)

(defun window-placement-pending-p (win)
  "True while WIN awaits its first placement. Placeholder: redefined
by floating.lisp."
  (declare (ignore win))
  nil)

(defun on-render-sequence ()
  "Hook called during a render sequence. The tiling engine should set
window positions, borders, and z-ordering here. Each step runs under
WITH-SEQUENCE-STEP: a step that signals an error is logged and the
remaining steps still run."
  (when (debug-events-p)
    (format t "~&; Rhizome [debug]: on-render-sequence - ~D outputs, ~D windows~%"
            (hash-table-count *outputs*) (hash-table-count *windows*)))
  (maphash (lambda (output-proxy output)
             (declare (ignore output-proxy))
             ;; Render-sequence requests: presentation mode (VRR)
             (with-sequence-step ("render" "apply-presentation-mode")
               (apply-presentation-mode output))
             (with-sequence-step ("render" "render-pass-log")
               (when (debug-events-p)
                 (format t "~&; Rhizome [debug]: render pass for output ~A ws~A wins~A~%"
                         (or (output-wl-output-name output) "?")
                         (current-workspace output)
                         (length (windows-on-output output)))))
             (with-sequence-step ("render" "render-layout-for-output")
               (render-layout-for-output output)))
           *outputs*)
  ;; Pseudo-shadows on floating windows (river_decoration_v1).
  ;; Placeholder: redefined by decorations.lisp, which loads later.
  (with-sequence-step ("render" "decorations-render-pass")
    (decorations-render-pass))
  ;; Float titlebars (river_decoration_v1 above the window).
  ;; Placeholder: redefined by titlebar.lisp, which loads later.
  (with-sequence-step ("render" "titlebars-render-pass")
    (titlebars-render-pass))
  ;; The focused-frame outline (river_shell_surface_v1).
  ;; Placeholder: redefined by frame-outline.lisp, which loads later.
  (with-sequence-step ("render" "frame-outline-render-pass")
    (frame-outline-render-pass))
  ;; fselect's frame labels (river_shell_surface_v1).
  ;; Placeholder: redefined by fselect.lisp, which loads later.
  (with-sequence-step ("render" "fselect-labels-render-pass")
    (fselect-labels-render-pass)))

;;; --- Manage dirty --

(defun decorations-render-pass ()
  "Decoration surfaces (placeholder: redefined by
decorations.lisp)."
  nil)

(defun titlebars-render-pass ()
  "Float titlebars (placeholder: redefined by titlebar.lisp).")

(defun frame-outline-render-pass ()
  "Focused-frame outline (placeholder: redefined by
frame-outline.lisp)."
  nil)

(defun fselect-labels-render-pass ()
  "fselect frame labels (placeholder: redefined by fselect.lisp)."
  nil)

(defun request-manage-dirty ()
  "Request that the compositor start a new manage sequence.
Use this when internal state changes (e.g. user command) require
window management updates."
  (when *wm-proxy*
    (rwm:river-window-manager-v1.manage-dirty *wm-proxy*)
    (setf *pending-manage* t)))

;;; --- Main event loop --

(defun socket-fd-at-eof-p (fd)
  "Return true when a peek at socket FD, without blocking, reads
end-of-file or fails with an error other than EAGAIN or EINTR.
Consume no input. Call recv through sb-alien with the Linux values of
MSG_PEEK and MSG_DONTWAIT."
  (sb-alien:with-alien ((octet (sb-alien:array (sb-alien:unsigned 8) 1)))
    (let ((n (sb-alien:alien-funcall
              (sb-alien:extern-alien
               "recv" (function sb-alien:long sb-alien:int
                                sb-alien:system-area-pointer
                                sb-alien:unsigned-long sb-alien:int))
              fd (sb-alien:alien-sap octet) 1
              ;; MSG_PEEK | MSG_DONTWAIT
              (logior #x02 #x40))))
      (cond ((zerop n) t)
            ((plusp n) nil)
            (t (not (member (sb-alien:get-errno)
                            (list sb-unix:eagain sb-unix:eintr))))))))

(defun display-connection-lost-p (display)
  "Return true when DISPLAY's connection is gone: DISPLAY is
disconnected, or no input is buffered and its socket reads end-of-file
or a socket error. Return NIL while input is buffered, so call it after
dispatching pending events. Read the socket fd through wayflan
internals (%WL-DISPLAY-SOCKET and the wire %FD)."
  (or (not (typep display 'wl:wl-display))
      (handler-case
          (and (not (wl:wl-display-listen display))
               (let ((fd (slot-value
                          (xyz.shunter.wayflan.client::%wl-display-socket display)
                          'xyz.shunter.wayflan.wire::%fd)))
                 (or (null fd) (socket-fd-at-eof-p fd))))
        (wl:wl-socket-error () t))))

(defun wait-for-fd-input (fd seconds)
  "Block until FD is readable, at end-of-file, or hung up, or until
SECONDS pass. Return true when FD became ready, NIL on timeout. An
invalid FD waits out the full SECONDS."
  (and (sb-sys:wait-until-fd-usable fd :input seconds nil) t))

(defun display-socket-fd (display)
  "Return DISPLAY's compositor socket fd, or NIL when DISPLAY has none.
Read it through wayflan internals (%WL-DISPLAY-SOCKET and the wire
%FD)."
  (let ((fd (and (typep display 'wl:wl-display)
                 (ignore-errors
                  (slot-value
                   (xyz.shunter.wayflan.client::%wl-display-socket display)
                   'xyz.shunter.wayflan.wire::%fd)))))
    (and (integerp fd) fd)))

(defun wait-for-display-input (display seconds)
  "Block until DISPLAY's compositor socket is readable, at end-of-file,
or hung up, or until SECONDS pass. Return true when the socket became
ready, NIL on timeout. With no socket on DISPLAY, sleep SECONDS and
return NIL. Callers keep SECONDS short: the main loop also drains
queues that nothing wakes it for."
  (let ((fd (display-socket-fd display)))
    (if fd
        (wait-for-fd-input fd seconds)
        (progn (sleep seconds) nil))))

(defun loop-idle-wait (display seconds)
  "Mark the main loop idle, then wait as WAIT-FOR-DISPLAY-INPUT does
and return its value. The main loop waits only through this, so the
stall watchdog never counts a wait as a stall."
  (note-loop-idle)
  (wait-for-display-input display seconds))

(defvar *dispatch-context* nil
  "Plist for the Wayland message being dispatched: :step (:read or
:dispatch), :object (the sender's class name), :id, :opcode, and :event
once read. Set rather than bound, so a handler outside the dispatch
still reads it after the stack unwinds.")

(defun dispatch-proxy-id (proxy)
  "Return PROXY's Wayland object id, or - when the id is unbound.
Return PROXY itself when it is not a wl-proxy."
  (if (typep proxy 'wl:wl-proxy)
      (handler-case (wl:wl-proxy-id proxy)
        (unbound-slot () "-"))
      proxy))

(defun dispatch-message (sender opcode buffer)
  "Read the message with OPCODE in BUFFER as an event of SENDER, then
run SENDER's hooks on it. Record each step in *dispatch-context*."
  (setf *dispatch-context*
        (list :step :read
              :object (class-name (class-of sender))
              :id (dispatch-proxy-id sender)
              :opcode opcode))
  (let ((event (wl::%read-event sender opcode buffer)))
    (setf (getf *dispatch-context* :step) :dispatch
          (getf *dispatch-context* :event) (first event))
    (wl::%dispatch-event sender event)))

(defun destroyed-proxy-dropper ()
  "Return wayflan's destroyed-proxy class and the function that drops an
event sent to one, as two values, or NIL and NIL when the loaded
wayflan lacks either. Both are looked up at run time: an older wayflan
has no drop path, and dispatch-events then falls back to
dispatch-message."
  (let* ((package (find-package '#:xyz.shunter.wayflan.client))
         (class-name (and package (find-symbol "WL-DESTROYED-PROXY" package)))
         (class (and class-name (find-class class-name nil)))
         (drop (and package (find-symbol "%DROP-EVENT" package))))
    (if (and class drop (fboundp drop))
        (values class drop)
        (values nil nil))))

(defun dispatch-events (display)
  "Read DISPLAY's next event and any others already waiting, and pass
each to dispatch-message unless it was sent to a destroyed proxy: drop
that event and close its fds, as wl-display-dispatch-event does, or
pass it on when wayflan has no drop path. Return the number of events
handled. Clear *dispatch-context* after each event. An error ends the
batch; the events still waiting are read on the next call."
  (setf *dispatch-context* nil)
  (multiple-value-bind (destroyed-class drop) (destroyed-proxy-dropper)
    (do ((events 0 (1+ events)))
        ((and (plusp events)
              (not (wl:wl-display-listen display)))
         events)
      (xyz.shunter.wayflan.wire:with-incoming-message
          ((wl::%wl-display-socket display) sender-id opcode buffer)
        (setf *dispatch-context*
              (list :step :read :object :unknown :id sender-id :opcode opcode))
        (let ((sender (wl::%find-proxy! display sender-id)))
          (if (and destroyed-class (typep sender destroyed-class))
              (funcall drop sender opcode buffer)
              (dispatch-message sender opcode buffer))))
      (setf *dispatch-context* nil))))

(defun report-dispatch-error (condition)
  "Log CONDITION, signalled by event dispatch, with the message context
in *dispatch-context*: the step, the object class and id, the opcode,
and the event when it was read."
  (let ((context *dispatch-context*))
    (if context
        (format t "~&; Rhizome: error in event dispatch (step=~(~A~) object=~(~A~) id=~A opcode=~A~@[ event=~(~A~)~]): ~A~%"
                (getf context :step)
                (getf context :object)
                (getf context :id)
                (getf context :opcode)
                (getf context :event)
                condition)
        (format t "~&; Rhizome: error in event dispatch: ~A~%" condition))))

(defun run ()
  "Start the rhizome window manager. Connects to the running river compositor."
  (setf *running* t
        *windows* (make-hash-table)
        *outputs* (make-hash-table)
        *seats* (make-hash-table)
        *output-workspace* (make-hash-table)
        *window-workspace* (make-hash-table)
        *minimized-windows* (make-hash-table)
        *pending-autofocus* nil
        *ipc-queue* nil
        *input-manager* nil
        *libinput-config* nil
        *river-input-devices* (make-hash-table)
        *libinput-devices* (make-hash-table)
        *sequence-state* :idle
        *launcher-active* nil
        *launcher-surface* nil
        *launcher-layer-surface* nil
        *launcher-scroll-offset* 0)

  (format t "~&; Rhizome: starting window manager~%")
  (format t "~&; Rhizome: connecting to river compositor...~%")

  ;; This process is the WM: only it may manage bar processes, and
  ;; the supervisor below keeps the bar alive
  (setf *wm-process-mode* t)

  ;; Where every file lives, read once from the XDG variables; then
  ;; move files left in their pre-XDG places, before anything reads them
  (resolve-base-directories)
  (migrate-legacy-files)
  ;; Load user configuration (config.lisp in the config directory).
  ;; The startup load is the :config source, matching reload-config
  ;; (an unbound source files the config's rules under :repl,
  ;; duplicating them on the first reload)
  (let ((*current-source* :config))
    (load-user-config))
  ;; Resolve the configured TrueType font for the in-process surfaces
  ;; (launcher, message window, prompts); falls back to the bitmap
  ;; font when freetype/fontconfig is unavailable.
  (font-ensure-initialized)
  ;; Remembered window placements (identifier-based)
  (load-window-state)
  ;; Hot-swap session state, if the previous WM detached (nil on a
  ;; fresh boot — the normal case)
  (load-takeover-state)
  ;; Keep the bar alive: river closing its layer surface (or any
  ;; other silent death) used to leave no bar until a manual toggle
  (start-bar-supervisor)

  ;; Idle management: swayidle with configurable lock/DPMS timeouts
  ;; (:idle (:lock-after 300 :dpms-after 600))
  (let ((lock-after (config-getf '(:idle) :lock-after :default 300))
        (dpms-after (config-getf '(:idle) :dpms-after :default 600)))
    (when (and lock-after (plusp lock-after))
      (let ((cmd (format nil "pkill -x swayidle 2>/dev/null; swayidle -w timeout ~A 'swaylock -f' ~Atimeout ~A 'wlopm --off *' resume 'wlopm --on *' &"
                         lock-after (if dpms-after (format nil "timeout ~A 'wlopm --off *' resume 'wlopm --on *' " dpms-after) "")
                         lock-after)))
        ;; Build the swayidle command with proper quoting
        (let ((args (list "swayidle" "-w"
                          "timeout" (format nil "~A" lock-after) "swaylock -f")))
          (when (and dpms-after (plusp dpms-after))
            (setf args (append args (list "timeout" (format nil "~A" dpms-after)
                                          "wlopm --off *"
                                          "resume" "wlopm --on *"))))
          ;; Kill any previous instance, then start
          (uiop:run-program '("pkill" "-x" "swayidle") :ignore-error-status t)
          (handler-case
              (progn
                (launch-user-program args)
                (format t "~&; Rhizome: idle manager started (lock after ~As)~%" lock-after))
            (error ()
              (format t "~&; Rhizome: swayidle not found — install it for idle management~%")))))))

  (wl:with-open-display (display)
    (setf *display* display)

    (let ((registry (wl:wl-display.get-registry display)))
      (setf *registry* registry)
      (push (lambda (event-name &rest args)
              (apply #'handle-registry-event registry event-name args))
            (wl:wl-proxy-hooks registry))

      ;; Initial roundtrip to discover and bind globals
      (wl:wl-display-roundtrip display)

      (unless *wm-proxy*
        (format t "~&; Rhizome: river_window_manager_v1 not found! Is river running?~%")
        (return-from run))

      ;; Hot-swap takeover: if the previous WM detached and this
      ;; process is its successor, put every output back on the
      ;; workspace it was showing (windows restore per-identifier
      ;; as they re-register; trees apply once they settle)
      (takeover-restore-output-workspaces)

      ;; Retroactively register outputs/seats with river_layer_shell_v1
      ;; (in case they were created before the layer shell global was bound)
      (when *river-layer-shell*

        (loop for output being the hash-values of *outputs* do
          (handler-case
              (let ((ls-output (rwm:river-layer-shell-v1.get-output
                                 *river-layer-shell* (output-proxy output))))
                (push (let ((output output))
                        (lambda (event-name &rest args)
                          (when (eq event-name :non_exclusive_area)
                            (bar-note-non-exclusive-area output
                                                         (fourth args)))))
                      (wl:wl-proxy-hooks ls-output)))
            (error (e)
              (format t "~&; Rhizome: retroactive output layer shell registration failed: ~A~%" e))))
        (loop for seat being the hash-values of *seats* do
          (handler-case
              (let ((ls-seat (rwm:river-layer-shell-v1.get-seat
                              *river-layer-shell* (seat-proxy seat))))
                (push (lambda (event-name &rest args)
                        (apply #'handle-layer-shell-seat-event event-name args))
                      (wl:wl-proxy-hooks ls-seat)))
            (error (e)
              (format t "~&; Rhizome: retroactive seat layer shell registration failed: ~A~%" e))))
        (format t "~&; Rhizome: registered ~D output(s) and ~D seat(s) with river_layer_shell_v1~%"
                (hash-table-count *outputs*) (hash-table-count *seats*)))

      (format t "~&; Rhizome: connected, managing ~D window(s), ~D output(s), ~D seat(s)~%"
              (hash-table-count *windows*)
              (hash-table-count *outputs*)
              (hash-table-count *seats*))

      ;; Start the status bar if configured
      (bar-apply-config)

      ;; Idle locker (swayidle) if (:lock :idle-seconds) is set
      (start-idle-locker)

      ;; IPC command socket (stumpish equivalent) and SLY server
      (when (config-getf '(:ipc) :enabled :default t)
        (start-ipc-server))
      (start-slynk)

      ;; Main event loop: poll the compositor socket and drain the IPC
      ;; queue so IPC commands execute on this (main) thread. Each pass
      ;; is a busy span for the stall watchdog until LOOP-IDLE-WAIT; a
      ;; watchdog that fails to start leaves the loop unwatched.
      (let* ((stall-watch (try-start-stall-watchdog
                           :fd (display-socket-fd display)))
             (*loop-watch* stall-watch))
        (unwind-protect
             (loop with frame-start = nil
                   while *running* do
               (note-loop-busy)
               (handler-case
                   (when (wl:wl-display-listen display)
                     (dispatch-events display))
                 (error (e)
                   ;; Events for proxies destroyed with their output arrive
                   ;; in a late stream after an unplug; each is CONSUMED
                   ;; (the message is read before the proxy lookup fails),
                   ;; so the loop stays healthy. Log the first, then stay
                   ;; quiet about the class.
                   (unless (and *dispatch-error-logged-p*
                                (search "WL-DESTROYED-PROXY"
                                        (princ-to-string e)))
                     (setf *dispatch-error-logged-p* t)
                     (report-dispatch-error e))))
               ;; River gone: stop, or the loop sleeps on a dead socket
               (when (display-connection-lost-p display)
                 (format t "~&; Rhizome: compositor connection lost~%")
                 (return))
               (ipc-drain)
               (message-drain)
               (prompt-drain)
               (prefix-drain)
               (takeover-wait-drain)
               (if (and *wm-proxy* (animations-running-p))
                   ;; Animating: start a frame at most once per
                   ;; interval, measured from the previous frame's
                   ;; start; until then, serve input from the socket
                   (let* ((now (get-internal-real-time))
                          (wait (animation-frame-wait frame-start now
                                                      *pending-manage*)))
                     (cond ((null wait)
                            (setf frame-start now)
                            (animation-drain))
                           ((not (wl:wl-display-listen display))
                            (loop-idle-wait display wait))))
                   (unless (wl:wl-display-listen display)
                     (loop-idle-wait display 0.05))))
          (stop-stall-watchdog stall-watch)
          (format t "~&; Rhizome: shutting down~%")
          ;; A detach hands the bar to the successor; everything else
          ;; stops it with the WM
          (unless *bar-handover-p*
            (stop-bar))
          (stop-ipc-server)))))

  (setf *display* nil
        *wm-proxy* nil))

(defvar *repl-server-port* nil
  "Port the slynk server started by START-SLYNK listens on, or NIL.")

(defvar *repl-server-starting* nil
  "True while a START-SLYNK thread is creating the server.")

(defvar *repl-server-lock* (bt:make-lock "rhizome-repl-server")
  "Guards *REPL-SERVER-PORT* and *REPL-SERVER-STARTING*.")

(defun repl-server-port ()
  "Return the port the slynk server started by START-SLYNK listens on,
or NIL when the server is disabled, not started yet, or failed to start."
  (bt:with-lock-held (*repl-server-lock*)
    *repl-server-port*))

(defun repl-server-create (port)
  "Load slynk and create a server on 127.0.0.1:PORT. Return the value of
SLYNK:CREATE-SERVER, the port the server listens on."
  (ql:quickload :slynk :silent t)
  (funcall (find-symbol "CREATE-SERVER" "SLYNK")
           :port port :dont-close t :interface "127.0.0.1"))

(defun start-slynk ()
  "Start a slynk (SLY) server on 127.0.0.1 when REPL-SERVER-SETTINGS
enables it, so the running WM can be driven from Emacs. The server is
created in a thread so loading slynk never delays WM startup;
REPL-SERVER-PORT returns its port once it listens.
When a server started here is running or still starting, start no
second one: log it and return the running port, or NIL while it starts.
Return NIL otherwise. A start failure is logged, never signalled."
  (multiple-value-bind (enabled port) (repl-server-settings)
    (let ((running nil)
          (start nil))
      (bt:with-lock-held (*repl-server-lock*)
        (cond (*repl-server-port* (setf running *repl-server-port*))
              (*repl-server-starting*)
              (enabled (setf *repl-server-starting* t
                             start t))))
      (cond (running
             (format t "~&; Rhizome: slynk (SLY) server already on port ~A~%"
                     running)
             running)
            ((and enabled (not start))
             (format t "~&; Rhizome: slynk (SLY) server already starting~%")
             nil)
            (start
             (handler-case
                 (bt:make-thread
                  (lambda ()
                    (let ((listening nil))
                      (handler-case
                          (let ((actual (repl-server-create port)))
                            (setf listening (if (integerp actual) actual port))
                            (format t "~&; Rhizome: slynk (SLY) server on port ~A~%"
                                    listening))
                        (error (e)
                          (format t "~&; Rhizome: slynk failed to start: ~A~%" e)))
                      (bt:with-lock-held (*repl-server-lock*)
                        (setf *repl-server-port* listening
                              *repl-server-starting* nil))))
                  :name "rhizome-slynk")
               (error (e)
                 (bt:with-lock-held (*repl-server-lock*)
                   (setf *repl-server-starting* nil))
                 (format t "~&; Rhizome: slynk failed to start: ~A~%" e)))
             nil)))))

(defun start-swank ()
  "Deprecated name for start-slynk."
  (start-slynk))

(defun stop ()
  "Stop the rhizome event loop."
  (setf *running* nil))
