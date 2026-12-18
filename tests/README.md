# Rhizome regression tests

Plain SBCL scripts that exercise window-management logic against
stubbed river requests. Run with:

    sbcl --non-interactive --load tests/workspace-restore.lisp
    sbcl --non-interactive --load tests/workspace-switch-away.lisp

- `workspace-restore.lisp` — switching back to a workspace must SHOW
  its previously hidden windows (regression: the show-gate was once
  inverted, hiding windows forever).
- `workspace-switch-away.lisp` — switching away must HIDE the old
  workspace's windows and SHOW the new one's, without redundant
  show/hide requests (which cause river manage/render loops).
- `window-rules.lisp` — app-id/title regex rules assign workspaces.
- `floating.lisp` — float/tile state, geometry clamps, interactive
  resize math, manage/render integration, and `:float` window rules.
- `float-centring.lisp` - where a new float first appears: centred on
  the frame holding its tiled parent window, on the active frame when
  the parent floats, else on its output's usable area; it follows a
  parent shown on another output; it is placed once its size is known
  and a later move is kept; a window already on screen floats where it
  is.
- `takeover-float-position.lisp` - across a handover a float keeps its
  saved position and size once its size arrives; a new float, and a
  restored float with no saved position, are still centred.
- `takeover-focus.lisp` - across a handover the window that had focus
  keeps it when another output's windows show afterwards, a window
  that maps after the handover still takes focus, and a window waiting
  for its output logs the saved connector name.
- `dialog-placement.lisp` - dialogs: a window with a parent floats on
  map unless `(:dialogs (:float nil))` or a matching rule with
  `:float nil` says otherwise, once per window, or when its parent
  arrives within two seconds of map; it goes to the active
  frame when the parent floats, is minimized, has no frame, or has a
  frame smaller than the dialog in either dimension; else to the
  parent's frame, with a `group:screen:frame` notice (length and colour
  from `:dialogs`) only when that workspace is hidden; a dialog that
  would overhang its output moves back onto the usable area;
  `goto-last-dialog` (command, export, C-t d) shows and focuses the
  last dialog that opened on a hidden workspace, and with none, or
  once it has closed, changes nothing and shows a message.
- `focus-on-close.lisp` - focus recovery when a window closes: the next
  window in its frame (or the next column of a scroll ribbon), else the
  newest window on its workspace, else a cleared seat; focus and clear
  requests reach river only in the manage pass; unfocused closes and
  windows on other workspaces or outputs leave focus alone.
- `focus-after-capture.lisp` - keyboard focus returns to each seat's
  focused window when the prefix capture, a prompt, the eval prompt, a
  context menu, or the launcher closes; focus state does not change, and
  a missing or closed window gets nothing.
- `layer-focus.lisp` - layer shell focus events delivered as wayflan
  reads them: focus_none gives each seat's focused window the keyboard
  back in the next manage pass without changing focus state, except
  while the prefix capture is open, when it is logged and queues
  nothing; focus_exclusive and focus_non_exclusive are logged and queue
  nothing; a missing or closed window gets nothing. Leaving a key
  sequence and opening the next in one step leaves no window focus
  queued, a queued focus clear is kept, and closing the last sequence
  gives the window its focus back. While a sequence is open, a window
  mapping, the focused window closing, or an IPC focus command sends
  river no window focus; when it closes, the window the window manager
  focused in the meantime gets it.
- `popup-output.lisp` - which output the keyboard popups open on, and
  how the message window fits it:
  - the prefix capture, the message window, the prompt, and the eval
    prompt open on the current output's wl_output, and on none (river
    places them) with no current output or one with no bound wl_output;
  - a message showing on another output moves to the current output,
    keeping its text and time on screen, and draining again opens no
    further window; a live message whose window the compositor closes
    opens again on the current output; an error while a message moves
    is logged and hides the message;
  - the message window fits a narrow output, keeps a margin at each
    side of a tiny one, and resizes when it moves to a narrower output
    or a mode change narrows or shortens its own; a line wider than the
    window wraps so every line drawn fits inside it; on a short output
    the text is cut and a marker takes the last line;
  - the which-key help for the default keymap fits the window on a wide
    and a narrow output, and after moving from a wide output to a
    narrow one; each entry narrower than the window stays on one line,
    and only an entry wider than the window wraps;
  - a wl_output whose registry global goes away is released and no
    longer bound, so no popup names it.
- `frames.lisp` — frame tree operations: splits, merges, resizes,
  directional focus, cycling, tree construction from rectangles,
  layout templates, and manage/render integration.
- `frame-pruning.lisp` - empty-frame pruning: frames a user split makes
  survive manage passes and the move of their last window; frames a new
  window split open still close with it; `(:frames (:prune-empty :never))`
  keeps every empty frame and `:always` prunes user splits too; removing a
  split or collapsing to one frame leaves nothing marked.
- `unfloat-placement.lisp` - where a float lands when it returns to the
  tiling, on its own output: the empty frame under its centre, else the
  empty frame nearest its centre, else a new half of the largest frame.
  Ties go to the frame nearest the centre, then to tree order; a float
  with no known size takes the first frame in tree order.
- `placement-policy.lisp` - frame placement policy: by default a split
  fills its new half with the most recently focused hidden window and a
  new window enters the focused frame; `:new-frame :empty`, the
  `:new-window` preferences (`:empty`, `:last`, `:unfocused`, functions),
  a custom policy class selected by name, the fallback for an unknown
  name, and the workspace focus history.
- `split-focus.lisp` - the current frame after a split: it stays on
  the original half, with or without a focused window, so a second
  split divides that half again; the placement policy still fills the
  new half.

- `grow-frame.lisp` - grow-frame and grow-frame-to-edge: a frame grows
  into the neighbour that shares its whole edge, sibling or not, or to
  the screen edge across every frame in the way; absorbed windows queue
  behind the shown window and none is lost. A frame over 3/4 of the
  axis grows to the edge in one press, even where several frames share
  that edge, falling back to one step when that is refused; exactly 3/4
  takes one step. A frame spanning the whole screen on the growth axis
  splits in half, its shown window taking the half on the growth side
  and the other half keeping the queue. A split neighbour, a taller or
  wider neighbour, a screen edge the frame only touches, an empty frame,
  a frame in the way that runs past the frame's sides, and a result no
  split tree can hold are each refused with a reason and an unchanged
  tree.

- `frame-adoption.lisp` - every tiled window stays in a leaf of its
  workspace's tree: the manage pass that splits a frame for a new window
  proposes both halves their size, and a window whose frame left the tree
  (a layout switch while minimized, removing a split, expose) is adopted
  again with a log line; a new window never follows a stale frame.- `parity.lisp` — Alt+drag pointer bindings (drag floats tiled
  windows), the C-t h help system, describe-key, move-window-to-frame,
  and `:output` window rules.
- `quickwins.lisp` — StumpWM quick-wins: window numbering (1..9, 0,
  overflow, reuse, renumber), pull/exchange/only/balance/fclear,
  lastmsg/time, quit-confirm, fullscreen request queueing, F-keys.
- `client-fullscreen.lisp` - client fullscreen and exit-fullscreen
  requests queue the same manage-pass request as C-t F11; the
  requested output is used when river still reports it, otherwise
  the window's own output.
- `interactivity.lisp` — multi-line messages, which-key hints,
  iresize (arrows resize until Enter/Esc), and command mode (sticky
  prefix: multiple commands until Escape).
- `medium3.lisp` — frame dump/restore round-trips (shape, rects,
  window placement, output scaling, missing/unmentioned windows),
  window marks lifecycle and move-marked, and set-prefix-key's key
  spec parsing and binding swaps.
- `bigger1.lisp` — minor modes (precedence over the prefix map,
  stacking order, enable/disable), WSE expressions (and/or/not/any,
  float/marked/number selectors, :wse window rules), and fuzzy
  matching (subsequence + substring-first ranking).
- `scroll.lisp` — the niri-style ribbon: enter/exit transitions
  (frame order becomes column order, dynamic re-adoption on exit),
  column geometry, viewport clamping, focus-follows-visibility,
  close-pruning with focus recovery, arrivals next to focus, floats
  leaving the ribbon, toggling, and pipeline dispatch routing.
- `dbus.lisp` - the pure-CL DBus wire layer: the bus path taken from
  `DBUS_SESSION_BUS_ADDRESS`, marshalling roundtrips for every wire
  type (including the header a(yv) array), recorded Notify calls, a
  connection's reader thread on a socket pair (a message that does
  not parse, a big-endian message, and one over the length limit are
  dropped and reading goes on; a length past the protocol maximum
  shuts the connection down; messages and :closed queue in arrival
  order), then LIVE integration on a private `dbus-daemon` started
  for the run:
  SASL auth, Hello, ListNames, RequestName/GetNameOwner round-trip,
  Properties.Get on the broker, and the reader thread. The live section
  connects only when the bus path is the private daemon's socket and
  otherwise fails without connecting; a control check sets the usual
  session bus address and confirms that refusal. The live section is
  skipped when `dbus-daemon` is not installed or does not start.
- `expose.lisp` — the C-t Return window overview: grid geometry
  (aspect-fit, bar offset), layout round-trip (floats, frame
  membership, per-frame order, focus), digit/arrow/Return/click
  picking, and refusal with too few windows.
- `bar-guard.lisp` — the bar fork-bomb regression: the bar process
  (*bar-process-mode*) must never spawn or stop bars, no matter what
  the user config asks for; bar-apply-config / toggle-bar / start /
  stop all refuse there, and start/stop-bar now reap orphan bars.
- `bar-hide.lisp` - toggle-bar hides and shows the running bar
  process instead of restarting it, and the bar reads :bar-hidden from
  the WM snapshot. The bar's space is reserved only while river reports
  an exclusive zone at least as tall as the bar. A configure that
  leaves the :bar settings alone keeps the bar, and two concurrent
  starts launch one process.
- `session-icons.lisp` — session management (lock command building,
  swayidle arming, logout confirm flow) and the bar icons module
  (icon discovery, 16x16 scaling, caching, per-entry actions).
- `repl-server-config.lisp`: how the REPL server settings resolve.
  `:slynk` is read, an older `:swank` entry is honoured while `:slynk` is left at its
  defaults, `:slynk` wins when both are set, and the defaults apply.
- `repl-server-port.lisp`: `repl-server-port` reports the port once the server
  listens, and a second `start-slynk` starts no second server. Server creation
  is stubbed; no slynk server is started.
- `hooks-and-eval.lisp` — hook firing/removal/error isolation and the
  eval prompt's evaluator.
- `keymap-layers.lisp` - keymap objects (parents, shadowing,
  enumeration) and the user/default layering: user bindings win over
  defaults whether made before or after them, and survive repeated
  manage sequences, set-user-mod, and set-prefix-key; reload-config
  replaces the user layer; define-key, define-prefix-key and
  define-keymap-key keep working.
- `key-sequences.lisp` - kbd parsing (C M s H A S, sequences), a
  direct key bound to a keymap (s-x then f), modifiers on later keys
  of a sequence (s-x C-M-f), the prefix key as an ordinary binding
  (C-t, C-', set-prefix-key to s-t), zero-argument and event-taking
  bindings with their specials, sticky keymaps, and grabs skipped for
  an unmapped modifier until set-modifier maps it.
- `prefix-help-key.lisp` - `?` in the prefix map shows the same
  bindings listing as `C-t h b`, under the default prefix key and after
  set-prefix-key moves it, and adds no top-level grab. A user binding
  or unbind of `?` overrides the default and holds through a rebuild
  of the defaults and a move of the prefix key. One section presses
  `C-t ?` as river delivers it: Shift with evdev 53.
- `prefix-key-log.lisp` - with debug event logging on,
  `(:debug (:events t))`, the prefix capture logs each key it handles by
  name, and the keyboard handler logs a key with no keysym by its evdev
  code. Keys enter at prefix-handle-key and as wl_keyboard key events.
- `key-grabs.lisp` - grab sync against stubbed river requests: river
  grabs exactly the first keys the top keymaps bind; binding,
  unbinding, undefine-key, set-user-mod, set-modifier, set-prefix-key,
  clearing the user keymaps, and seats coming and going move only the
  grabs that change; a sync with nothing changed sends no requests; an
  undefined key inside a sequence runs nothing.
- `key-names.lisp` - key names and keysym printing: kbd reads
  ISO_Left_Tab and the brightness, volume, and mute keys,
  key-description prints them back, and a keysym prints as its name,
  as its character (Latin-1, legacy, and Unicode keysyms), or as #N,
  in which-key text and the key-pressed log, while its binding still
  runs.
- `multi-head.lisp` - two side-by-side outputs: which output is
  current (focus, last selection, pointer), new windows opening on
  it, focusing the next/previous/left/right output (an empty one
  clears focus), moving a window across outputs (frame left behind
  and pruned, adoption on the target, float offsets), and IPC
  commands acting on the current output.
- `keyboard-output.lisp` - keyboard commands and new windows act on
  the output holding keyboard focus, whatever the pointer rests on:
  focusing a frame (an empty one included) and a workspace switch
  that clears focus make their output current; a prefix key sequence
  keeps the output current at its prefix key for its own commands
  and leaves no trace once it runs a command, is aborted, times out,
  or fails to open its capture surface; the pointer's output counts
  only before focus first lands; and sloppy focus still moves
  keyboard focus.
- `workspace-number-output.lisp` - after focus-next-output moves
  keyboard focus off the first output, a digit in the prefix map,
  MOD with a digit, and a workspace number with no output named all
  switch the workspace of the output focus moved to; the first
  output's workspace stays as it was.
- `layout-move-workspaces.lisp` - per-screen workspace counts across
  a layout move that swaps two outputs of different sizes: with
  `(:workspaces (:count 4 :screens (("DVI-D-1" :count 9))))`, no
  window leaves DVI-D-1's workspaces 5 to 9 whichever half of the move
  arrives first, a lower count configured mid-move is fitted once
  every output is named, a fit deferred by an unplug's done runs when
  the output is removed, and without output-management heads a count
  still fits at once.
- `ribbon-clip.lisp` - a ribbon on the second of two outputs: a
  column wholly outside its output is hidden, a column across an
  edge is clipped to the output's usable area, and the clip clears
  once the column is back on screen.
- `ipc.lisp` — command dispatch and a real unix-socket round-trip
  (server thread + client thread + main-thread queue drain).
- `display-brightness.lisp` - display menu brightness argv: signed
  steps use brightnessctl's relative N%+ / N%- syntax, absolute levels
  plain N%.
- `prompt-free-text.lisp`: Enter on a prompt opened without candidates
  completes with the typed text (and with nothing when it is empty),
  Enter on a candidate prompt still needs a matching candidate, and the
  shell prompt launches the command typed into it.
- `palette-message.lisp` - the message a command leaves on screen when
  run from the command palette or over IPC: the command's own message
  stays, a non-empty reply is shown when the command showed nothing,
  and an empty reply never replaces a message.
- `window-menu-action.lisp` - a window-menu entry chosen with Enter or
  with a left click runs on the window the menu was opened for, and
  closing the menu still clears that window; the menu's Restore entry
  restores a minimized window on both paths, and each Move to workspace
  entry moves the window to the workspace it names. No action runs for a
  window that closed while its menu was open.
- `command-table.lisp` - a command defined from another package
  through the exported API runs through execute-command, the IPC
  dispatcher, and the command palette, and describe-command shows its
  docstring; redefining it replaces the handler and the docstring.
- `pull-hidden.lisp` - pull-hidden-next and its previous direction:
  hidden windows cycle in window-number order whatever order the
  workspace lists them in, wrapping at either end; unnumbered windows
  come after the numbered ones.
- `server-side-decorations.lisp`: decoration_hint handling, use_ssd
  and use_csd sent only in the manage pass, the
  `(:windows :decorations)` key, and set_tiled edges for tiled windows.
- `sequence-finish.lisp` - a manage or render step that signals an
  error is logged by name, the remaining steps still run, and
  manage_finish / render_finish is sent exactly once, so the sequence
  never stays open; a normal pass runs its steps in order.
- `dispatch-error.lisp` - an event dispatch error names the step (read
  or dispatch), the object class and id, and the opcode; a read on a
  destroyed proxy reports step=read, and a handler error also names
  the event read.
- `workspace-focus.lisp` - keyboard focus across workspace changes:
  switching to an empty workspace clears focus; switching back focuses
  the window last focused there, or the newest unminimized window
  there; moving the focused marked window off the visible workspace
  hands focus to a window that stays; and when the focused window is
  moved, the view follows the window and it keeps focus.
- `workspace-numbering.lisp` - workspace numbers, counts, and names:
  the display base (0 or 1) at the keys, IPC, the picker, window
  rules, and `:types`; per-screen counts and names keyed by connector
  name; a smaller configured count moving windows to the screen's
  last workspace; add-workspace and remove-workspace; reload-config
  restoring the configured count; and the bar's per-screen cells and
  clicks.
- `shm-buffers.lisp` - layer-surface shm buffers: repeated configures
  of one surface hold one shm file, and tearing down the bar, the
  message window, the prefix capture surface, the prompt or the eval
  prompt leaves none; a second teardown is harmless. Covers the
  compositor closing each overlay, a second message arriving before
  the first is configured or during a resize (one surface, one
  buffer), and reopening an overlay over a state that still holds a
  buffer.
- `rounded-surface.lisp` - the antialiased rounded-rectangle helpers:
  the signed distance from a point inside, outside, and on the outline
  of a rounded rect (corner arc included, radius clamped to half the
  shorter side), edge coverage of 1, 0, and partial across an edge, a
  corner pixel the arc crosses being partly covered, the premultiplied
  pixel of a fill under a border, and the counter of distance calls.



- `modules.lisp` - load-module: only .asd-carrying directories in
  the module directory are registered with ASDF, an unknown module
  fails quietly, the first load loads the system, the second is an
  idempotent no-op, and the registry never duplicates an entry.
- `bar-adoption.lisp` - a WM restart adopts a surviving bar instead
  of cold-starting a fresh one: pgrep parsing, adoption in start-bar
  (extras reaped, nothing launched), adopted liveness in bar-alive-p,
  and the handover flag. All subprocess calls stubbed.
- `bt-module.lisp` - the bluetooth module: parse, placeholder-name
  filtering, the menu's noise gate (a MODULE, like network-menu).
- `bar-adoption-build.lisp` - a WM adopts a surviving bar only when
  the build the bar recorded in its per-pid file under
  `XDG_RUNTIME_DIR` (or `/tmp` when that is unset) matches the WM's own
  build, and an unknown build matches nothing. The WM that launches a
  bar records the build under the new pid, so a successor adopts a bar
  that is still loading. When no surviving bar of this display
  matches, each one is stopped by pid, with one log line naming it and
  saying whether it has another build or no readable build, and a
  fresh bar is launched. A bar is of this display when its
  `WAYLAND_DISPLAY` and the WM's resolve to one socket path, a
  relative name under that process's own `XDG_RUNTIME_DIR`, and never
  when its environment cannot be read; an environment holding bytes
  that are not UTF-8 is still read. A bar of another display is never
  touched, and no bar is stopped by name. stop-bar stops the adopted
  bar by its pid, each bar stopped by pid loses its build file, and a
  restart for changed settings logs no replacement for the bar it just
  stopped. The build identity covers every source
  component and changes with file contents. The build file is written
  mode 0600, and forget-bar-build removes it. pgrep, kill, pkill, and
  process launch are stubbed.
- `network-menu.lisp` - the network configurator (a MODULE: the
  suite loads rhizome-net from the repo's modules/ directory the
  way a user loads it): nmcli terse-line
  parsing (escaped colons in SSIDs), scan dedupe by SSID (strongest
  band wins) and signal sort, signal bars, connect/toggle argv.
  All nmcli calls stubbed.
- `bar-reserved-per-output.lisp` - the layout reserves bar space per
  output: zone reported on A reserves on A, hidden on B reserves
  nothing on B, no reports fall back to config, and the no-argument
  form keeps any-output semantics.
- `bar-pointer-routing.lisp` - with a bar on each of two outputs, a
  left click acts on the clicked bar's own hitboxes: a workspace cell
  switches that workspace on that bar's connector, a module runs its
  `:on-click` command, and a click on a bar with no hitboxes, or on a
  surface that is no bar's, runs nothing. The hover veil is drawn only
  on the bar under the pointer, and moving to another bar over a module
  of the same name redraws it there.
- `bar-active-screen.lisp` - under `(:bar :active-screen t)` with two
  outputs, the bar of the output holding keyboard focus takes the
  `:bar-background-active` body and a 1.5 px `:bar-outline-active`
  outline, with no underline strip, while the other bar takes the
  inactive background and the 1 px `:bar-border` hairline. With
  `(:bar :active-glow t)` as well, the focused bar takes a glow in its
  padding. With the setting off, or with one output, every bar is
  inactive. Also covers:
  - the theme elements and the outline widths;
  - the glow, off by default, and its falloff;
  - the surface padding, which stays inside the band the bar reserves,
    takes no pointer input, and leaves clicks and hover on the module
    under the pointer;
  - the unpadded surface requests and paint, which match the plain
    rounded or full-strip bar;
  - the underline strip, drawn on the focused bar with
    `:active-screen` off;
  - the cache of the static layers: an equal spec reuses the layers,
    and a focus or glow strength change repaints them.

  Surface requests and text drawing are stubbed.
- `module-sources.lisp` - named sources own what they register: a
  module's keybindings and window rules survive reload-config (#25),
  the :config source is replaced wholesale by re-reading the file,
  effective rules order :config first, and set-window-rules nil
  empties a source.
- `ipc-socket-path.lisp` - the WM and session/rhizome-cmd name the
  same socket: $XDG_RUNTIME_DIR/rhizome.sock, or /tmp/rhizome-UID.sock
  when XDG_RUNTIME_DIR is unset or empty. The client's path is read
  from its "no socket" message; no socket is opened.
- `ipc-command-args.lisp` - IPC command lines reach their handlers
  with each argument parsed once: select-window, pull, move-marked,
  and resize-split take an integer argument over IPC or a string one
  from execute-command; wse and putsel take the rest of the line,
  spaces included; scratchpad with no argument keeps the default
  scratchpad. Downstream calls stubbed.
- `ipc-reply-printing.lisp` - IPC and eval-prompt replies print any
  result, a frame or a circular list included, as a bounded string
  without killing or hanging the WM; a value that cannot be printed,
  or an error from the command, comes back as an error line, and
  ordinary replies are unchanged. A reply holding non-ASCII text, or
  one longer than a single read, reaches the client whole.
- `ipc-reply-frame-tree.lisp` - a command whose handler returns a
  frame tree built with split-frame beside a circular list, dispatched
  as an IPC command line, gets a bounded reply that starts with
  `(#S(FRAME`, and the next command still answers.
- `ipc-reply-framing.lisp` - a reply that spans several lines reaches
  the Lisp client and session/rhizome-cmd whole. On the wire every
  reply is one line, with a newline sent as \n and a backslash as \\,
  so a reply holding neither keeps its exact octets.
- `ipc-request-decoding.lisp` - a request whose multi-byte UTF-8
  character arrives split across two reads decodes intact.
- `ipc-client-lifecycle.lisp` - a reply queued for a client that has
  gone is dropped and never reaches a descriptor that reused the
  client's number; a client that shuts its write side after its
  request still gets the reply.
- `ipc-slow-client.lisp` - a client that sends commands and never
  reads their replies cannot stall the thread that drains the command
  queue (the WM's main thread).
- `ipc-client-idle.lisp` - a client that neither reads its replies
  nor sends for `*ipc-client-idle-seconds*` is dropped, so it cannot
  keep other clients from being served; a client that reads slowly
  but steadily, even 16 KiB at a time, keeps its connection and gets
  every reply. Every drop for a deadline or the output cap writes one
  log line naming its reason.
- `stall-watchdog.lisp` - a main-loop pass longer than
  `(:debug :stall-ms)` logs one `[stall]` report: a start line with
  its start time, the main thread's backtrace naming the stalled
  function, and an end line with its length. A main thread blocked in
  its idle wait while input is pending gets the same report under its
  own start and end lines. An idle wait with no input pending, a
  normal loop, and `:stall-ms nil` log nothing; a malformed
  `(:debug ...)` logs one line; a late watchdog wake logs one line.
  The backtrace capture decompresses no debug info on the stalled
  thread, with the caches emptied first, and leaves a blocking read,
  poll, sleep, and Wayland read to complete with the right result.
  With interrupts disabled the backtrace is reported unavailable; a
  stall that ends during the wait says so; a stall no check caught
  over the threshold gets one line. Two watched loops keep their own
  watches, and a watchdog that fails to start leaves the loop running.
  `run` marks its passes and waits only through the marked wait.
- `example-config.lisp` - examples/config.lisp loads without
  signalling, the values it marks as defaults are the defaults, and
  every `rhizome-cmd` command it names exists.
- `config-merge.lisp` - config merging: two config plists merge key by
  key at any depth, keyword values included, so a group named in an
  override keeps the keys the override leaves out; bar module lists,
  `:new-window` preference lists, and window rules replace wholesale,
  an icons module or a function symbol included; `configure` of
  `:pointer` keeps `:warp-on-switch`.
- `layout-rule-frames.lisp` - a window rule's :layout: the rule's
  workspace stores the layout and its frame tree is rebuilt from the
  layout's template, with the matching window in it even before it
  has an output; the output's layout mirror follows only the
  showing workspace; a repeated match keeps the frames; an unknown
  layout changes nothing.
- `output-rules-by-name.lisp` - a window rule's :output takes the
  output's wl_output name (survives reordering) alongside the
  1-based index; unknown names place on nothing.
- `output-hotplug.lisp` - P4: output removal migrates its windows
  to a survivor (workspace numbers kept), the dead output's frame
  trees drop, and removing the last output does not crash.
- `display-layout.lisp` - the `(:displays (:layout ...))` output
  layout: relative placement against heads of different sizes,
  normalization to a 0,0 origin, explicit positions, mode and scale
  overrides (a fractional scale placing at the truncated width),
  matching by connector name ignoring case or by description, heads
  named but absent, heads present but not named, the no-op when the
  layout already holds, the log lines, each configuration destroyed
  once answered, the automatic apply on the output manager's done
  event, the layout sent again after a cancellation, a done skipped
  while pending, or a layout configured while pending, the bound on
  retries when the compositor always rejects or cancels, config reload,
  and the display-layout command. The last cases send a two-head
  configure form and follow the compositor's answer until HDMI-A-1
  sits left of DVI-D-1.
- `connector-match.lisp` - which output-management head names a
  river output: enabled, at the output's position, and of its logical
  size where both are known (scale, fractional scale, and quarter
  turns included). While a layout move is half delivered, an output
  at a head of another size takes no connector name rather than that
  head's, and per-screen workspace counts do not cross over between
  outputs of different sizes.
- `window-rules-reload.lisp` - window rules across real reloads of a
  throwaway config file and module: each reload leaves one copy of a
  source's rules, a rule removed from the file is gone, a changed rule
  is replaced, the config file's rules match first, and sources keep
  the order in which they first set rules.

- `bindings-overridable.lisp` - every default key binding, enumerated
  from the default keymaps, rebound, unbound, and moved to a new key from
  a user init, whether the init loads before the defaults exist (WM
  start) or runs after them. The user's choice, and every other
  default, holds through manage sequences, set-user-mod, set-prefix-key,
  a rebuild of the defaults, reload-config, an output hotplug, and
  configure. Also covers a user key inside a default sub-keymap (C-t h,
  C-t M, C-t e), and an unbind on a literal modifier across
  set-user-mod.

- `frame-outline.lisp` - the focused-frame outline: which frame and
  output carry it (empty or occupied frames, after frame focus moves,
  splits and removals), when it hides (fullscreen, scroll and floating
  workspaces, switched off), the theme settings, the ring pixels, and
  the shell surface lifecycle (one per output, redraw only on change,
  destroyed with its output).

- `frame-cycling-heads.lisp` - fnext and fprev across outputs: the
  order of the stops from the focused output, wrapping both ways, and
  fprev as the reverse. A scroll ribbon or a floating workspace has no
  stop, and a ribbon's state is never changed; starting on a ribbon
  moves to the first stop after it, and a lone ribbon over a split
  frame tree leaves focus alone. An output showing fullscreen windows,
  tiled, floating, or in a ribbon column, has them as its only stops,
  on any workspace type, and landing focuses one. A fullscreen window
  its frame does not show, or one in a ribbon column scrolled out of
  view, is no stop. Expose
  hides only its own output. Focus on a window that is no stop starts
  fnext at that output's first stop and fprev at its last.
  `:cycle-skips-empty` across outputs, and `o` in the prefix map runs
  fnext before and after set-prefix-key moves the prefix key.

- `titlebars.lisp` - float titlebars: which windows carry one (a plain
  float does; a tiled window, a window with a parent, a fixed-size
  window, a CSD-only window, a window whose rule sets `:titlebar nil`,
  and a fullscreen, maximized or minimized float do not, nor any window
  when titlebars are off or decorations are left to clients), the
  strip's height, geometry, colours and title fitting, redraws only when
  the title, size, focus or colours change, a new buffer on any size
  change, teardown when the window tiles, goes fullscreen or closes,
  a press on the strip starting a move, and a float with a strip kept
  below the bar.
- `scratchpads.lisp` - the scratchpad module and the minimize paths:
  hiding a scratchpad, a client's minimize request, and the window
  menu's Minimize each send one river hide in the next render pass;
  showing a scratchpad and the menu's Restore each send one show;
  reloading the module adds no second hook handler, and launching a
  scratchpad and claiming its window leave the `:window-created`
  handlers as they were; a scratchpad centres on its own output's
  usable area (or the current output while it has none yet), 50
  pixels below that output's bar; a scratchpad claimed before its
  client commits a size centres again on that first size, and only
  that one; every show moves a scratchpad's decorated frame (titlebar
  and border included) back inside its output's usable area, and one
  already inside keeps its position; a frame that fits keeps its size,
  and one larger than the area shrinks to fit with one log line; hiding a
  scratchpad, a minimize request, and the menu's Minimize each move
  the focus to a visible window on the workspace, or clear it when
  none is left, and showing a scratchpad focuses it; after a minimize
  request or the menu's Minimize one toggle shows the scratchpad, and
  after the menu's Restore, the menu's Move to workspace, or a move to
  another workspace or output one toggle hides it; each way of
  restoring a minimized window runs `:window-restored` once, and
  moving a window that is not minimized runs it not at all.
