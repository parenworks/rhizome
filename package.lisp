(defpackage #:rhizome
  (:use #:cl)
  (:local-nicknames
   (#:wl #:xyz.shunter.wayflan.client)
   (#:rwm #:rhizome.river-wm))
  (:export
   ;; Main entry point
   #:run
   #:main
   #:stop
   ;; Layout commands
   #:define-layout
   #:switch-layout
   ;; Command table
   #:define-command
   #:execute-command
   #:find-command
   #:command-names
   #:define-command-alias
   #:command-alias-names
   ;; Window operations
   #:focus-window
   #:close-window
   #:hide-window
   #:show-window
   #:propose-window-dimensions
   #:set-window-position
   #:set-window-borders
   #:all-windows
   #:windows-on-output
   ;; Output operations
   #:all-outputs
   #:output-current-layout
   #:output-width
   #:output-height
   ;; Multiple outputs
   #:current-output
   #:focus-output
   #:focus-next-output
   #:focus-previous-output
   #:focus-output-left
   #:focus-output-right
   #:move-window-to-output
   #:move-window-next-output
   #:move-window-previous-output
   #:move-window-output-left
   #:move-window-output-right
   ;; Seat operations
   #:all-seats
   #:clear-focus
   ;; Tiling operations
   #:split-horizontal
   #:split-vertical
   #:remove-split
   #:focus-next
   #:focus-previous
   #:focus-next-frame
   #:focus-previous-frame
   ;; Workspaces
   #:current-workspace
   #:switch-workspace
   #:move-window-to-workspace
   #:move-focused-window-to-workspace
   #:window-workspace
   #:workspace-count
   #:workspace-index-base
   #:workspace-to-display
   #:workspace-from-display
   #:workspace-name
   #:workspace-label
   #:switch-to-workspace-number
   #:add-workspace
   #:remove-workspace
   #:output-connector-name
   ;; Screenshot
   #:take-screenshot
   ;; Power
   #:shutdown-machine
   #:reboot-machine
   ;; IPC (stumpish equivalent) and SLY
   #:start-ipc-server
   #:stop-ipc-server
   #:ipc-socket-path
   #:ipc-send-command
   #:start-slynk
   #:start-swank
   #:repl-server-port
   ;; Interactive prompt and message window
   #:prompt-open
   #:prompt-close
   #:show-message
   #:run-notifications
   #:notify-desktop
   #:message
   #:windowlist
   #:workspace-list
   #:command-palette
   #:run-shell-command-prompt
   #:select-from-menu
   #:menu
   ;; Minor modes
   #:define-minor-mode
   #:define-minor-mode-key
   #:minor-mode-keymap
   #:enable-minor-mode
   #:disable-minor-mode
   #:enabled-minor-modes
   ;; Window selection expressions
   #:wse-matches-p
   #:wse-windows
   #:wse-map
   #:wse-count
   ;; Fuzzy matching
   #:fuzzy-match-p
   #:fuzzy-filter
   ;; Session management
   #:lock-screen
   #:logout-session
   #:logout-confirm
   #:start-idle-locker
   ;; Prefix key engine
   #:define-prefix-key
   #:define-keymap-key
   #:enter-prefix-mode
   #:exit-prefix-mode
   #:enter-command-mode
   #:enter-iresize-mode
   #:which-key-text
   #:enter-expose
   #:expose-restore
   #:scroll-toggle
   #:scroll-enter
   #:scroll-exit
   #:scroll-workspace-p
   #:scroll-focus-left
   #:scroll-focus-right
   #:scroll-viewport-left
   #:scroll-viewport-right
   #:workspace-type
   #:set-workspace-type
   #:cycle-workspace-type
   #:tray-show-menu
   #:set-prefix-key
   ;; Window marks
   #:window-marked-p
   #:toggle-window-mark
   #:toggle-mark-focused
   #:clear-window-marks
   #:move-marked-to-workspace
   ;; Frame dumps
   #:dump-frame
   #:restore-frame
   #:frame-dump-pathname
   ;; Floating windows
   #:float-window
   #:unfloat-window
   #:toggle-float
   #:toggle-float-focused
   #:goto-last-dialog
   #:window-floating-p
   #:window-float-x
   #:window-float-y
   #:window-float-width
   #:window-float-height
   ;; Frame trees
   #:frame-tree-for
   #:frame-leaves
   #:frame-windows
   #:current-frame-for
   #:frame-push-window
   #:frame-remove-window
   #:split-current-frame
   #:remove-current-split
   #:resize-current-split
   #:focus-frame
   #:focus-frame-direction
   #:cycle-frame-window
   #:move-window-to-frame-direction
   #:pull-window-into-current-frame
   #:pull-hidden-next
   #:exchange-window-direction
   #:frame-only
   #:frame-balance
   #:frame-clear
   #:set-workspace-tree
   ;; Frame placement policy
   #:placement-policy
   #:placement-options
   #:placement-new-frame-window
   #:placement-new-window-frame
   #:define-placement-policy
   #:workspace-focus-history
   ;; Window numbers, messages, fullscreen, clipboard
   #:window-number
   #:select-window-by-number
   #:renumber-windows
   #:lastmsg
   #:time-message
   #:toggle-fullscreen
   #:getsel
   #:putsel
   ;; Sequence control
   #:request-manage-dirty
   ;; Window access
   #:window-title
   #:window-app-id
   #:window-width
   #:window-height
   #:window-x
   #:window-y
   #:window-fullscreen-p
   #:window-hidden-p
   #:window-focused-p
   #:window-frame
   #:window-output
   ;; Keybindings
   #:define-key
   #:undefine-key
   #:key-binding
   #:setup-default-keybindings
   ;; Keymaps
   #:keymap
   #:keymap-p
   #:make-keymap
   #:keymap-name
   #:keymap-doc
   #:keymap-parents
   #:keymap-lookup
   #:keymap-bind
   #:keymap-binding-doc
   #:map-keymap
   #:keymap-keys
   #:*top-map*
   #:*prefix-map*
   #:bind-key-sequence
   #:event-binding
   #:event-binding-p
   #:sticky-keymap
   #:enter-sticky-keymap
   #:press-key
   ;; Keys
   #:kbd
   #:make-key
   #:key-keysym
   #:key-modifiers
   #:key-description
   #:sequence-description
   #:*modifier-map*
   #:set-modifier
   ;; Key events and the specials bound around a binding
   #:key-event
   #:key-event-key
   #:key-event-sequence
   #:key-event-seat
   #:*current-key-event*
   #:*current-seat*
   #:*prefix-argument*
   #:*focused-window*
   #:*mod*
   #:set-user-mod
   #:*mod-alt*
   #:*mod-super*
   ;; Configuration
   #:*config*
   #:configure
   #:reload-config
   #:set-window-rules
   #:config-pathname
   #:load-module
   #:module-directory
   ;; Where rhizome keeps its files (XDG base directories)
   #:config-directory
   #:data-directory
   #:cache-directory
   #:state-directory
   ;; Bar
   #:run-bar
   #:start-bar
   #:stop-bar
   #:toggle-bar
   ;; Hooks
   #:add-hook
   #:remove-hook
   #:clear-hook
   #:list-hooks
   #:run-hook
   ;; Eval prompt
   #:show-eval-prompt
   #:hide-eval-prompt
   #:eval-prompt-eval))
