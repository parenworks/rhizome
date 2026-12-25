# Rhizome — conventional front door.
#
# The real machinery lives elsewhere: ASDF/Quicklisp builds,
# session/install.sh installs, typst renders docs. This Makefile
# gives them the entry points users (and distro packagers) reach
# for by reflex.
#
#   make build    — compile-check the whole system (ASDF/Quicklisp)
#   make test     — run every test suite, aggregate, fail on any
#   make install  — session wiring into $HOME (idempotent)
#   make docs     — rebuild docs/testing-day.pdf
#   make clean    — purge this project's compiled fasl cache

SBCL      ?= sbcl
TYPST     ?= typst
HOME_DIR  ?= $(HOME)

SUITES    := animations decorations surface window-rules window-rules-reload floating frame-pruning \
             scratchpads \
             window-menu-action \
             unfloat-placement \
             placement-policy split-focus grow-frame focus-on-close float-centring dialog-placement \
             frame-cycling frame-cycle-skip-empty frame-cycling-heads \
             stumpwm-aliases stumpwm-group-eval-exec \
             focus-after-capture layer-focus workspace-focus \
             workspace-modes theming bar-guard bar-hide session-icons quickwins \
             bar-pointer-routing bar-adoption-build bar-active-screen compile-clean rounded-surface \
             groups interactivity workspace-restore workspace-switch-away workspace-numbering \
             command-table \
             takeover-float-position takeover-focus \
             takeover tray-menus display-brightness prompt-free-text palette-message pull-hidden \
             server-side-decorations client-fullscreen repl-server-config repl-server-port \
             sequence-finish dispatch-error \
             theme-roles \
             keymap-layers key-sequences key-grabs key-names shm-buffers modules bar-adoption network-menu bt-module bar-reserved-per-output \
             dbus notifications \
             module-sources output-rules-by-name output-hotplug find-output-pointer border-colours \
             ipc-socket-path ipc-command-args example-config layout-rule-frames \
             config-merge \
             ipc-reply-printing ipc-reply-frame-tree ipc-reply-framing ipc-request-decoding \
             ipc-client-lifecycle ipc-slow-client ipc-client-idle \
             mouse-focus \
             compositor-loss launch-directory bar-launch-core \
             multi-head output-focus ribbon-clip fullscreen-toggle frame-adoption bindings-overridable frame-outline titlebars xdg-paths bar-system-modules fselect colon-command \
             frame-outline-gating \
             keyboard-output \
             workspace-number-output \
             display-layout connector-match layout-move-workspaces \
             prefix-help-key \
             prefix-key-log \
             delete-command \
             float-stacking \
             drag-cancel \
             stall-watchdog \
             idle-wait \
             frame-pacing \
             workspace-slide \
             popup-output

.PHONY: all build test install docs clean help

all: build

help:
	@echo "Rhizome targets:"
	@echo "  make build    compile-check the system (ASDF/Quicklisp)"
	@echo "  make test     run all $(words $(SUITES)) test suites (aggregated)"
	@echo "  make install  session wiring into \$HOME (idempotent)"
	@echo "  make docs     rebuild docs/testing-day.pdf"
	@echo "  make clean    purge the project's fasl cache"
	@echo "Variables: SBCL, TYPST, SUITES (space-separated suite list)"

binary:
	@echo ";;; Building the standalone rhizome binary (deploy)..."
	@mkdir -p bin
	@$(SBCL) --non-interactive \
	   --eval '(ql:quickload :rhizome)' \
	   --eval '(setf rhizome::*bar-process-mode* t)' \
	   --eval "(setf rhizome::*rhizome-version* \"$$(git describe --tags --abbrev=0 | sed 's/^v//')\")" \
	   --eval '(sb-ext:save-lisp-and-die "bin/rhizome" :executable t :compression t :toplevel (function rhizome:main))'
	@echo ";;; binary OK: bin/rhizome (run: bin/rhizome | bin/rhizome --bar | bin/rhizome --version)"

build:
	@echo ";;; Building rhizome (compile check)..."
	@$(SBCL) --non-interactive \
	   --eval '(ql:quickload :rhizome)' \
	   --eval '(format t ";;; build OK~%")' \
	   --eval '(quit)'

# Each suite prints an "=== N passed, M failed ===" summary and
# exits non-zero on failure. A crashed suite prints no summary,
# which is itself the failure signal. Every suite runs; the target
# fails at the end if any suite failed or crashed. A "SKIP:" line a
# suite prints is repeated under its summary, and a run with any skip
# ends "GREEN WITH SKIPS" instead of "ALL SUITES GREEN". Run a subset
# with:
#   make test SUITES="surface decorations"
test:
	@echo ";;; Running $(words $(SUITES)) test suites: $(SUITES)"
	@failed=""; skipped=""; \
	for suite in $(SUITES); do \
	  log=$$($(SBCL) --non-interactive --load tests/$$suite.lisp 2>&1); \
	  out=$$(printf '%s\n' "$$log" \
	         | grep -o '[0-9]* passed, [0-9]* failed' | tail -1); \
	  if [ -z "$$out" ]; then \
	    echo ";;; $$suite CRASHED; the tail of its output:"; \
	    printf '%s\n' "$$log" | tail -15; \
	    failed="$$failed $$suite"; \
	    continue; \
	  fi; \
	  printf ';;; %-22s %s\n' "$$suite" "$$out"; \
	  skips=$$(printf '%s\n' "$$log" | grep '^SKIP:'); \
	  if [ -n "$$skips" ]; then \
	    printf '%s\n' "$$skips" | sed 's/^/;;;   /'; \
	    skipped="$$skipped $$suite"; \
	  fi; \
	  case "$$out" in \
	    *", 0 failed") ;; \
	    *) failed="$$failed $$suite" ;; \
	  esac; \
	done; \
	if [ -n "$$failed" ]; then \
	  echo ";;; SUITES FAILED:$$failed"; exit 1; \
	fi; \
	if [ -n "$$skipped" ]; then \
	  echo ";;; GREEN WITH SKIPS:$$skipped"; exit 0; \
	fi; \
	echo ";;; ALL SUITES GREEN"

install: build
	@bash session/install.sh

docs:
	@$(TYPST) compile docs/testing-day.typ docs/testing-day.pdf
	@echo ";;; docs/testing-day.pdf rebuilt"

clean:
	@rm -rf $(HOME)/.cache/common-lisp/*$(CURDIR) \
	       $(HOME)/.cache/common-lisp/*/*$(CURDIR)
	@echo ";;; fasl cache purged"
