#!/bin/bash
# Un-brick: put Omarchy's own login (greetd) back as the display manager.
#
# NEVER re-enable SDDM on Omarchy >= 4.6 (learned 2026-12-11, the hard way,
# recovered from a btrfs snapshot): Omarchy's boot chain (splash ->
# omarchy-splash-hold handing the DRM card to greetd's compositor on VT 1)
# assumes greetd. With SDDM enabled instead, its X greeter starts on VT 2,
# never surfaces on this hybrid-NVIDIA hardware, the splash-hold lets go
# after 20s with no session on the card, and the machine sits at a black
# screen. Symptom: black screen after the boot splash, on any reboot after
# anything enabled SDDM.
#
# Run with sudo — from a working session, or from a TTY (Ctrl+Alt+F3) on a
# black-screened boot — then reboot:
#
#   sudo bash session/sddm/restore-greetd.sh
#
# Idempotent: safe to run any time.
set -euo pipefail

if [ -n "${SUDO_USER:-}" ]; then
  :
elif [ "$(id -u)" -eq 0 ]; then
  echo "; running as root directly (no SUDO_USER)"
else
  echo "restore-greetd.sh: run me with sudo" >&2
  exit 1
fi

# Omarchy's greetd config must exist; omarchy-system-login writes it.
if [ ! -f /etc/greetd/config.toml ]; then
  echo "restore-greetd.sh: /etc/greetd/config.toml missing — run instead:" >&2
  echo "  sudo omarchy-system-login ${SUDO_USER:-<user>}" >&2
  exit 1
fi

# Disable sddm first: removing its display-manager.service alias lets
# greetd's take its place cleanly (no symlink fight).
systemctl disable sddm >/dev/null 2>&1 || true
systemctl enable greetd

echo "; greetd re-enabled as the display manager (takes effect at next boot)"
echo "; Rhizome remains startable from a TTY login: ~/.local/bin/rhizome-session"
