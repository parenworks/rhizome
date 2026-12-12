#!/bin/bash
# Privileged setup (Omarchy only): run as root (sudo/pkexec). Installs
# the SDDM session registration (theme, wayland-sessions entry) and a
# global un-brick command (rhizome-restore-greetd).
#
# WARNING: this registers sessions for SDDM but does NOT make SDDM the
# display manager — and it must stay that way. On Omarchy >= 4.6 the
# boot chain (splash -> splash-hold handing the card to greetd's
# compositor on VT 1) assumes greetd; enabling SDDM black-screens boot
# (2026-12-11, recovered from a snapshot). Until Omarchy's login offers
# a session picker, start Rhizome from a TTY: ~/.local/bin/rhizome-session.
#
# Non-Omarchy users: skip this file. Register your display manager's
# own session entry instead — the Exec line is just
# ~/.local/bin/rhizome-session (see session/install.sh).
set -euo pipefail

STAGING="$(cd "$(dirname "$0")" && pwd)"

# The .desktop template carries __HOME__ because SDDM needs an absolute
# path and expands neither ~ nor $HOME.
if [ -z "${SUDO_USER:-}" ]; then
  echo "install-root.sh: run me with sudo from a user shell (SUDO_USER unset)" >&2
  exit 1
fi
USER_HOME="$(getent passwd "$SUDO_USER" | cut -d: -f6)"

# 1. Install the river compositor (needed by the Rhizome session)
omarchy pkg add river

# 2. Disable autologin so the greeter with session picker is shown.
#    NOTE: SDDM 0.21 parses ALL files in sddm.conf.d (no *.conf filter),
#    so the config must leave the directory entirely. Subdirectories are
#    not read, making sddm.conf.d/disabled/ a safe parking spot.
mkdir -p /etc/sddm.conf.d/disabled
for f in /etc/sddm.conf.d/autologin.conf /etc/sddm.conf.d/autologin.conf.disabled; do
  if [ -f "$f" ]; then
    mv "$f" /etc/sddm.conf.d/disabled/autologin.conf
  fi
done

# 3. Install the omarchy-sessions theme (a copy; the stock omarchy theme stays untouched)
rm -rf /usr/share/sddm/themes/omarchy-sessions
cp -r "$STAGING/theme" /usr/share/sddm/themes/omarchy-sessions

# 4. Register the Rhizome session so SDDM lists it
sed "s|__HOME__|$USER_HOME|g" "$STAGING/rhizome.desktop" \
  > /usr/share/wayland-sessions/rhizome.desktop

# 5. Point SDDM at the new theme (overrides 10-theme.conf / 99-omarchy-login.conf)
cp "$STAGING/99-theme-sessions.conf" /etc/sddm.conf.d/99-theme-sessions.conf

# 6. Install a global un-brick command so a SDDM-enabling mishap can be
#    repaired from anywhere (even a TTY on a black-screened boot), not
#    just from a checkout of this repo. A self-sufficient copy of this
#    directory goes to /usr/local/share; re-running install-root.sh
#    refreshes it. Skipped when run from that copy itself — rm -rf'ing
#    the directory the running script lives in would be self-destruction.
if ! [ "$STAGING" -ef /usr/local/share/rhizome/sddm ]; then
  rm -rf /usr/local/share/rhizome/sddm
  mkdir -p /usr/local/share/rhizome
  cp -r "$STAGING" /usr/local/share/rhizome/sddm
fi
cat > /usr/local/bin/rhizome-restore-greetd <<'WRAP'
#!/bin/bash
# Put Omarchy's own login (greetd) back as the display manager — the
# un-brick for a boot where SDDM got enabled. Run with sudo:
#   sudo rhizome-restore-greetd
exec bash /usr/local/share/rhizome/sddm/restore-greetd.sh "$@"
WRAP
rm -f /usr/local/bin/rhizome-restore-sddm
chmod 755 /usr/local/bin/rhizome-restore-greetd

echo
echo "Done. SDDM registration installed (dormant while greetd runs)."
echo "If SDDM ever gets enabled and boot black-screens: sudo rhizome-restore-greetd"
