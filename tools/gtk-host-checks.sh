#!/bin/bash
# Runs the GTK 4 host's checks (tests/linux/gtk-host-checks.rkt, rally #53) the way CI does: in a
# D-Bus session of their own with an AT-SPI bus and a stand-in settings portal, first on Xvfb (X11),
# then on a headless Weston (Wayland) at scale 2. Usage, from the repository's root:
#   dbus-run-session -- tools/gtk-host-checks.sh
# Needs: Xvfb (xvfb-run), weston, at-spi2-core, python3 with gi (Gio, Atspi), xdotool, and
# native/rally-accesskit built (cargo build --release there) for the accessibility check.
set -u
cd "$(dirname "$0")/.."
status=0
here=$PWD
python=$(command -v python3.12 || command -v python3)
# a GTK or GLib critical is a bug in how Rally calls them: fail on one instead of only printing it
export G_DEBUG=fatal-criticals
# in the C locale Racket cannot write a path with letters outside ASCII
export LANG=${LANG:-C.UTF-8}

# the portal answers once it has its name, which takes a busy machine more than a moment
portal_ready() { gdbus wait --session --timeout 20 org.freedesktop.portal.Desktop; }

/usr/libexec/at-spi-bus-launcher --launch-immediately >/dev/null 2>&1 &
sleep 1
gdbus call --session --dest org.a11y.Bus --object-path /org/a11y/bus \
  --method org.freedesktop.DBus.Properties.Set org.a11y.Status IsEnabled '<true>' >/dev/null || true
"$python" tests/linux/fake-settings-portal.py 1 &
portal=$!
portal_ready

echo "== X11 (Xvfb)"
RALLY_FAKE_PORTAL=1 xvfb-run -a -s "-screen 0 1280x1024x24" raco test tests/linux/gtk-host-checks.rkt || status=1

echo "== Wayland (headless Weston, scale 2)"
export XDG_RUNTIME_DIR=${XDG_RUNTIME_DIR:-$(mktemp -d)}
chmod 700 "$XDG_RUNTIME_DIR"
if command -v weston >/dev/null; then
  weston --backend=headless --socket=rally-wl --width=1280 --height=1024 --scale=2 >/tmp/rally-weston.log 2>&1 &
  weston=$!
  sleep 2
  # the portal's colour scheme was flipped by the X11 run: put it back to dark
  kill $portal; wait $portal; "$python" tests/linux/fake-settings-portal.py 1 & portal=$!; portal_ready
  (unset DISPLAY; RALLY_FAKE_PORTAL=1 WAYLAND_DISPLAY=rally-wl GDK_BACKEND=wayland raco test tests/linux/gtk-host-checks.rkt) || status=1
  kill $weston
else
  echo "skipped: weston is not installed"
fi
kill $portal
exit $status
