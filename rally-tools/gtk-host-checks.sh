#!/bin/bash
# Runs the GTK 4 host's checks (rally-tests/linux/gtk-host-checks.rkt, rally #53) the way CI does: in a
# D-Bus session of their own with an AT-SPI bus and a stand-in settings portal, first on Xvfb (X11),
# then on a headless Weston (Wayland) at scale 2, then on Sway (Wayland) in an Xvfb, which has a pointer and a keyboard and
# takes commands: dragging, a display whose scale changes, and the demo editor as a program. Usage, from the repository's root:
#   dbus-run-session -- rally-tools/gtk-host-checks.sh
# Needs: Xvfb (xvfb-run), weston, at-spi2-core, python3 with gi (Gio, Atspi), xdotool, and
# native/rally-accesskit built (cargo build --release there) for the accessibility check. Sway's part needs sway and
# xdotool, and the demo editor on X11 xprop.
# What is not installed is skipped, and fails the run where RALLY_ALL_INSTALLED is 1 (rally #451).
set -u
cd "$(dirname "$0")/.."
status=0
here=$PWD
# what this script itself writes goes when it ends (#331)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
python=$(command -v python3.12 || command -v python3)
# a GTK or GLib critical is a bug in how Rally calls them: fail on one instead of only printing it
export G_DEBUG=fatal-criticals
# in the C locale Racket cannot write a path with letters outside ASCII
export LANG=${LANG:-C.UTF-8}
# GTK's own input method, which the check of composing types into, and not one that this machine has installed
export GTK_IM_MODULE=gtk-im-context-simple

missing() { echo "skipped: $1 is not installed"; [ "${RALLY_ALL_INSTALLED:-}" != 1 ] || status=1; }
# the portal answers once it has its name, which takes a busy machine more than a moment
portal_ready() { gdbus wait --session --timeout 20 org.freedesktop.portal.Desktop; }

/usr/libexec/at-spi-bus-launcher --launch-immediately >/dev/null 2>&1 &
sleep 1
gdbus call --session --dest org.a11y.Bus --object-path /org/a11y/bus \
  --method org.freedesktop.DBus.Properties.Set org.a11y.Status IsEnabled '<true>' >/dev/null || true
"$python" rally-tests/linux/fake-settings-portal.py 1 &
portal=$!
portal_ready

echo "== X11 (Xvfb)"
RALLY_FAKE_PORTAL=1 xvfb-run -a -s "-screen 0 1280x1024x24" raco test rally-tests/linux/gtk-host-checks.rkt || status=1
RALLY_GPU=any xvfb-run -a -s "-screen 0 1280x1024x24" raco test rally-tests/linux/gtk-card-checks.rkt || status=1
xvfb-run -a -s "-screen 0 1280x1024x24" raco test rally-tests/linux/demo-editor-checks.rkt || status=1

echo "== Wayland (headless Weston, scale 2)"
export XDG_RUNTIME_DIR=${XDG_RUNTIME_DIR:-$work}
if command -v weston >/dev/null; then
  weston --backend=headless --socket=rally-wl --width=1280 --height=1024 --scale=2 >/tmp/rally-weston.log 2>&1 &
  weston=$!
  sleep 2
  # the portal's colour scheme was flipped by the X11 run: put it back to dark
  kill $portal; wait $portal; "$python" rally-tests/linux/fake-settings-portal.py 1 & portal=$!; portal_ready
  (unset DISPLAY; RALLY_FAKE_PORTAL=1 WAYLAND_DISPLAY=rally-wl GDK_BACKEND=wayland raco test rally-tests/linux/gtk-host-checks.rkt) || status=1
  kill $weston
else
  missing weston
fi

echo "== Wayland (Sway)"
if command -v sway >/dev/null && command -v xdotool >/dev/null; then
  config=$work/sway-config
  printf '%s\n' 'output * mode --custom 1280x1024 scale 1' 'default_border none' 'xwayland disable' 'focus_follows_mouse no' >"$config"
  export RALLY_SWAY_CONFIG=$config
  xvfb-run -a -s "-screen 0 1280x1024x24" bash -c '
    export RALLY_SWAY_DISPLAY=$DISPLAY SWAYSOCK=$XDG_RUNTIME_DIR/rally-sway.sock
    WLR_BACKENDS=x11 WLR_RENDERER=pixman sway -c "$RALLY_SWAY_CONFIG" >/tmp/rally-sway.log 2>&1 &
    sway=$!
    for _ in $(seq 50); do swaymsg -t get_version >/dev/null 2>&1 && break; sleep 0.1; done
    unset DISPLAY
    # sway takes the first free name
    export WAYLAND_DISPLAY=$(cd "$XDG_RUNTIME_DIR" && ls -t wayland-* | grep -v lock | head -1) GDK_BACKEND=wayland
    status=0
    raco test rally-tests/linux/gtk-sway-checks.rkt || status=1
    raco test rally-tests/linux/demo-editor-checks.rkt || status=1
    kill $sway
    exit $status' || status=1
else
  missing "sway or xdotool"
fi
kill $portal
exit $status
