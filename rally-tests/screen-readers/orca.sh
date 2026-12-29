#!/bin/bash
# Orca reads Rally's window (rally #13), on a display and a D-Bus session of their own:
#   dbus-run-session -- rally-tests/screen-readers/orca.sh OUT [more]
# Needs Xvfb, openbox, xdotool, at-spi2-core and orca. It makes no sound: what Orca says is taken from its debug file.
set -u
here=$(cd "$(dirname "$0")" && pwd)
out=$1; more=${2:-}
export LANG=${LANG:-C.UTF-8} RALLY_HOST=gtk GTK_IM_MODULE=gtk-im-context-simple
work=$(mktemp -d); trap 'kill $(jobs -p) 2>/dev/null; rm -rf "$work"' EXIT
python=$(command -v python3.12 || command -v python3)
export HOME=$work XDG_RUNTIME_DIR=$work PLTADDONDIR=${PLTADDONDIR:-$(racket -e "(display (find-system-path 'addon-dir))")}
/usr/libexec/at-spi-bus-launcher --launch-immediately >/dev/null 2>&1 & sleep 1
gdbus call --session --dest org.a11y.Bus --object-path /org/a11y/bus --method org.freedesktop.DBus.Properties.Set org.a11y.Status IsEnabled '<true>' >/dev/null
gdbus call --session --dest org.a11y.Bus --object-path /org/a11y/bus --method org.freedesktop.DBus.Properties.Set org.a11y.Status ScreenReaderEnabled '<true>' >/dev/null
# no speech server: what Orca says is only written down, and a machine without sound can't hold it up
mkdir -p "$work/.local/share/orca"
printf 'from orca import speech, braille, debug\ndebug.debugFile.reconfigure(line_buffering=True)\nspeech.init = lambda: None\nbraille.init = lambda *args: False\n' >"$work/.local/share/orca/orca-customizations.py"
export XDG_DATA_HOME=$work/.local/share
openbox >/dev/null 2>&1 &
sleep 1
"$python" "$(command -v orca)" --debug-file="$work/orca.txt" --replace >"$work/orca.log" 2>&1 &
for _ in $(seq 60); do [ -s "$work/orca.txt" ] && break; sleep 0.5; done
sleep 4
racket "$here/window.rkt" $more & 
for _ in $(seq 60); do xdotool search --onlyvisible --name '^Rally screen reader check$' >/dev/null 2>&1 && break; sleep 0.5; done
sleep 2
"$python" "$here/read.py" orca "$work/orca.txt" "$here/steps${more:+-more}.txt" "$out"
cp "$work/orca.txt" "$out.debug"; cat "$work/orca.log" | tail -20
