#!/bin/bash
# keys.sh ROOT LINES [KEYS]: ms from a key of the X server to its pixels, in a text of so many lines
here=$(cd "$(dirname "$0")"; pwd); v=$(basename $1); export PLTADDONDIR=${ADDONS:-/tmp/addons}/$v LANG=C.UTF-8; cd /tmp
dbus-run-session -- xvfb-run -a -s "-screen 0 1280x1024x24" timeout 120 racket $here/keys.rkt --keys ${3:-60} $(which racket) $1/zz/note.rkt $2 2>&1 | grep -v -i 'dbus-daemon\|warning\|^$' | tail -2
