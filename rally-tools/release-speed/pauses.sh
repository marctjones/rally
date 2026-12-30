#!/bin/bash
# pauses.sh ROOT MB PLAN...: opens long.rkt of ROOT's on a virtual X11 screen and types; prints a line for each letter and for each full collection
here=$(cd "$(dirname "$0")"; pwd); v=$(basename $1); export ROOT=$1 MB=$2 HERE=$here PLTADDONDIR=${ADDONS:-/home/user/v/addon}/$v LANG=C.UTF-8; shift 2
export T=$(mktemp -d); export XDG_STATE_HOME=$T XDG_CONFIG_HOME=$T XDG_DATA_HOME=$T; cd /tmp
dbus-run-session -- xvfb-run -a -s "-screen 0 1280x1024x24" bash -c '
  PLTSTDERR="error debug@GC" racket $ROOT/zz/long.rkt $MB 2> $T/log & p=$!
  for i in $(seq 300); do grep -q "^open" $T/log && break; sleep 0.1; done
  id=$(xdotool search --onlyvisible --name Long | tail -1); xdotool windowmove $id 0 0 windowfocus $id; sleep 0.2
  $HERE/pauses ${AREA:-690} "$@"; [ -n "$SHOT" ] && import -window root $SHOT; grep VmHWM /proc/$p/status; kill $p' x "$@" 2>/dev/null
grep "^open" $T/log; grep "0:MAJ" $T/log | sed "s/.*MAJ/full/"; [ -n "$KEEPLOG" ] && cp $T/log $KEEPLOG; rm -rf $T
