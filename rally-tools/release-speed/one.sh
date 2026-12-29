#!/bin/bash
# one.sh ROOT STAY PROGRAM ARG...: one launch of a program of ROOT's in a real window, on Linux on a virtual X11 screen; prints first.rkt's line
export ROOT=$1 STAY=$2; prog=$3; shift 3
v=$(basename $ROOT); export PLTADDONDIR=${ADDONS:-/tmp/addons}/$v LANG=C.UTF-8; mkdir -p /tmp/xs/$v; cd /tmp
if [ "$(uname)" = Darwin ]; then
  export RALLY_ON_SCREEN=1 LANG=en_US.UTF-8; BEGAN=$(perl -MTime::HiRes=time -e 'printf "%.1f", time*1000') racket $ROOT/zz/first.rkt $ROOT/$prog "$@" 2>&1
else
  export XDG_STATE_HOME=/tmp/xs/$v XDG_CONFIG_HOME=/tmp/xs/$v XDG_DATA_HOME=/tmp/xs/$v
  dbus-run-session -- xvfb-run -a -s "-screen 0 1600x1200x24" bash -c 'BEGAN=$(date +%s%3N) exec timeout 90 racket $ROOT/zz/first.rkt "$@"' x $ROOT/$prog "$@" 2>&1
fi | grep -v -i 'warning\|dbus-daemon\|^$' | tail -${LINES_:-3}
