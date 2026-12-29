#!/bin/bash
# one.sh OUT APP VARIANT KEYS   APP: notepad rackmac rackmac-md textedit; VARIANT: gpu cpu scheduled flush both
out=$1 app=$2 variant=$3 keys=$4; here=$(cd "$(dirname "$0")" && pwd); name=$app-$variant
: "${REAL_ADDON:=$HOME/Library/Racket}"
dir=$(mktemp -d /tmp/keys.XXXXXX); text=$dir/text.txt
yes 'The tenant shall keep the premises in good repair and order now.' | head -n 6000 > $text
if [ $app = rackmac-md ]; then text=$dir/note.md; yes $'The quick **brown** fox jumps over the [lazy](dog.md) dog, and then types.\n' | head -n 2600 > $text; fi
export RALLY_MARKS=$out/$name.marks
case $variant in gpu) ;; cpu) export RALLY_GPU=off ;; both) export RALLY_TRY=scheduled,flush ;; parts) export RALLY_TRY=menus,decor ;; *) export RALLY_TRY=$variant ;; esac
real=$HOME
case $app in
  notepad) HOME=$dir PLTADDONDIR=$REAL_ADDON PLTSTDERR="error info@rally" racket "$here/../../rally-demo/apps/notepad.rkt" $text > $out/$name.log 2>&1 & pid=$! ;;
  rackmac*) HOME=$dir PLTADDONDIR=$REAL_ADDON PLTSTDERR="error info@rally" racket "$RACKMAC/rackmac-shell/main.rkt" $text > $out/$name.log 2>&1 & pid=$! ;;
  textedit) defaults write com.apple.TextEdit NSQuitAlwaysKeepsWindows -bool false; open -a TextEdit $text; sleep 5; pid=$(pgrep -x TextEdit) ;;
esac
"$here/keyscreen" $pid $keys $out/$name.csv 2>&1 | sed "s/^/$name: /"
[ -f $out/$name.png ] || screencapture -x $out/$name.png
sleep 4   # the last marks are written
kill -9 $pid; wait $pid 2>/dev/null; rm -rf $dir
