#!/bin/bash
# mac-fix.sh FOLDER: 0.66 beside the branch that collects a start's leavings twice (#702): a small window and the gallery at rest, on a Mac
F=$1; here=$(cd "$(dirname "$0")"; pwd)
git fetch -q origin claude/project-thread-h2592p-memory; git worktree add -q --detach $F/fix702 FETCH_HEAD
"$here/setup.sh" $F fix702 2>&1 | tail -n 1; PLTADDONDIR=$ADDONS/fix702 "$here/prepare.sh" $F/fix702
for v in 0.52 0.66 fix702; do cp "$here"/{probe,first}.rkt $F/$v/zz/; PLTADDONDIR=$ADDONS/$v raco make $F/$v/zz/{probe,first}.rkt; done
for n in 1 2 3 4 5 6; do for p in small gallery; do for v in 0.52 0.66 fix702; do
  g=zz/small.rkt; [ $p = small ] || g=rally-demo/gallery.rkt
  echo "REST $v:$p $("$here/one.sh" $F/$v 6 $g | tail -n 1)"
done; done; done
for v in 0.52 0.66 fix702; do for p in zz/small.rkt rally-demo/gallery.rkt; do PROBE=1 LINES_=70 "$here/one.sh" $F/$v 6 $p | grep 'PROBE used' | sed "s|^|PROBED $v $p |"; done; done
