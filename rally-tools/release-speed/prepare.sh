#!/bin/bash
# prepare.sh ROOT...: puts the measuring programs into each checkout of Rally and compiles them there
here=$(cd "$(dirname "$0")"; pwd)
for R in "$@"; do
  mkdir -p $R/zz
  racket "$here/make-api.rkt" $R
  cp "$here"/{work,small,grid,note,watch,first,mac-memory}.rkt $R/zz/
  bench=$R/rally-tools/editor-bench.rkt; [ -f $bench ] || bench=$R/tools/editor-bench.rkt
  raco make $R/zz/*.rkt $bench || echo "FAILED $R"
done
