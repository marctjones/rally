#!/bin/sh
# TRIAL: sh compare.sh ROUNDS OUT    the two libraries in turn, the one that goes first changing; the load is noted each time
cd "$(dirname "$0")"
raco make backend.rkt bench.rkt start.rkt look.rkt
excise='Excise\.Benchmarks|PerformanceBenchmarkTests|run-gui-perf|run-benchmarks|run-reference-performance|reader(_speed)?_bench|profile-render|run-render-step'
i=1
while [ $i -le "$1" ]; do
  if [ $((i % 2)) = 1 ]; then order="ours sharp"; else order="sharp ours"; fi
  for w in $order; do
    while pgrep -f "$excise" >/dev/null; do sleep 20; done
    n=0; while [ "$(sysctl -n vm.loadavg | awk '{print ($2 > 4)}')" = 1 ] && [ $n -lt 9 ]; do sleep 10; n=$((n + 1)); done
    echo "# $i $w $(sysctl -n vm.loadavg)" >> "$2"
    for part in start bench; do
      if [ $part = start ]; then racket start.rkt $w; else racket bench.rkt $w; fi | grep '	' | sed "s/^/$w	/" >> "$2"
    done
  done
  i=$((i + 1))
done
