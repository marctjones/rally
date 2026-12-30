#!/bin/bash
# mac-rest.sh FOLDER: why a small window at rest keeps more on a Mac since 0.54 (#702). 0.52, 0.54 and 0.66 as they are, and 0.66 with other ways of collecting
F=$1; here=$(cd "$(dirname "$0")"; pwd)
python3 - $F/0.66 <<'P'
import sys; R=sys.argv[1]+'/rally/private/base/'
p=R+'start-collector.rkt'; s=open(p).read()
a="    [((vm-primitive 'getprop) 'rally-start-collector 'end-start! #f) => values]\n"; assert a in s
s=s.replace(a,a+"""    [(equal? (getenv "TRIAL") "off") void]
    [(equal? (getenv "TRIAL") "old")
     (define trip (vm-primitive 'collect-trip-bytes)) (define handler (vm-primitive 'collect-request-handler))
     (define usual (trip)) (define collect! (handler))
     (define (back!) (when usual (trip usual) (handler collect!) (set! usual #f)))
     (trip (* 256 1024 1024)) (handler (lambda () (back!) (collect!)))
     back!]
""")
open(p,'w').write(s)
p=R+'memory.rkt'; s=open(p).read(); a="    (collect-garbage)\n"; assert a in s
s=s.replace(a,a+"""    (when (equal? (getenv "TRIAL") "twice") (collect-garbage))
    (when (equal? (getenv "TRIAL") "none-kept") (heap-reserve-ratio 0.0) (collect-garbage) (heap-reserve-ratio kept-empty))
""",1)
open(p,'w').write(s)
P
cp "$here"/{probe,first}.rkt $F/0.66/zz/
for v in 0.52 0.54 0.66; do cp "$here"/{probe,first}.rkt $F/$v/zz/; PLTADDONDIR=$ADDONS/$v raco make $F/$v/zz/*.rkt $F/$v/rally/main.rkt $F/$v/rally/private/host/*/*.rkt 2>&1 | tail -2; done
for n in 1 2 3 4 5; do for t in 0.52: 0.54: 0.66: 0.66:off 0.66:old 0.66:twice 0.66:none-kept; do
  echo "REST $t $(TRIAL=${t#*:} "$here/one.sh" $F/${t%%:*} 5 zz/small.rkt | tail -n 1)"
done; done
for n in 1 2; do for t in 0.52: 0.54: 0.66: 0.66:off 0.66:old 0.66:twice 0.66:none-kept; do
  PROBE=1 LINES_=70 TRIAL=${t#*:} "$here/one.sh" $F/${t%%:*} 5 zz/small.rkt | sed "s/^/PROBED $t /"
done; done
