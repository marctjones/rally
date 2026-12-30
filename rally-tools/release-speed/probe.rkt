#lang racket/base
;; for first.rkt with PROBE set: where the memory of a program at rest is. What Racket's collector holds and uses, and on a Mac what the system says of each kind
(require ffi/unsafe ffi/unsafe/vm racket/system racket/port racket/string)
(define (p n) (with-handlers ([void (lambda (e) 0)]) (/ (round (/ ((vm-primitive n)) 1e4)) 100.0)))
(printf "PROBE used ~a held ~a most ~a\n" (p 'bytes-allocated) (p 'current-memory-bytes) (p 'maximum-memory-bytes))
(when (eq? (system-type 'os) 'macosx)
  (define pid (number->string ((get-ffi-obj "getpid" #f (_fun -> _int)))))
  (define out (with-output-to-string (lambda () (system* "/usr/bin/vmmap" "-summary" pid))))
  (for ([l (string-split out "\n")] #:when (regexp-match? #rx"footprint|REGION|VM_ALLOCATE|MALLOC|IOSurface|IOAccel|CG |CoreAnim|Memory Tag|TOTAL|DATA|LINKEDIT|Stack|DefaultMalloc|ZONE" l)) (printf "VM ~a\n" l)))
(flush-output)
