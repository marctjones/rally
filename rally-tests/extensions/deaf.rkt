#lang racket/base
;; An extension that asks and never reads the answers. It speaks the wire itself, since rally/extension-program would read
(require ffi/unsafe ffi/unsafe/port "../../rally/private/description/extension-wire.rkt")
(module+ main
  (define (descriptor n)       ; the output port of now is the one for errors (extension-start.rkt); Windows has a handle in place of a number
    (if (eq? (system-type 'os) 'windows)
        ((get-ffi-obj "GetStdHandle" (ffi-lib "kernel32") (_fun _int32 -> _intptr)) (- -10 n))
        n))
  (define in (unsafe-file-descriptor->port (descriptor 0) 'in '(read)))
  (define out (unsafe-file-descriptor->port (descriptor 1) 'out '(write)))
  (void (read-value in))
  (write-value (list 'hello wire-version) out)
  (for ([i 100]) (write-value (list 'request i "long" (hasheq)) out))
  (sync never-evt))
(module test racket/base)      ; `raco test` of the folder has nothing to run here
