#lang racket/base
;; temporary: what is held while large things come and go, for #733
(require racket/runtime-path racket/system compiler/find-exe)
(define-runtime-path R "../rally")
(module+ test
  (for ([mode '(back start)])
    (parameterize ([current-output-port (current-error-port)])
      (putenv "RALLY_HOST" "headless")
      (system* (find-exe) "-l" "racket/base" "-l" "ffi/unsafe/vm" "-e"
        (format "~s" `(begin
          (define (f n) (build-path (string->path ,(path->string R)) n))
          (dynamic-require (f "main.rkt") #f)
          (if ,(eq? mode 'back) ((dynamic-require (f "private/base/memory.rkt") 'give-back-memory!)) ((dynamic-require (f "private/base/start-collector.rkt") 'end-start!)))
          (define full (make-log-receiver (current-logger) 'debug 'GC))
          ((dynamic-require (f "private/base/put-off.rkt") 'put-off-until!) (+ (current-inexact-milliseconds) 1e7))
          (define (mb n) (quotient n 1000000))
          (define (held) (mb ((vm-primitive 'current-memory-bytes))))
          (define h0 (held))
          (define recent (make-vector 60000 #f)) (define at 0) (define most 0)
          (printf "~a: ~a in use, ~a held, trip ~a reserve ~a\n" ',mode (mb (current-memory-use)) h0 ((vm-primitive 'collect-trip-bytes)) ((vm-primitive 'heap-reserve-ratio)))
          (for ([i 600])
            (void (make-vector 2000000 0))
            (for ([_ 40000]) (vector-set! recent at (make-bytes 300)) (set! at (modulo (add1 at) 60000)))
            (set! most (max most (held)))
            (let loop () (define v (sync/timeout 0 full)) (when v (when (regexp-match? #rx"MAJ" (vector-ref v 1)) (printf "~a: ~a\n" i (vector-ref v 1))) (loop)))
            (when (zero? (modulo i 25)) (printf "~a:~a/~a " i (mb (current-memory-use)) (held))))
          (printf "\nmost ~a\n" most)))))))
