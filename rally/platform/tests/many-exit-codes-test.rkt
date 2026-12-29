#lang racket/base
;; For one run, not to stay: thousands of short workers, for #633, which showed in 5 of 400.
(require rackunit rally/platform/processes)
(define cmd (find-executable-path "cmd.exe"))
(define (codes rounds each limit)
  (for*/fold ([seen (hash)]) ([_ rounds] [w (for/list ([_ each]) (launch-worker cmd '("/c" "exit 7") #:memory-limit limit))])
    (close-output-port (worker-stdin w))
    (begin0 (hash-update seen (worker-wait w) add1 0) (close-input-port (worker-stdout w)) (close-input-port (worker-stderr w)))))
(when cmd
  (define a (codes 300 10 300)) (define b (codes 300 10 #f))
  (printf "limited ~a, unlimited ~a\n" a b)
  (check-equal? a (hash 7 3000))
  (check-equal? b (hash 7 3000)))
