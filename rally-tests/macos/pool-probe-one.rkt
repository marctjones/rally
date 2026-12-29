#lang racket/base
;; One process of pool-probe.rkt: ROOT, the checkout whose spelling is used, and the way to run.
(module+ main
  (require racket/runtime-path)
  (define-runtime-path rally "../../rally/main.rkt")
  (define-runtime-path turns "pool-probe-turns.rkt")
  (define-values (root way) (apply values (vector->list (current-command-line-arguments))))
  (define c (dynamic-require (build-path root "rally/platform/spelling.rkt") 'check-spelling))
  (define (together . thunks) (for-each thread-wait (map thread thunks)))
  (define (now) (current-inexact-monotonic-milliseconds))
  (define (for-ms ms f) (lambda () (define end (+ (now) ms)) (let loop () (f) (when (< (now) end) (loop)))))
  (define wrong "The gardn opens at nine, and the tea is servd until four.")
  (case (string->symbol way)
    [(two) (together (for-ms 1500 (lambda () (c wrong))) (for-ms 1500 (lambda () (c wrong))))]
    [(turns) (define sending (dynamic-require turns 'send-one))
             (together (for-ms 1500 (lambda () (c wrong))) (for-ms 1500 sending))]
    ;; how long another thread waits at most while a long text is checked, and how long the check takes
    [(wait)
     (c wrong)
     (define text (apply string-append (for/list ([_ 20]) (string-append wrong " "))))
     (define longest 0) (define done? #f)
     (define ticker (thread (lambda () (let loop ([last (now)]) (sleep 0) (define t (now)) (set! longest (max longest (- t last))) (unless done? (loop t))))))
     (define t0 (now))
     (define found (length (c text)))
     (define took (- (now) t0))
     (set! done? #t) (thread-wait ticker)
     (printf "~a words found in ~a ms; another thread waited ~a ms at most\n" found (round took) (round longest))]
    ;; a window whose texts are checked by two threads until it quits
    [(window)
     (define (r n) (dynamic-require rally n))
     ((r 'run-application) #:id "org.rally.pool-probe" #:name "Pool probe" #:one-copy? #f
      (lambda (files)
        ((r 'open-window) ((r 'column) ((r 'text) "One") ((r 'text) "Two")) #:title "Pools" #:width 300 #:height 200)
        (for ([_ 2]) (thread (lambda () (let loop () (c wrong) (sleep 0.01) (loop)))))
        ((r 'call-after) 1000 (r 'quit-application!))))])
  (exit 0))
