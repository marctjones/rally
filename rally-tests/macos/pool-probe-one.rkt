#lang racket/base
;; One process of pool-probe.rkt: ROOT (a checkout of Rally) and the way to run.
(module+ main
  (define-values (root way) (apply values (vector->list (current-command-line-arguments))))
  (define (from file name) (dynamic-require (build-path root file) name))
  (define (check) (from "rally/platform/spelling.rkt" 'check-spelling))
  (define (together . thunks) (for-each thread-wait (map thread thunks)))
  (define (for-ms ms f) (lambda () (define end (+ (current-inexact-milliseconds) ms)) (let loop () (f) (when (< (current-inexact-milliseconds) end) (loop)))))
  (define wrong "The gardn opens at nine, and the tea is servd until four.")
  (case (string->symbol way)
    ;; as when two notes are opened: each is checked once, at the same moment
    [(once) (define c (check)) (c "Zero" #:language #f) (together (lambda () (c "One")) (lambda () (c "Two")))]
    [(once-cold) (define c (check)) (together (lambda () (c "One")) (lambda () (c "Two")))]
    [(two) (define c (check)) (together (for-ms 2000 (lambda () (c wrong))) (for-ms 2000 (lambda () (c wrong))))]
    [(alone) (define c (check)) (together (for-ms 2000 (lambda () (c wrong))))]
    ;; one checker, and the Cocoa host sending an event that lasts, in which other threads get turns
    [(turns)
     (define c (check))
     (define sending (dynamic-require (build-path root "rally-tests/macos/pool-probe-turns.rkt") 'send-one))
     (together (for-ms 2000 (lambda () (c wrong))) (for-ms 2000 sending))]
    ;; a window with two texts, closed by quitting
    [(window window-quiet)
     (define c (check))
     (define r (lambda (n) (from "rally/main.rkt" n)))
     ((r 'run-application) #:id "org.rally.pool-probe" #:name "Pool probe" #:one-copy? #f
      (lambda (files)
        ((r 'open-window) ((r 'column) ((r 'text) "One") ((r 'text) "Two")) #:title "Pools" #:width 300 #:height 200)
        (when (equal? way "window")
          (for ([t '("One" "Two")]) (thread (lambda () (sleep 0.4) (c t)))))
        ((r 'call-after) 1000 (r 'quit-application!))))])
  (exit 0))
