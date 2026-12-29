#lang racket/base
;; memory-probe.rkt small|grid : a window of the Rally that this file lies in. For one run on GitHub, and then deleted.
(require (except-in ffi/unsafe ->) racket/port ffi/unsafe/vm (rename-in "../rally/main.rkt" [text words]))
(define what (vector-ref (current-command-line-arguments) 0))
(define private-mb
  (let ([mb (lambda (n) (quotient n 1000000))])
    (case (system-type)
      [(macosx) (define f (get-ffi-obj "proc_pid_rusage" #f (_fun _int _int _pointer -> _int))) (define pid (get-ffi-obj "getpid" #f (_fun -> _int)))
                (lambda () (define b (malloc 512 'atomic-interior)) (f (pid) 0 b) (mb (ptr-ref b _uint64 9)))]
      [(windows) (define k (ffi-lib "kernel32")) (define f (get-ffi-obj "K32GetProcessMemoryInfo" k (_fun _intptr _pointer _uint32 -> _int)))
                 (lambda () (define b (malloc 80 'atomic-interior)) (ptr-set! b _uint32 0 80) (f -1 b 80) (mb (ptr-ref b _uint64 9)))]
      [else (lambda () (mb (* 1024 (for/sum ([l (call-with-input-file "/proc/self/smaps_rollup" port->lines)])
                                     (cond [(regexp-match #px"^Private_\\w+:\\s+(\\d+)" l) => (lambda (m) (string->number (cadr m)))] [else 0])))))])))
(define heap (vm-eval '(lambda () (quotient (current-memory-bytes) 1000000))))
(define (say . all) (for ([a all]) (display a)) (newline) (flush-output) (exit 0))
(define after call-after)
(case what
  [("small") (void (open-window (column (words "Hello") (button "Go")) #:title "R" #:width 400 #:height 300))
             (void (after 4000 (lambda () (say "at rest " (private-mb) " MB, Racket's heap " (heap)))))]
  [else
   (define g (grid-view #:source (grid-source #:rows (lambda () 100000) #:columns (lambda () 50) #:cell (lambda (r c) (format "~a, ~a" r c))) #:name "G" #:grow 1))
   (void (open-window (column #:align 'stretch g) #:title "R" #:width 1200 #:height 800))
   (define scroll! grid-view-scroll-to!)
   (define (go i rest)
     (cond [(= i 250) (after 1500 (lambda () (define used (private-mb)) (collect-garbage) (say "at rest " rest ", after 250 screens " used ", collected " (private-mb) " MB, Racket's heap " (heap))))]
           [else (scroll! g (* i 30) 0) (after 25 (lambda () (go (add1 i) rest)))]))
   (void (after 4000 (lambda () (go 0 (private-mb)))))])
(wait-for-windows)
