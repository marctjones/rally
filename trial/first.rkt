#lang racket/base
;; first.rkt PROGRAM ARG...: runs a program as `racket` does and tells when its first window has handed over a frame, and what memory it takes then,
;; at the most, and after STAY seconds. ROOT is the folder of its Rally, BEGAN the time of the launch in ms.
(define here (path->complete-path (getenv "ROOT"))) (define began (string->number (getenv "BEGAN"))) (define stay (string->number (or (getenv "STAY") "0")))
(define (mb file key)
  (call-with-input-file file (lambda (p) (for/sum ([l (in-lines p)]) (cond [(regexp-match (string-append "^" key "[A-Za-z_]*:[ \t]+([0-9]+)") l) => (lambda (m) (/ (string->number (cadr m)) 1000.0))] [else 0])))))
(define (figures)
  (if (memq (system-type 'os) '(macosx windows))
      ((dynamic-require (build-path here "mac-memory.rkt") 'figures))
      (list 'private (mb "/proc/self/smaps_rollup" "Private_") 'rss (mb "/proc/self/status" "VmRSS") 'peak (mb "/proc/self/status" "VmHWM"))))
(define arguments (vector->list (current-command-line-arguments)))
(define program (path->complete-path (car arguments)))
(current-command-line-arguments (list->vector (cdr arguments)))
(define main-thread (current-thread))
;; whether the program waits for its events. Asked earlier, all-windows would start the system's part itself, and a module be run twice
(define (waiting?)
  (for/or ([c (continuation-mark-set->context (continuation-marks main-thread))])
    (regexp-match? #rx"^native-host-run!" (format "~a" (or (car c) "")))))
(void
 (thread
  (lambda ()
    (define shown? #f)
    (let wait ()
      (sleep 0.002)
      (when (and (not shown?) (waiting?)) (set! shown? (dynamic-require (build-path here "watch.rkt") 'shown?)))
      (cond [(and shown? (shown?))
             (define t (- (current-inexact-milliseconds) began))
             (define cpu (current-process-milliseconds #f)) (define allocated (/ (current-memory-use 'cumulative) 1e6)) (define first (figures))
             (sleep stay)
             (when (getenv "PROBE") (dynamic-require (build-path here "probe.rkt") #f))
             (printf "~s\n" (list 'first t 'cpu cpu 'allocated allocated 'first-memory first 'rest-memory (figures)))
             (flush-output) (exit 0)]
            [else (wait)])))))
(define (sub name) `(submod ,program ,name))
(when (module-declared? (sub 'configure-runtime) #t) (dynamic-require (sub 'configure-runtime) #f))
(dynamic-require program #f)
(when (module-declared? (sub 'main) #t) (dynamic-require (sub 'main) #f))
