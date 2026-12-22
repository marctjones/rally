#lang racket/base
;; No stale replays (docs/DESIGN.md §6 "Drawing", rally #134). An element that did not change is drawn
;; again from the list its painter left. That is right only while every change to what a painter reads
;; marks its element for paint. This runs the other headless suites with each replay checked against
;; what the painter draws at that moment: a difference is a control that changed what it draws and
;; told nobody. The check runs painters more often, so the suites that are about painter runs are left
;; out, and the other suites' own checks are not judged here.
(require rackunit racket/runtime-path racket/path racket/port
         "../private/display-list.rkt" "../private/element.rkt")
(define-runtime-path here ".")
;; every other suite in one process: over five minutes on GitHub's Windows machine
(module config info (define timeout 1200))

(define left-out
  '("rally-replay-check-test.rkt"   ; this one
    "rally-display-list-test.rkt"   ; counts painter runs
    "rally-boundary-test.rkt"       ; counts painter runs
    "rally-layering-test.rkt"       ; reads sources, draws nothing
    "rally-packaging-test.rkt"      ; packages a program, draws nothing here
    "rally-skip-test.rkt"))         ; runs raco test itself

(define suites
  (for/list ([f (in-list (directory-list here #:build? #t))]
             #:when (regexp-match? #rx"^rally-.*-test[.]rkt$" (path->string (file-name-from-path f)))
             #:unless (regexp-match? #rx"cocoa|gtk|win32" (path->string (file-name-from-path f)))
             #:unless (member (path->string (file-name-from-path f)) left-out))
    f))

;; Where two lists first differ: the kept operation and the one drawn now (#f past the end of a list).
(define (first-difference kept now)
  (cond [(and (null? kept) (null? now)) '()]
        [(null? kept) (list #f (car now))]
        [(null? now) (list (car kept) #f)]
        [(equal? (car kept) (car now)) (first-difference (cdr kept) (cdr now))]
        [else (list (car kept) (car now))]))

(check-true (> (length suites) 15))
(define quiet (open-output-nowhere))
(define (unjudged thunk) (with-handlers ([(lambda (e) (not (exn:break? e))) void]) (thunk)))
(define total 0)
(for ([f (in-list suites)])
  (define-values (stale compared)
    (call-with-replay-check
     (lambda ()
       ;; the suites' own checks pass in their own runs; here a few fail, where they count painter runs
       (parameterize ([current-output-port quiet] [current-error-port quiet]
                      [current-test-case-around unjudged] [current-check-around unjudged])
         (dynamic-require f #f)
         (when (module-declared? `(submod ,f test) #t) (dynamic-require `(submod ,f test) #f))))))
  (set! total (+ total compared))
  (define first-stale (and (pair? stale) (car stale)))
  (check-equal? (and first-stale
                     (cons (length stale) (cons (element-type-name (element-type (car first-stale)))
                                                (first-difference (cadr first-stale) (caddr first-stale)))))
                #f
                (path->string (file-name-from-path f))))
(check-true (> total 10000) "the check compared kept lists, so passing says something")
