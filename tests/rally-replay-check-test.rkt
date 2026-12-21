#lang racket/base
;; No stale replays (docs/DESIGN.md §6 "Drawing", rally #134). An element that did not change is drawn
;; again from the list its painter left. That is right only while every change to what a painter reads
;; marks its element for paint. This runs the other headless suites with each replay checked against
;; what the painter draws at that moment: a difference is a control that changed what it draws and
;; told nobody. Suites that count painter runs are left out: the check runs painters more often.
(require rackunit racket/runtime-path racket/path racket/port
         "../private/display-list.rkt" "../private/element.rkt")
(define-runtime-path here ".")

(define left-out
  '("rally-replay-check-test.rkt"   ; this one
    "rally-display-list-test.rkt"   ; counts painter runs
    "rally-boundary-test.rkt"       ; counts painter runs
    "rally-layering-test.rkt"       ; reads sources, draws nothing
    "rally-skip-test.rkt"))         ; runs raco test itself

(define suites
  (for/list ([f (in-list (directory-list here #:build? #t))]
             #:when (regexp-match? #rx"^rally-.*-test[.]rkt$" (path->string (file-name-from-path f)))
             #:unless (regexp-match? #rx"cocoa|gtk|win32" (path->string (file-name-from-path f)))
             #:unless (member (path->string (file-name-from-path f)) left-out))
    f))

(check-true (> (length suites) 15))
(define quiet (open-output-nowhere))
(for ([f (in-list suites)])
  (define stale
    (call-with-replay-check
     (lambda () (parameterize ([current-output-port quiet] [current-error-port quiet]) (dynamic-require f #f)))))
  (define first-stale (and (pair? stale) (car stale)))
  (check-equal? (and first-stale
                     (list (length stale) (element-type-name (element-type (car first-stale))) (cadr first-stale) (caddr first-stale)))
                #f
                (path->string (file-name-from-path f))))
