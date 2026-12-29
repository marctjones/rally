#lang racket/base
;; A module in the trial's language, changed while its window is open: the window shows it and keeps its state (rally #597)
(void (putenv "RALLY_HOST" "headless"))
(require "../../rally-tests/temp.rkt" rackunit racket/file racket/port "../../rally/main.rkt" "../../rally/dev.rkt" "../../rally/test.rkt")
(define dir (make-temporary-file "rally-trial-~a" 'directory))
(define app (simplify-path (build-path dir "app.rkt")))
(define (write-app! word)
  (display-to-file #:exists 'truncate
    (string-append "#lang rally-demo/trial/window\n(state n 0)\n(window \"Counter\" (column (text (format \"" word " ~a\" n)) (button \"Add\" #:action (lambda () (set! n (add1 n))))))\n") app))
(define (says? w s) (pair? (find-all w #:name s)))
(test-case "a saved change shows, and state stays"
  (write-app! "Count")
  (live-require app)
  (define w (parameterize ([current-live-redefinition? #t]) ((dynamic-require app 'open-window*))))      ; as rally/live does
  (click! (find w #:role 'button #:name "Add"))
  (check-true (says? w "Count 1"))
  (write-app! "Total")
  (file-or-directory-modify-seconds app (+ 2 (current-seconds)))
  (define r (rally-reload!))
  (check-equal? (reloaded-problems r) '())
  (check-true (says? w "Total 1"))
  (window-close! w))
