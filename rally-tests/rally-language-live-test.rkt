#lang racket/base
;; A program in the language, changed while its window is open: the window shows the change, and state stays (rally #597). In both notations, the
;; second where Rhombus is installed
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file "../rally/main.rkt" "../rally/dev.rkt" "../rally/test.rkt")
(define (check-reload name program)
  (define app (simplify-path (build-path (make-temporary-file "rally-language-~a" 'directory) name)))
  (define (write-app! word) (display-to-file (program word) app #:exists 'truncate))
  (define (says? w s) (pair? (find-all w #:name s)))
  (write-app! "Count")
  (live-require app)
  (define w (parameterize ([current-live-redefinition? #t]) ((dynamic-require app 'open-main-window))))      ; as rally/live does
  (click! (find w #:role 'button #:name "Add"))
  (check-true (says? w "Count 1"))
  (write-app! "Total")
  (file-or-directory-modify-seconds app (+ 2 (current-seconds)))
  (check-equal? (reloaded-problems (rally-reload!)) '())
  (check-true (says? w "Total 1"))
  (click! (find w #:role 'button #:name "Add"))
  (check-true (says? w "Total 2"))
  (window-close! w))
(test-case "a saved change shows, and state stays"
  (check-reload "app.rkt" (lambda (word) (string-append "#lang rally\n(state n 0)\n(window \"Counter\" (column (text (format \"" word " ~a\" n)) (button \"Add\" #:action (lambda () (set! n (add1 n))))))\n"))))
(when (collection-path "rhombus" #:fail (lambda (_) #f))
  (test-case "so it does in Rhombus's notation"
    (check-reload "app.rhm" (lambda (word) (string-append "#lang rally/rhombus\nstate n = 0\nwindow \"Counter\":\n  column:\n    text(\"" word " \" +& n)\n    button(\"Add\", ~action: fun (): n := n + 1)\n")))))
