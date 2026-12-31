#lang racket/base
;; What a program is told when it gives one of the most called procedures something wrong (rally #785): a few lines, with the names that the
;; program knows and the place of its call.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/string (for-syntax racket/base) "../rally/main.rkt" (only-in "../rally/objects.rkt" command))

(define derived (computed (lambda () 1)))
(define save (action 'save "&Save" #:run void))
(define-syntax (line-of stx) (syntax-case stx () [(_ e) #`(values #,(syntax-line #'e) (lambda () e))]))
;; who: the name that comes first. says: what else is in it
(define-syntax-rule (check-told e who says ...)
  (let-values ([(line thunk) (line-of e)])
    (define text (with-handlers ([exn:fail:contract? exn-message]) (thunk) "nothing was raised"))
    (with-check-info (['text text])
      (check-true (string-prefix? text (format "~a: " who)))
      (check-true (<= (length (string-split text "\n")) 6))
      (check-true (string-contains? text (format "rally-error-text-test.rkt:~a:" line)))
      (check-false (regexp-match? #rx"rally/private|[*][?]?[ )>\n]" text))
      (for ([s (list says ...)]) (check-true (string-contains? text s) s)))))

(test-case "each names what was called, the argument, what it takes and the line"
  (check-told (action "&Print" (lambda () 1) #:keys '((meta #\p))) 'action "symbol? for id" "\"&Print\"")
  (check-told (action 'print 'print) 'action "string? for title")
  (check-told (action 'print "&Print" #:run (lambda (x) x)) 'action "a procedure of no arguments for #:run")
  (check-told (action 'print "&Print" #:run void #:keys "p") 'action "for #:keys")
  (check-told (open-window "hello") 'open-window "element? for content" "\"hello\"")
  (check-told (open-window (text "x") #:title 5) 'open-window "for #:title" "given: 5")
  (check-told (signal-set! derived 5) 'signal-set! "a signal made with signal, not a computed one, for signal")
  (check-told (signal-update! derived add1) 'signal-update! "not a computed one")
  (check-told (signal-update! (signal 1) (lambda () 1)) 'signal-update! "a procedure of 1 argument for update")
  (check-told (signal-observe! 5 void) 'signal-observe! "signal? for signal")
  (check-told (signal-observe! derived (lambda () 1)) 'signal-observe! "a procedure of 1 argument for observer")
  (check-told (menu-bar (bar-menu "&File" save) (edit-entries)) 'menu-bar "bar-menu?" "for menu" "#<action undo \"Undo\">")
  (check-told (menu-bar save) 'menu-bar "bar-menu?" "#<action save \"&Save\">")
  (check-told (bar-menu "&Edit" (edit-menu)) 'bar-menu "menu-entry?" "for entry" "#<bar-menu \"&Edit\">")
  (check-told (bar-menu 'edit) 'bar-menu "string? for title")
  (check-told (submenu "&More" 5) 'submenu "menu-entry?" "given: 5")
  (check-told (menu "Save") 'menu "menu-entry?" "for entries" "\"Save\"")
  (check-told (menu (list save) #:on-close 5) 'menu "#f or a procedure of no arguments for #:on-close")
  (check-told (command "Print" 'print #:run void) 'command "symbol? for id")
  (check-told (command 'print "Print" #:run void #:help 5) 'command "string? for #:help"))

(test-case "a constructor says of a callback how many arguments it takes"
  (check-told (text-field "" #:on-change (lambda () 1)) 'text-field "#f or a procedure of 1 argument for #:on-change"))

(test-case "an option that is none is an error when the program is compiled, and says what was meant"
  (define ns (make-base-namespace))
  (define (refused form)
    (parameterize ([current-namespace ns])
      (with-handlers ([exn:fail:syntax? exn-message]) (expand form) "compiled")))
  (parameterize ([current-namespace ns]) (namespace-require 'rally) (namespace-require '(only rally/objects command)))
  (check-regexp-match #rx"open-window: no option #:titel; did you mean #:title[?]" (refused '(open-window root #:titel "x")))
  (check-regexp-match #rx"action: no option #:key; did you mean #:keys[?]" (refused '(action 'a "A" #:key '())))
  (check-regexp-match #rx"menu: no option #:on-closed; did you mean #:on-close[?]" (refused '(menu '() #:on-closed void)))
  (check-regexp-match #rx"command: no option #:helps; did you mean #:help[?]" (refused '(command 'a "A" #:helps "x" #:run void)))
  (check-regexp-match #rx"signal-set!: no option #:to" (refused '(signal-set! s #:to 5))))

(test-case "they are procedures where they are not called"
  (define s (signal 1))
  (for ([v '(2 3)]) (apply signal-set! s (list v)))
  (check-equal? (signal-peek s) 3)
  (check-equal? (object-name signal-set!) 'signal-set!)
  (check-equal? (object-name open-window) 'open-window)
  (check-equal? (map menu-bar? (map menu-bar (list (edit-menu) (bar-menu "B")))) '(#t #t))
  (check-exn exn:fail:contract:arity? (lambda () (apply action '(a)))))
