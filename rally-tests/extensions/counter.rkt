#lang racket/base
;; An extension for rally-extension-test.rkt that does as an extension should, and tries what it can't when told to
(require racket/tcp rally/extension-program rally/describe)
(define n 0)
(define said "")
(define (show!)
  (show-view! (column/data
               (text/data (format "Pressed ~a times" n) #:key 'count)
               (text/data said #:key 'said)
               (button/data "Press" #:key 'press #:action 'press)
               (button/data "Ask" #:key 'ask #:action 'ask)
               (button/data "Act" #:key 'act #:action 'act)
               (button/data "Escape" #:key 'escape #:action 'escape)
               (button/data "Connect" #:key 'connect #:action 'connect)
               (button/data "Fail" #:key 'fail #:action 'fail)
               (field/data "" #:label "Name" #:key 'name #:on-change 'named))))
(define (say! s) (set! said s) (show!))
(define-syntax-rule (try e) (with-handlers ([exn:fail? (lambda (_) "refused")]) e "done"))
(define (connection port)                     ; Windows lets it wait for an answer that never comes
  (define made? #f)
  (sync/timeout 5 (thread (lambda () (try (let-values ([(in out) (tcp-connect "127.0.0.1" port)]) (set! made? #t))))))
  (if made? "done" "refused"))
(define (heard _view e)
  (case (view-event-id e)
    [(press) (set! n (add1 n)) (show!)]
    [(ask) (say! (hash-ref (ask-application "title" (hasheq 'number 7)) 'title))]
    [(act) (say! (with-handlers ([exn:fail:refused? exn:fail:refused-code]) (ask-application "erase")))]
    [(escape) (say! (string-append (try (call-with-input-file (vector-ref (current-command-line-arguments) 0) read-line)) " " (try (call-with-output-file "/tmp/rally-extension-was-here" void))))]
    [(connect) (say! (format "connection ~a" (connection (string->number (vector-ref (current-command-line-arguments) 1)))))]
    [(fail) (error "this one fails")]
    [(named) (say! (format "Hello ~a" (view-event-value e)))]))
(run-extension #:start (lambda ()
                         (set-commands! (list (extension-command 'greet "Greet" #:for 'client) (extension-command 'other "Other" #:for 'secret)))
                         (printf "a line for the log\n")
                         (say! (format "~a ~a" (extension-requests) (extension-views))))
               #:on-event heard
               #:on-command (lambda (id data) (say! (format "~a ~a" id data))))
(module test racket/base)      ; `raco test` of the folder has nothing to run here
