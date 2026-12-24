#lang racket/base
;; The gallery's page of rally-kit's console (rally #350). rally-demo/apps/racket-console.rkt is a whole program with one.
(require racket/contract/base
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally-kit/main.rkt"
         (only-in "../../rally/editor.rkt" editor-state-string text-view-document) (only-in "../../rally/test.rkt" headless-frame! headless-key!))
(provide (contract-out [kit-console-pages (listof page?)]))

(define echo
  (example
   (define (answer s)
     (define out (transcript-output talk))
     (cond [(string->number s) => (lambda (n) (transcript-value! talk (* n n)))]
           [(equal? s "count") (void (thread (lambda () (for ([i 100000]) (displayln i out)))))]
           [(equal? s "clear") (transcript-clear! talk)]
           [else (fprintf (transcript-error-output talk) "~a is not a number\n" s)]))
   (define talk (make-transcript #:on-enter answer))
   (transcript-add! talk "Enter a number to have its square, or count, or clear.\n")
   (console talk #:key 'console #:height 220)))

(define log
  (example
   (define talk (make-transcript #:prompt #f #:limit 100))
   (define n (signal 0))
   (column #:gap 10 #:align 'stretch
           (row (button "Do something" #:key 'do
                        #:action (lambda ()
                                   (signal-update! n add1)
                                   (fprintf (transcript-output talk) "Did thing ~a\n" (signal-peek n)))))
           (console talk #:key 'log #:name "Log" #:height 160))))

(define entries
  (list (list 'echo "Console" "Return enters, Shift with Return starts another line, and Up brings back what was entered before." echo)
        (list 'log "Log" "With no prompt it only shows what is printed, here the last hundred lines." log)))

(define (show! hl el id) (show-example! hl el entries id))

(define console-page
  (page 'kit-console "Kit: console" #:icon 'document #:about "A console and a log, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "Return enters what is typed, and Up brings it back"
                (lambda (hl el)
                  (define x (part (show! hl el 'echo) 'console))
                  (define (typed) (cadr (regexp-match #rx"> ([^>]*)$" (editor-state-string (text-view-document x)))))
                  (click! hl x)
                  (for ([ch (in-string "12")]) (headless-key! hl ch))
                  (expect "typed" (typed) "12")
                  (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "entered" (typed) "")
                  (headless-key! hl 'up)
                  (expect "back again" (typed) "12")))
         (example-code-check entries))))

(define kit-console-pages (list console-page))
