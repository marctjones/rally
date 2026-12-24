#lang racket/base
;; The gallery's page of rally-kit's outlines and notices (rally #362).
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt"
         (only-in "../../rally/test.rkt" element-semantics headless-frame! headless-root semantics-name))
(provide (contract-out [kit-waiting-pages (listof page?)]))

(define outlines
  (example
   (define asked (signal 0))
   (define (read-letters n) (sleep 2) (list "Lisbon" "Porto" "Faro"))
   (column #:gap 12
           (row (button "Fetch again" #:key 'again #:action (lambda () (signal-update! asked add1))))
           (task-view asked read-letters
                      #:pending (lambda () (loading-rows 3 #:key 'rows))
                      #:done (lambda (names) (column #:gap 6 (map text names)))
                      #:failed (lambda (e) (text (exn-message e) #:style-class 'error)))
           (loading-lines 3 #:key 'lines #:width 260))))

(define notices
  (example
   (define letters (signal 3))
   (define said (signal #f))
   (define (delete!)
     (signal-update! letters sub1)
     (signal-set! said (notice "A letter was deleted" #:undo (lambda () (signal-update! letters add1)))))
   (notice-area said #:key 'area #:on-dismiss (lambda () (signal-set! said #f))
                (column #:gap 10 #:align 'start #:height 160
                        (text (signal-map (lambda (n) (format "~a letters" n)) letters) #:key 'count)
                        (button "Delete one" #:key 'delete #:action delete!
                                #:enabled? (signal-map positive? letters))))))

(define entries
  (list (list 'outlines "Loading outlines" "The shape of what is to come, while it is fetched." outlines)
        (list 'notices "Notice" "It lies over the page, takes back what was done, and leaves by itself." notices)))
(define (show! hl el id) (show-example! hl el entries id))

(define waiting-page
  (page 'kit-waiting "Kit: waiting and notices" #:icon 'info
        #:about "Loading outlines and a message with an Undo button, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "an outline is one thing to a screen reader"
                (lambda (hl el)
                  (define x (show! hl el 'outlines))
                  (expect "named" (semantics-name (element-semantics (part x 'lines))) "Loading")))
         (check "a notice's button takes back what was done, and the focus stays where it was"
                (lambda (hl el)
                  (define x (show! hl el 'notices))
                  (define (undo) (findf (lambda (e) (and (button? e) (equal? (button-text e) "Undo"))) (element-descendants (part x 'area))))
                  (focus-on! hl (part x 'delete))
                  (click! hl (part x 'delete)) (headless-frame! hl)
                  (expect "deleted" (said x 'count) "2 letters")
                  (expect "the focus" (root-focused (headless-root hl)) (part x 'delete))
                  (click! hl (undo)) (headless-frame! hl)
                  (expect "taken back" (said x 'count) "3 letters")
                  (expect "the focus, again" (root-focused (headless-root hl)) (part x 'delete))))
         (example-code-check entries))))

(define kit-waiting-pages (list waiting-page))
