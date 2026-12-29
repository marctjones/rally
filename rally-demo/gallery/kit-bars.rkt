#lang racket/base
;; The gallery's page of rally-kit's small bars: one of a few, stars, a message and a path (rally #230, #231, #232, #238).
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt" "../controls/star-rating.rkt"
         (only-in "../../rally/test.rkt" element-semantics headless-frame! headless-key! headless-root root-overlays semantics-name semantics-role))
(provide (contract-out [kit-bar-pages (listof page?)]))

(define segments
  (example
   (define shown (signal 0))
   (define spans '("Day" "Week" "Month"))
   (column #:gap 10 #:align 'start
           (segmented spans #:key 'spans #:name "Show" #:selection shown #:on-change (lambda (i) (signal-set! shown i)))
           (text (signal-map (lambda (i) (string-append "One " (list-ref spans i))) shown) #:key 'span))))

(define stars
  (example
   (define given (signal 3))
   (column #:gap 10 #:align 'start
           (star-rating #:key 'mine #:name "Your rating" #:value given #:on-change (lambda (n) (signal-set! given n)))
           (text (signal-map (lambda (n) (format "You gave ~a" n)) given) #:key 'given)
           (star-rating #:key 'others #:name "What others gave" #:value 4 #:read-only? #t))))

(define messages
  (example
   (define locked? (signal #t))
   (column #:gap 10
           (info-bar "This letter can only be read." #:key 'locked #:kind 'caution #:visible? locked?
                     #:action (action 'unlock "Edit it anyway" #:run (lambda () (signal-set! locked? #f)))
                     #:on-dismiss (lambda () (signal-set! locked? #f)))
           (info-bar "The letter was sent." #:kind 'success)
           (info-bar "The printer does not answer." #:kind 'error)
           (row (button "Lock the letter" #:key 'lock #:action (lambda () (signal-set! locked? #t)))))))

(define folders
  (example
   (define way (signal '("Home" "Letters" "2026" "December" "Drafts")))
   (define (go! place)
     (signal-update! way (lambda (now) (reverse (member place (reverse now))))))
   (column #:gap 10 #:align 'start
           (breadcrumb way #:key 'way #:on-go go!)
           (button "Start again" #:key 'again
                   #:action (lambda () (signal-set! way '("Home" "Letters" "2026" "December" "Drafts")))))))

;; ---- the page ---------------------------------------------------------------------------------------

(define entries
  (list (list 'segments "Segmented control" "One of a few choices, all of them shown. The arrows choose." segments)
        (list 'stars "Star rating" "An example to copy: rally-demo/controls/star-rating.rkt. The arrows change it, and a screen reader says, for example, 3 of 5." stars)
        (list 'messages "Info bar" "It comes and goes without taking the focus, and a screen reader says it." messages)
        (list 'folders "Breadcrumb" "The way to the place shown. The places left out are in a menu." folders)))
(define (show! hl el id) (show-example! hl el entries id))

(define bars-page
  (page 'kit-bars "Kit: bars" #:icon 'add #:about "A segmented control, stars, an info bar and a breadcrumb, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "a segmented control is a radio group, which the pointer and the arrows work"
                (lambda (hl el)
                  (define x (show! hl el 'segments))
                  (define spans (part x 'spans))
                  (expect "role" (semantics-role (element-semantics spans)) 'radio-group)
                  (click! hl (second (element-children spans))) (expect "by the pointer" (said x 'span) "One Week")
                  (headless-key! hl 'right) (expect "by a key" (said x 'span) "One Month")))
         (check "stars change by the pointer and the arrows, and say how many of how many"
                (lambda (hl el)
                  (define x (show! hl el 'stars))
                  (define mine (element-children (part x 'mine)))
                  (expect "said" (semantics-name (element-semantics (third mine))) "3 of 5")
                  (click! hl (fifth mine)) (expect "by the pointer" (said x 'given) "You gave 5")
                  (headless-key! hl 'left) (expect "by a key" (said x 'given) "You gave 4")
                  (expect "only shown" (semantics-name (element-semantics (part x 'others))) "What others gave, 4 of 5")))
         (check "an info bar goes when it is dismissed and comes back, and the focus stays"
                (lambda (hl el)
                  (define x (show! hl el 'messages))
                  (define (there?) (element-visible? (part x 'locked)))
                  (click! hl (last (element-children (part x 'locked)))) (headless-frame! hl) (expect "gone" (there?) #f)
                  (focus-on! hl (part x 'lock)) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "back" (there?) #t) (expect "the focus" (root-focused (headless-root hl)) (part x 'lock))))
         (check "a breadcrumb goes to a place, and has those left out in a menu"
                (lambda (hl el)
                  (define x (show! hl el 'folders))
                  (define (names) (filter values (map button-text (filter button? (element-descendants (part x 'way))))))
                  (define (named name) (findf (lambda (e) (and (button? e) (equal? (button-text e) name))) (element-descendants (part x 'way))))
                  (expect "shown" (names) '("Home" "2026" "December"))
                  (click! hl (findf (lambda (e) (equal? (property e 'name) "More places")) (element-descendants (part x 'way))))
                  (headless-frame! hl) (expect "a menu" (length (root-overlays (headless-root hl))) 1)
                  (headless-key! hl 'escape) (headless-frame! hl)
                  (click! hl (named "December")) (headless-frame! hl) (expect "gone there" (names) '("Home" "Letters" "2026"))))
         (example-code-check entries))))

(define kit-bar-pages (list bars-page))
