#lang racket/base
;; The gallery's page of rally-kit: controls made of Rally's parts, in a package of their own (rally #362).
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt"
         (only-in "../../rally/test.rkt" headless-key! headless-root headless-frame! root-overlays))
(provide (contract-out [kit-pages (listof page?)]))

(define palette
  (example
   (define asking? (signal #f))
   (define done (signal "Nothing done yet"))
   (define (command id title . keys)
     (action id title #:keys keys #:run (lambda () (signal-set! done title))))
   (define commands
     (list (command 'open "Open a letter" '(meta #\o)) (command 'print "Print" '(meta #\p))
           (command 'spelling "Check the spelling") (command 'words "Count the words")
           (action 'send "Send" #:enabled? #f #:run void)))
   (column #:gap 8 #:align 'start
           (button "Find a command" #:key 'ask #:action (lambda () (signal-set! asking? #t)))
           (text done #:key 'done)
           (command-palette commands #:key 'palette #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f))))))

(define badges
  (example
   (define unread (signal 3))
   (row #:gap 12 #:align 'center
        (button "Inbox" (badge unread) #:key 'inbox #:action (lambda () (signal-update! unread add1)))
        (badge 128) (badge "New" #:kind 'neutral) (badge "Paid" #:kind 'success) (badge 2 #:kind 'error))))

(define cards
  (example
   (define opened (signal "No trip opened"))
   (define (trip town nights)
     (card #:key town #:width 150 #:action (lambda () (signal-set! opened town))
           (text town #:style-class 'heading)
           (text nights #:style-class 'secondary)))
   (column #:gap 12
           (wrap-row #:gap 12 #:line-gap 12 (trip "Lisbon" "3 nights") (trip "Oslo" "5 nights") (trip "Turin" "2 nights"))
           (card (text "A card that is only read" #:style-class 'heading) (text opened #:key 'opened)))))

(define empty-list
  (example
   (define letters (mutable-items))
   (define write-one
     (action 'write "Write a letter"
             #:run (lambda () (items-append! letters (format "Letter ~a" (add1 (items-count letters)))))))
   (column #:gap 8 #:height 240
           (row #:gap 8 (button #:key 'write #:action write-one)
                (button "Throw all away" #:key 'clear #:action (lambda () (items-reset! letters '()))))
           (list-or-empty letters
                          (list-view #:key 'letters #:grow 1 #:name "Letters" #:source (list-source letters))
                          (empty-state "No letters" #:key 'none #:icon 'document
                                       #:message "The letters you write are listed here.")))))

(define avatars
  (example
   (define portrait
     (render-picture 60 40 (lambda (g) (fill-rect! g "#7FB2D9" 0 0 60 40) (fill-rounded-rect! g "#F2C9A1" 20 8 20 24 10))))
   (row #:gap 12 #:align 'center
        (avatar "Ada Lovelace" #:key 'ada) (avatar "Plato") (avatar "Grace Brewster Hopper" #:size 48)
        (avatar "A painted face" #:picture portrait #:size 48))))

;; ---- the page ---------------------------------------------------------------------------------------

(define entries
  (list (list 'palette-box "Command palette" "Every command, found by typing. The arrows choose, and Return runs it." palette)
        (list 'badges "Badge" "A count or a word, which a screen reader says with the button it is in." badges)
        (list 'cards "Card" "Things that belong together. A card with an action is one button." cards)
        (list 'empty "Empty state" "What a list says while there is nothing in it." empty-list)
        (list 'avatars "Avatar" "A person's picture, or the first letters of their name." avatars)))
(define (show! hl el id) (show-example! hl el entries id))

(define kit-page
  (page 'kit "The kit" #:icon 'add #:about "Controls made of Rally's parts, in the package rally-kit, each with the whole of its code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "the palette finds a command by its words, runs it with Return, and Escape closes it"
                (lambda (hl el)
                  (define x (show! hl el 'palette-box))
                  (define (open?) (popup-shown? (part x 'palette)))
                  (click! hl (part x 'ask)) (headless-frame! hl) (expect "open" (open?) #t)
                  (type! hl "wor") (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "closed" (open?) #f) (expect "ran" (said x 'done) "Count the words")
                  (click! hl (part x 'ask)) (headless-frame! hl) (headless-key! hl 'down) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "the second" (said x 'done) "Print")
                  (click! hl (part x 'ask)) (headless-frame! hl) (headless-key! hl 'escape) (expect "Escape" (open?) #f)))
         (check "a badge is part of what names its button, and follows its signal"
                (lambda (hl el)
                  (define inbox (part (show! hl el 'badges) 'inbox))
                  (expect "named" (button-text inbox) "Inbox 3")
                  (click! hl inbox) (expect "one more" (button-text inbox) "Inbox 4")))
         (check "a card with an action is pressed by the pointer and by the keyboard"
                (lambda (hl el)
                  (define x (show! hl el 'cards))
                  (click! hl (part x "Oslo")) (expect "by the pointer" (said x 'opened) "Oslo")
                  (focus-on! hl (part x "Turin")) (headless-key! hl 'enter) (expect "by a key" (said x 'opened) "Turin")))
         (check "an empty state gives way to the list and comes back"
                (lambda (hl el)
                  (define x (show! hl el 'empty))
                  (define (empty?) (element-visible? (element-parent (part x 'none))))
                  (expect "at first" (empty?) #t)
                  (click! hl (part x 'write)) (expect "a letter" (empty?) #f)
                  (click! hl (part x 'clear)) (expect "none again" (empty?) #t)))
         (check "an avatar has the person's name"
                (lambda (hl el)
                  (expect "name" (property (part (show! hl el 'avatars) 'ada) 'name) "Ada Lovelace")
                  (expect "letters" (map initials '("Ada Lovelace" "Plato" "Grace Brewster Hopper" "")) '("AL" "P" "GH" ""))))
         (example-code-check entries))))

(define kit-pages (list kit-page))
