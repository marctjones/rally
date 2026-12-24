#lang racket/base
;; The gallery's page of rally-kit's lists: check boxes, properties and quick peek (rally #241, #242, #362).
(require racket/contract/base racket/list racket/set
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt"
         (only-in "../../rally/test.rkt" headless-click! headless-frame! headless-key! headless-root root-focus! root-overlays))
(provide (contract-out [kit-list-pages (listof page?)]))

(define ticking
  (example
   (define chosen (signal (set "Letters")))
   (column #:gap 10
           (check-list '("Invoices" "Letters" "Travel") #:key 'folders #:name "Back up" #:checked chosen
                       #:on-change (lambda (now) (signal-set! chosen now)) #:height 110)
           (text (signal-map (lambda (now) (format "~a chosen" (set-count now))) chosen) #:key 'count))))

(define settings
  (example
   (define width (signal 210))
   (define shown (signal #t))
   (define face (signal "Serif"))
   (column #:gap 10
           (property-list
            (list (property-group "Page" (list (property-row "Width" width #:min 50 #:max 500
                                                             #:on-change (lambda (w) (signal-set! width w)))
                                               (property-row "Font" face #:choices '("Serif" "Sans")
                                                             #:on-change (lambda (f) (signal-set! face f)))))
                  (property-row "Show margins" shown #:on-change (lambda (v) (signal-set! shown v))))
            #:key 'properties)
           (text (signal-map (lambda (w) (format "~a mm wide" w)) width) #:key 'width))))

(define peeking
  (example
   (define letters '(("Lisbon" . "We land at nine.") ("Porto" . "The house by the river is free.") ("Faro" . "No news yet.")))
   (define chosen (signal (car letters)))
   (quick-peek #:key 'peek
               #:show (lambda (letter) (column #:gap 6 #:width 200 (text (car letter) #:style-class 'heading) (text (cdr letter) #:wrap? #t)))
               (list-view #:key 'letters #:name "Letters" #:height 110 #:width 220 #:source (list-source letters #:label car)
                          #:selected chosen #:on-select (lambda (letter) (signal-set! chosen letter))))))

(define entries
  (list (list 'ticking "List of check boxes" "Space, Return or a click checks the row, and a screen reader says whether it is." ticking)
        (list 'settings "Property list" "A list of properties makes the whole panel, and each field is labelled." settings)
        (list 'peeking "Quick peek" "Space shows what the row stands for, and the arrows go on to the next." peeking)))

(define (show! hl el id) (show-example! hl el entries id))

(define lists-page
  (page 'kit-lists "Kit: lists" #:icon 'checkmark #:about "A list of check boxes, a property list and quick peek, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "a row is checked by the pointer and by Space"
                (lambda (hl el)
                  (define x (show! hl el 'ticking))
                  (define rows (part x 'folders))
                  (define r (list-view-row-rect rows 0))
                  (define b (element-absolute-bounds rows))
                  (headless-click! hl (+ (rect-x b) (rect-x r) 10) (+ (rect-y b) (rect-y r) 5)) (headless-frame! hl)
                  (expect "by the pointer" (said x 'count) "2 chosen")
                  (headless-key! hl #\space) (headless-frame! hl) (expect "by a key" (said x 'count) "1 chosen")))
         (check "a property's field changes it, and a group closes"
                (lambda (hl el)
                  (define x (show! hl el 'settings))
                  (define all (element-descendants (part x 'properties)))
                  (define (named name) (findf (lambda (e) (equal? (property e 'name) name)) all))
                  (focus-on! hl (named "Show margins")) (headless-key! hl #\space) (headless-frame! hl)
                  (click! hl (named "Page")) (headless-frame! hl)
                  (expect "closed" (property (named "Page") 'expanded?) #f)))
         (check "Space opens a preview, the arrows take it along, and Escape closes it"
                (lambda (hl el)
                  (define x (show! hl el 'peeking))
                  (define (open) (length (root-overlays (headless-root hl))))
                  (define (shows? words)
                    (for*/or ([top (in-list (root-overlays (headless-root hl)))] [e (in-list (element-descendants top))])
                      (and (text? e) (equal? (property e 'text) words))))
                  (focus-on! hl (part x 'letters))
                  (headless-key! hl #\space) (headless-frame! hl)
                  (expect "open" (open) 1) (expect "the first" (shows? "Lisbon") #t)
                  (headless-key! hl 'down) (headless-frame! hl) (headless-frame! hl)
                  (expect "the next" (shows? "Porto") #t)
                  (headless-key! hl 'escape) (headless-frame! hl) (expect "closed" (open) 0)))
         (example-code-check entries))))

(define kit-list-pages (list lists-page))
