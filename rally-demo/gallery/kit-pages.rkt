#lang racket/base
;; The gallery's page of rally-kit's pages: a sidebar, a pager, wizard steps and focus mode (rally #235, #236, #237, #362).
(require racket/contract/base racket/list racket/string
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/dock.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt" "../controls/focus-mode.rkt"
         (only-in "../../rally/test.rkt" headless-click! headless-frame! headless-key! headless-root))
(provide (contract-out [kit-pages-pages (listof page?)]))

(define sidebar
  (example
   (define (page-of heading) (lambda () (column #:gap 8 #:padding 10 (text heading #:style-class 'heading) (checkbox "Show advice"))))
   (nav-sidebar (list (tab 'general "General" (page-of "General") #:icon 'settings)
                      (tab 'documents "Documents" (page-of "Documents") #:icon 'document)
                      (tab 'about "About" (page-of "About") #:icon 'info))
                #:key 'sidebar #:sidebar-width 160 #:height 220)))

(define turning
  (example
   (define (card-of words) (lambda () (column #:padding 24 (text words #:style-class 'heading))))
   (pager (list (card-of "Welcome") (card-of "Write a letter") (card-of "Send it"))
          #:key 'pager #:name "Getting started" #:height 180)))

(define steps
  (example
   (define name (signal ""))
   (define done (signal "Not finished"))
   (column #:gap 8
           (wizard (list (wizard-step "Your name" (lambda () (column (text-field name #:key 'name #:name "Your name"
                                                                                 #:on-edit (lambda (s) (signal-set! name s)))))
                                      #:complete? (signal-map non-empty-string? name))
                         (wizard-step "Confirm" (lambda () (text (signal-map (lambda (s) (string-append "Hello, " s)) name)))))
                   #:key 'wizard #:height 200 #:on-finish (lambda () (signal-set! done "Finished")))
           (text done #:key 'done))))

(define focusing
  (example
   (define layout (signal (dock-layout (dock-split 'horizontal (list (dock-tabs '("Letter")) (dock-tabs '("Notes")))))))
   (define alone (signal #f))
   (define faint? (signal #f))
   (define (pane-of name)
     (define inside (column #:padding 8 (text-field "" #:name name #:placeholder name)))
     (if (equal? name "Letter") inside (dimmed #:key 'notes #:dimmed? faint? inside)))
   (column #:gap 8
           (row #:gap 12
                (checkbox "Only the letter" #:key 'only #:checked? (signal-map (lambda (id) (and id #t)) alone)
                          #:on-change (lambda (on?) (signal-set! alone (and on? "Letter"))))
                (checkbox "Dim the notes" #:key 'dim #:checked? faint? #:on-change (lambda (on?) (signal-set! faint? on?))))
           (dock #:key 'dock #:height 180 #:pane pane-of
                 #:layout (signal-map (lambda (l id) (if id (dock-solo l id) l)) layout alone)
                 #:on-edit (lambda (e)
                             (define change (if (signal-peek alone) dock-solo-apply dock-apply))
                             (signal-update! layout (lambda (l) (change l e))))))))

(define entries
  (list (list 'sections "Navigation sidebar" "Choosing a section shows its page, and each page keeps its state." sidebar)
        (list 'turning "Pager" "The buttons, the dots and Page Up and Page Down go to the same pages." turning)
        (list 'steps "Wizard steps" "Next waits until the step is complete, and Back keeps what was entered." steps)
        (list 'focusing "Focus mode" "An example to copy: rally-demo/controls/focus-mode.rkt. One pane alone, or the others dimmed. Leaving it brings all back as it was." focusing)))

;; The heading of a page.
(define (heading-of page) (property (findf text? (element-descendants page)) 'text))
(define (show! hl el id) (show-example! hl el entries id))

(define pages-page
  (page 'kit-pages "Kit: pages" #:icon 'navigation #:about "A sidebar, a pager, wizard steps and focus mode, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "a section is chosen by the pointer and by the arrows"
                (lambda (hl el)
                  (define x (show! hl el 'sections))
                  (define split (part x 'sidebar))
                  (define sections (findf list-view? (element-descendants split)))
                  (define (shown) (heading-of (signal-view-child (findf signal-view? (element-descendants split)))))
                  (focus-on! hl sections) (headless-key! hl 'down) (headless-frame! hl)
                  (expect "by a key" (shown) "Documents")
                  (define r (list-view-row-rect sections 2))
                  (define b (element-absolute-bounds sections))
                  (headless-click! hl (+ (rect-x b) (rect-x r) 10) (+ (rect-y b) (rect-y r) 5)) (headless-frame! hl)
                  (expect "by the pointer" (shown) "About")
                  (focus-on! hl (car (split-view-dividers split))) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "the list collapsed" (split-view-points split 'sections) 0)))
         (check "a pager's buttons and Page Up and Page Down go to the same pages"
                (lambda (hl el)
                  (define x (show! hl el 'turning))
                  (define all (element-descendants (part x 'pager)))
                  (define (named name) (findf (lambda (e) (and (button? e) (equal? (property e 'name) name))) all))
                  (define (said?) (for/or ([e (in-list (element-descendants (part x 'pager)))])
                                    (and (text? e) (equal? (property e 'text) "2 of 3"))))
                  (click! hl (named "Next page")) (headless-frame! hl) (expect "by the pointer" (said?) #t)
                  (focus-on! hl (named "Next page")) (headless-key! hl 'page-down) (headless-key! hl 'page-up)
                  (headless-frame! hl) (expect "by keys" (said?) #t)))
         (check "a wizard's Next waits for the step, Back keeps what was entered and the focus follows"
                (lambda (hl el)
                  (define x (show! hl el 'steps))
                  (define (named name) (findf (lambda (e) (and (button? e) (equal? (button-text e) name)))
                                              (element-descendants (part x 'wizard))))
                  (expect "waits" (element-enabled? (named "Next")) #f)
                  (focus-on! hl (part x 'name)) (type! hl "Ada") (headless-frame! hl)
                  (click! hl (named "Next")) (headless-frame! hl) (click! hl (named "Back")) (headless-frame! hl)
                  (expect "kept" (text-field-text (part x 'name)) "Ada")
                  (expect "the focus" (root-focused (headless-root hl)) (part x 'name))))
         (check "one pane is alone, and the other comes back as the same element"
                (lambda (hl el)
                  (define x (show! hl el 'focusing))
                  (define d (part x 'dock))
                  (define notes (dock-pane-element d "Notes"))
                  (define (shown? pane) (and (element-root-of (dock-pane-element d pane)) #t))
                  (click! hl (part x 'only)) (headless-frame! hl)
                  (expect "alone" (list (shown? "Letter") (shown? "Notes")) '(#t #f))
                  (click! hl (part x 'only)) (headless-frame! hl)
                  (expect "back" (list (shown? "Notes") (eq? (dock-pane-element d "Notes") notes)) '(#t #t))))
         (example-code-check entries))))

(define kit-pages-pages (list pages-page))
