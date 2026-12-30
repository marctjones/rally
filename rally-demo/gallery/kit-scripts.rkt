#lang racket/base
;; The gallery's page of scripts made afterwards (rally #741): what was done in a list of matters is picked, becomes a script that asks for what the person
;; wants asked, and is a command in the menu of each matter from then on. Beside it, what an assistant proposes: the same data, looked at before it is done.
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/objects.rkt" "../../rally/forms.rkt" "../../rally/work.rkt" "../../rally/scripts.rkt" "../../rally-kit/script-maker.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key!))
(provide (contract-out [kit-script-pages (listof page?)]))

(define made-afterwards
  (example
   (struct matter (id title due open?) #:transparent)
   (define state (signal (work (hash 1 (matter 1 "Lease" "May" #t) 2 (matter 2 "Licence" "June" #t) 3 (matter 3 "Will" "June" #t)))))
   (define (all) (work-value (signal-peek state)))
   (define (change! label m) (signal-update! state (lambda (w) (work-change w label (lambda (v) (hash-set v (matter-id m) m))))))
   (define matter-kind (kind 'matter matter? #:label matter-title #:key matter-id #:find (lambda (id _place) (hash-ref (all) id #f))))
   (define one (need matter-kind "Which matter?"))
   (define put-off
     (command 'put-off "Put Off…" #:takes (list one (value-need 'due "Until when?" (choice-value '("May" "June" "July"))))
              #:run (lambda (m due) (change! "Put Off" (struct-copy matter m [due due])))))
   (define close
     (command 'close "Close" #:takes (list one) #:enabled? (lambda (m) (or (matter-open? m) (off-because "It is closed already")))
              #:run (lambda (m) (change! "Close" (struct-copy matter m [open? #f])))))
   ;; steps-done joins the steps of the work with the commands that changed nothing in it. A program made with app has both
   (define commands (signal (list put-off close)))
   (define done (steps-done (command-log) state))
   (define (keep! s)
     (signal-update! commands (lambda (now) (append now (list (script->command s now #:work state))))))
   (row #:gap 16 #:grow 1 #:align 'stretch
        (column #:gap 8 #:grow 1 #:align 'stretch
                (signal-view commands #:key 'matters
                             (lambda (now)
                               (list-view #:name "Matters" #:height 130 #:columns '(("Matter" #f) ("Until" 60) ("" 60)) #:commands now
                                          #:source (signal-map (lambda (w) (list-source (sort (hash-values (work-value w)) < #:key matter-id) #:key matter-id #:label matter-title #:presents values
                                                                                        #:cells (lambda (m) (list (matter-due m) (if (matter-open? m) "" "Closed")))))
                                                               state))))
                (signal-view commands #:key 'buttons
                             (lambda (now) (apply wrap-row #:gap 8 (button "Undo" #:action (work-undo-action state)) (for/list ([c now]) (button (command-title c) #:action c))))))
        (column #:key 'maker #:grow 1 #:align 'stretch
                (script-maker done (lambda () (signal-ref commands)) #:on-make keep!)))))

(define proposed
  (example
   (define state (signal (work (hash "Milk" 1 "Bread" 2))))
   (define (all) (work-value (signal-peek state)))
   (define item (kind 'item string? #:key values #:find (lambda (name _place) (and (hash-has-key? (all) name) name)) #:key-help "The name of an item on the list, as \"Milk\""))
   (define set-amount
     (command 'set-amount "Set Amount" #:help "Says how many of an item to buy" #:takes (list (need item "Of what?") (value-need 'amount "How many?" (number-value #:min 1)))
              #:run (lambda (name n) (signal-update! state (lambda (w) (work-change w "Set Amount" (lambda (v) (hash-set v name n))))))))
   ;; what an assistant is told is (commands->data (list set-amount)). It answers with JSON, as a request at the door
   (define answer
     (hasheq 'name "Double the shopping" 'steps (list (hasheq 'command "set-amount" 'with (hasheq 'item "Milk" 'amount 2))
                                                      (hasheq 'command "set-amount" 'with (hasheq 'item "Bread" 'amount 4)))))
   (define said (signal ""))
   (define (accept! d)
     (define result (script-run (data->script d) (list set-amount) #f #:work state #:author (author 'client "Assistant")))
     (signal-set! said (if (off-because? result) (off-because-why result) "Done, as one step.")))
   (define wrong (hash-set answer 'steps (append (hash-ref answer 'steps) (list (hasheq 'command "set-amount" 'with (hasheq 'item "Eggs" 'amount 6))))))
   (column #:gap 10 #:align 'stretch
           (text #:key 'list (signal-map (lambda (w) (format "~a milk, ~a bread" (hash-ref (work-value w) "Milk") (hash-ref (work-value w) "Bread"))) state))
           (wrap-row #:gap 8
                     (button "Accept the proposal" #:key 'accept #:action (lambda () (accept! answer)))
                     (button "Accept one with a mistake" #:key 'wrong #:action (lambda () (accept! wrong)))
                     (button "Undo" #:key 'undo #:action (work-undo-action state)))
           (text said #:key 'said #:wrap? #t #:live 'polite)
           (text (signal-map (lambda (w) (define steps (work-steps w)) (if (null? steps) "No steps yet" (format "Last step: ~a, by ~a" (work-step-label (first steps)) (let ([a (work-step-author (first steps))]) (if (author? a) (author-name a) "you"))))) state)
                 #:style-class 'secondary))))

(define entries
  (list (list 'made "Made afterwards" "Close a matter. Pick that step on the right, choose Ask each time, name it and make it: a command like the others." made-afterwards)
        (list 'proposed "Proposed by an assistant" "A proposal is a list of commands, done as one step under the assistant's name, or not at all." proposed)))

(define scripts-page
  (page 'kit-scripts "Kit: scripts made afterwards" #:icon 'clock #:about "What was done, made into a command that does it again; and what an assistant proposes, done as one step. With their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "a proposal is one step, and one with a mistake changes nothing"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'proposed))
                  (define (now) (text-content-of (part x 'list)))
                  (click! hl (part x 'wrong)) (headless-frame! hl)
                  (expect "nothing changed" (now) "1 milk, 2 bread")
                  (expect "it says why" (regexp-match? #rx"^Step 3, Set Amount: This is no longer there" (text-content-of (part x 'said))) #t)
                  (click! hl (part x 'accept)) (headless-frame! hl)
                  (expect "both changed" (now) "2 milk, 4 bread")
                  (click! hl (part x 'undo)) (headless-frame! hl)
                  (expect "both back" (now) "1 milk, 2 bread")))
         (example-code-check entries))))
(define (text-content-of el) (semantics-name (element-semantics el)))

(define kit-script-pages (list scripts-page))
