#lang racket/base
;; The gallery's page of commands that say why they are off (rally #697): three commands on invoices, each with its own reasons and the step
;; that would allow it, in a toolbar, in the menu of an invoice, on their keys and in the command palette.
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" "../../rally/objects.rkt" "../../rally/element.rkt" (only-in "../../rally/draw.rkt" rect-x rect-y)
         (only-in "../../rally-kit/command-palette.rkt" command-palette)
         (only-in "../../rally/test.rkt" headless-click! headless-frame! headless-key! headless-move! headless-right-click! headless-root headless-tick! root-focus! root-focused root-overlays root-tooltip))
(provide (contract-out [why-off-pages (listof page?)]))

(struct invoice (number client state) #:transparent)      ; state: 'draft 'sent 'paid
(define (name-of i) (format "Invoice ~a, ~a" (invoice-number i) (invoice-client i)))
(define (state-text i) (case (invoice-state i) [(draft) "Draft"] [(sent) "Sent"] [else "Paid"]))

(define (why-off-view)
  (define invoices (signal (list (invoice 1041 "Birch" 'paid) (invoice 1042 "Okafor" 'sent) (invoice 1043 "Voss" 'draft))))
  (define chosen (signal 1042))
  (define heard (signal "Rest the pointer on a grey button, or press it."))
  (define open? (signal #f))
  (define (say! f . args) (signal-set! heard (apply format f args)))
  (define (put! i state)
    (signal-update! invoices (lambda (all) (for/list ([x (in-list all)]) (if (= (invoice-number x) (invoice-number i)) (struct-copy invoice x [state state]) x)))))
  (define (send! i) (put! i 'sent) (say! "~a is sent." (name-of i)))
  (define (pay! i) (put! i 'paid) (say! "~a is paid." (name-of i)))
  (define (take-back! i) (put! i 'draft) (say! "~a is a draft again." (name-of i)))
  (define (delete! i) (signal-update! invoices (lambda (all) (filter (lambda (x) (not (= (invoice-number x) (invoice-number i)))) all))) (say! "~a is deleted." (name-of i)))
  ;; what each command says of an invoice: #t, or why not
  (define (may-send i)
    (case (invoice-state i)
      [(draft) #t]
      [(sent) (off-because "This invoice is already sent" #:offer (action 'take-back "Take It Back" #:run (lambda () (take-back! i))))]
      [else (off-because "This invoice is already paid")]))
  (define (may-pay i)
    (case (invoice-state i)
      [(sent) #t]
      [(draft) (off-because "Only an invoice that was sent can be paid" #:offer (action 'send-now "Send It Now" #:run (lambda () (send! i))))]
      [else (off-because "This invoice is already paid")]))
  (define (may-delete i)
    (if (eq? (invoice-state i) 'draft) #t (off-because "An invoice that was sent has to be kept for seven years, so it can't be deleted")))
  (define all
    (for/list ([c (in-list (list (list 'send "Send" 'send '((meta #\e)) may-send send!) (list 'pay "Record Payment" 'checkmark '((meta #\r)) may-pay pay!)
                                 (list 'delete "Delete" 'delete '(delete) may-delete delete!)))])
      (define-values (id title icon keys may run!) (apply values c))
      (list (command id title #:takes (list (need invoice? "Which invoice?")) #:icon icon #:keys keys #:enabled? may #:run run!)
            ;; the same for the invoice that is chosen
            (action id title #:icon icon #:keys keys
                    #:enabled? (computed (lambda () (let ([i (current)]) (if i (may i) (off-because "No invoice is chosen")))))
                    #:run (lambda () (run! (current)))))))
  (define (current) (findf (lambda (i) (eqv? (invoice-number i) (signal-ref chosen))) (signal-ref invoices)))
  (column #:gap 12 #:padding 4 #:grow 1 #:align 'start #:min-width 480
          (toolbar #:key 'bar (map second all) menu-separator (button "All commands" #:key 'opener #:style-class 'subtle #:action (lambda () (signal-set! open? #t))))
          (list-view #:key 'rows #:name "Invoices" #:height 110 #:width 480 #:commands (map first all)
                     #:source (signal-map (lambda (is) (list-source is #:key invoice-number #:label name-of #:detail state-text)) invoices)
                     #:selected chosen #:on-select (lambda (i) (signal-set! chosen (invoice-number i))))
          (text heard #:key 'heard #:live 'polite)
          (text "Tab stops at a button that says why. Return shows the step it offers. The reason is also in the invoice's menu, at the commands' keys, in the list of all commands and for a screen reader."
                #:style-class 'secondary #:wrap? #t #:max-width 480)
          (command-palette (map second all) #:open? open? #:on-dismiss (lambda () (signal-set! open? #f)))))

(define (the-button el name) (findf (lambda (e) (and (button? e) (equal? (accessibility-name e) name))) (element-descendants el)))
(define (accessibility-name e) (semantics-name (element-semantics e)))
(define (explanation hl) (findf (lambda (o) (eq? (property o 'role) 'dialog)) (root-overlays (headless-root hl))))
(define (its-button hl) (findf button? (element-descendants (explanation hl))))

(define why-off-pages
  (list
   (page 'why-off "Why a command is off" #:icon 'info
         #:about "A command that can't run now says why, in the program's words, and offers the step that would allow it: with the pointer, the keyboard and a screen reader."
         #:view why-off-view
         #:exercise (exercise "Move over the invoices, which changes what is off and why"
                              (lambda (el r) (root-focus! r (part el 'rows)) (lambda (i) (press! r (if (even? (quotient i 2)) 'down 'up)))))
         #:checks
         (list
          (check "a resting pointer shows why, and a press offers the step"
                 (lambda (hl el)
                   (define b (the-button el "Send"))
                   (define-values (x y) (middle b))
                   (headless-move! hl x y) (headless-tick! hl 1000)
                   (expect "why" (property (root-tooltip (headless-root hl)) 'text) "Send\nThis invoice is already sent")
                   (click! hl b)
                   (click! hl (its-button hl))
                   (expect "taken back" (said el 'heard) "Invoice 1042, Okafor is a draft again.")
                   (expect "it is on" (element-enabled? b) #t)))
          (check "the keyboard gets there too"
                 (lambda (hl el)
                   (focus-on! hl (the-button el "Send"))
                   (headless-key! hl 'enter)
                   (headless-key! hl 'enter)
                   (expect "taken back" (said el 'heard) "Invoice 1042, Okafor is a draft again.")
                   (expect "the focus is back" (root-focused (headless-root hl)) (the-button el "Send"))))
          (check "a key of a command that is off for this invoice says why"
                 (lambda (hl el)
                   (focus-on! hl (part el 'rows))
                   (headless-key! hl 'delete)
                   (expect "why" (and (regexp-match? #rx"seven years" (property (root-tooltip (headless-root hl)) 'text)) #t) #t)))
          (check "the menu of an invoice has the reasons for that one"
                 (lambda (hl el)
                   ;; the first row, which is paid, while the chosen one is sent
                   (define b (element-absolute-bounds (part el 'rows)))
                   (headless-right-click! hl (+ 30 (rect-x b)) (+ 12 (rect-y b)))
                   (headless-key! hl 'down)
                   (headless-key! hl 'enter)
                   (expect "why" (property (root-tooltip (headless-root hl)) 'text) "This invoice is already paid")))))))
