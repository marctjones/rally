#lang racket/base
;; A command palette (#362): every command of an application, found by typing. It is a picker (#416) over actions.
;;
;;   (define asking? (signal #f))
;;   (column #:keys (hash '(meta shift #\p) (lambda () (signal-set! asking? #t)))
;;           ...
;;           (command-palette commands #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f))))
;;
;; commands is a list of actions, or a signal of one: the actions of the menu bar and the toolbar, which carry their titles,
;; keys, icons and whether they can run. One that cannot is left out, or comes after the others with the reason when it says why (rally's
;; off-because): choosing it offers the step that would allow it. The focus is back where it was before the command runs, so Copy
;; copies from there.
;;
;; #:rank says how well a command goes with what is typed: a number, higher first, or #f to leave it out. Commands that go
;; equally well keep their order.
(require racket/contract/base "../rally/main.rkt" "../rally/element.rkt" "words.rkt" "picker.rkt" "private/parts.rkt")
(provide command-palette
         (contract-out [command-rank (-> string? action? (or/c #f real?))]))

(define (command-rank typed act) (text-rank typed (menu-label-text (action-title act))))

(define-control command-palette popup-type #:without '(anchor placement kind match-width?)
  (properties [open? #f #:contract boolean?] [on-dismiss #f #:contract (or/c #f (takes/c (-> any)))]
              [rank command-rank #:contract (takes/c (-> string? action? (or/c #f real?)))])
  (lambda (opts pass commands)
    (define all (->signal commands))
    ;; (number . action): an action may be in the list twice, and is two rows then
    (define offered
      (computed (lambda () (for/list ([a (in-list (signal-ref all))] [i (in-naturals)] #:when (or (action-offered? a) (action-off-because a))) (cons i a))) #:equal? eq?))
    (define el
      (pass picker
            (picker-step offered #:title (kit-word 'commands) #:prompt (kit-word 'find-command) #:empty (kit-word 'no-commands)
                         #:key car #:label (lambda (c) (menu-label-text (action-title (cdr c))))
                         #:icon (lambda (c) (action-icon (cdr c)))
                         #:detail (lambda (c) (let ([keys (action-keys-now (cdr c))]) (and (pair? keys) (shortcut->string (car keys)))))
                         #:enabled? (lambda (c) (or (action-offered? (cdr c)) (action-off-because (cdr c)) #f))
                         #:rank (let ([rank (hash-ref opts '#:rank)]) (lambda (typed c) (rank typed (cdr c))))
                         #:on-choose (lambda (c)
                                       (define r (element-root-of el))
                                       (lambda () (root-perform! r (cdr c)))))
            #:open? (hash-ref opts '#:open?) #:on-dismiss (hash-ref opts '#:on-dismiss)))
    el))
