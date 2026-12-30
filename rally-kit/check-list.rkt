#lang racket/base
;; A list of check boxes (#241): items of which any number are checked.
;;
;;   (check-list '("Invoices" "Letters" "Travel") #:name "Back up" #:checked chosen
;;               #:on-change (lambda (now) (signal-set! chosen now)))
;;
;; It is one stop for Tab: the arrows move, and Space, Return or a click checks and unchecks the row. It is a list-view,
;; so it stays quick with many items. What is checked is a set of items.
(require racket/contract/base racket/set "../rally/main.rkt" "../rally/element.rkt" "private/parts.rkt")
(provide check-list)

(define checked/c
  (flat-named-contract 'immutable-set
                       (lambda (v) (and (set? v) (set-equal? v) (not (set-mutable? v)) (not (set-weak? v))))))

(define-control check-list list-view-type
  #:without '(source selected on-select on-activate activate-on keys)
  (properties [checked (set) #:contract (or/c checked/c signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> checked/c any)))]
              [label (lambda (item) (format "~a" item)) #:contract (takes/c (-> any/c string?))])
  (lambda (opts pass items)
    (define label (hash-ref opts '#:label))
    (define all (->signal items))
    (define-values (current choose!) (choosing (hash-ref opts '#:checked) (hash-ref opts '#:on-change)))
    (define (toggle! item)
      (define now (signal-peek current))
      (choose! (if (set-member? now item) (set-remove now item) (set-add now item))))
    ;; the row the keys are on: what Space checks
    (define at #f)
    (pass list-view
          #:source (computed (lambda ()
                               (define now (signal-ref current))
                               (list-source (signal-ref all) #:label label
                                            #:icon (lambda (item) (if (set-member? now item) 'checkbox-checked 'checkbox-unchecked))
                                            #:checked? (lambda (item) (if (set-member? now item) 'on 'off)))))
          #:on-select (lambda (item) (set! at (box item)))
          #:on-activate toggle! #:activate-on 'click
          #:keys (hash #\space (lambda () (when at (toggle! (unbox at))))))))
