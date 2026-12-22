#lang racket/base
;; A segmented control (#230): one of a few choices, all of them shown, joined in a band.
;;
;;   (segmented '("Day" "Week" "Month") #:name "Show" #:selection shown #:on-change (lambda (i) (signal-set! shown i)))
;;
;; It is a radio group in another dress: one stop for Tab, at the chosen one, where the arrows choose.
(require racket/contract/base "../main.rkt" "../element.rkt" "private/parts.rkt")
(provide segmented)

(define segmented
  (control-procedure 'segmented stack-type #:without '(orientation gap padding align roving role backdrop)
    (properties [selection 0 #:contract (or/c #f exact-nonnegative-integer?)]
                [on-change #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))])
    (lambda (opts pass labels)
      (define-values (current choose!) (choosing (hash-ref opts '#:selection) (hash-ref opts '#:on-change)))
      (apply pass row #:role 'radio-group #:roving 'horizontal #:gap 2 #:padding 2 #:align-self 'start
             #:backdrop (ground #:fill 'control #:line 'stroke #:radius 6)
             (for/list ([label (in-list labels)] [i (in-naturals)])
               ;; an icon button's style has a look for the chosen one
               (button label #:style 'icon-button #:role 'radio-button #:toggle? #t #:min-width 48 #:padding-x 12
                       #:checked? (signal-map (lambda (now) (eqv? now i)) current)
                       #:on-change (lambda (_) (choose! i))))))))
