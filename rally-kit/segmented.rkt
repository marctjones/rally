#lang racket/base
;; A segmented control (#230): one of a few choices, all of them shown, joined in a band.
;;
;;   (segmented '("Day" "Week" "Month") #:name "Show" #:selected shown #:on-change (lambda (s) (signal-set! shown s)))
;;
;; The choices are any values, each shown by its #:label, as those of `choice`.
;;
;; It is a radio group in another dress: one stop for Tab, at the chosen one, where the arrows choose.
(require racket/contract/base "../rally/main.rkt" "../rally/element.rkt" "private/parts.rkt")
(provide segmented)

(define-control segmented stack-type #:without '(orientation gap padding align roving role backdrop)
  (properties [selected the-first #:contract any/c]
              [label label-text #:contract (takes/c (-> any/c string?))]
              [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))])
  (lambda (opts pass choices)
    (define-values (current choose!) (choosing (first-if-none (hash-ref opts '#:selected) choices) (hash-ref opts '#:on-change)))
    (define label-of (hash-ref opts '#:label))
    (apply pass row #:role 'radio-group #:roving 'horizontal #:gap 2 #:padding 2 #:align-self 'start
           #:backdrop (ground #:fill 'control #:line 'stroke #:radius 'radius-md)
           (for/list ([c (in-list choices)])
             ;; an icon button's style has a look for the chosen one
             (button (label-of c) #:style 'icon-button #:role 'radio-button #:toggle? #t #:min-width 48 #:padding-x 12
                     #:checked? (signal-map (lambda (now) (equal? now c)) current)
                     #:on-change (lambda (_) (choose! c)))))))
