#lang racket/base
;; A card (#234): things that belong together, on a ground of their own.
;;
;;   (card (text "Lisbon" #:style-class 'heading) (text "3 nights"))
;;   (card #:action open-trip #:name "Lisbon, 3 nights" (text "Lisbon") ...)    all of it is pressed
;;
;; With an action it is a button: one stop for Tab, with a button's looks under the pointer, pressed and focused. What is
;; in it is then only shown; without a #:name its texts name it. A wall of cards is a wrap-row of them.
(require racket/contract/base "../main.rkt" "../element.rkt" "private/parts.rkt")
(provide card)

(define card
  (control-procedure 'card stack-type #:without '(orientation backdrop)
    (properties [action #f #:contract (or/c #f (takes/c (-> any)))]
                [gap 8 #:contract (>=/c 0)] [padding 12 #:contract (>=/c 0)]
                [align 'stretch #:contract (or/c 'start 'center 'end 'stretch)])
    (lambda (opts pass . children)
      (define action (hash-ref opts '#:action))
      (if action
          (pass button #:action action #:center? #f #:min-width 0 #:padding-x 0 #:radius 8
                (column #:grow 1 #:gap (hash-ref opts '#:gap) #:padding (hash-ref opts '#:padding) #:align (hash-ref opts '#:align) children))
          (pass column #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 8)
                #:gap (hash-ref opts '#:gap) #:padding (hash-ref opts '#:padding) #:align (hash-ref opts '#:align) children)))))
