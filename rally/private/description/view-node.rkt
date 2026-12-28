#lang racket/base
;; What is kept of an element that a description made (rally #127): the description, the arguments that it became, and what a person changed since,
;; which stays until the description asks for something else.
(require racket/set "../tree/view-values.rkt")
(provide (struct-out node) (struct-out live) node-element nowhere given join reported! awaits-answer? asks item-copy)

;; An element on show: the description it was made from; the arguments its parent added (its place in a
;; form); the arguments the description's properties became; the children's nodes; what lives as
;; long as the element; and the signal of a 'choice's selection.
(struct node (description placed arguments children live selection))
;; The element, which its callbacks reach through this, and per property the values reported that no
;; description has given back yet, oldest first.
;; part: what an editor (view-editor.rkt) or a grid (view-grid.rkt) keeps, else #f.
(struct live ([element #:mutable] reported part))
(define (node-element n) (live-element (node-live n)))

;; ---- reconciling ------------------------------------------------------------------------------------

(define nowhere (hasheq))
(define (given v name [default #f]) (hash-ref (description-properties v) name default))
(define (join . hs) (for*/fold ([all (hasheq)]) ([h (in-list hs)] [(k v) (in-hash h)]) (hash-set all k v)))

;; ---- what a person changed ----------------------------------------------------------------------------------

(define most-reported 200)
(define (reported! self name x)
  (define all (append (hash-ref (live-reported self) name '()) (list x)))
  (hash-set! (live-reported self) name (if (> (length all) most-reported) (cdr all) all)))

;; Whether anything reported in n's view has not come back in a description.
(define (awaits-answer? n)
  (or (for/or ([all (in-hash-values (live-reported (node-live n)))]) (pair? all))
      (ormap awaits-answer? (node-children n))))

;; What v asks of a property a person can change too: the 'same as the last description did; an 'echo
;; of a value reported, which is no request; or to 'set it.
(define (asks was v self name)
  (define x (asked v name))
  (define waiting (member x (hash-ref (live-reported self) name '())))
  (cond [(and was (equal? x (asked (node-description was) name))) 'same]
        [waiting (hash-set! (live-reported self) name (cdr waiting)) 'echo]
        [else (hash-remove! (live-reported self) name) 'set]))
(define unset (string->uninterned-symbol "unset"))
;; What v gives for a property, to compare: the keys of the rows chosen are a set, whatever their order.
(define (asked v name)
  (define x (given v name unset))
  (if (and (eq? name 'selected-keys) (list? x)) (list->set x) x))
(define (item-copy i) (or (item-text i) (item-label i)))
