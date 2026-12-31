#lang racket/base
;; The program's things in a tree, read from its accessibility nodes: ../shown-objects.rkt has what is said of them, and object-at.rkt
;; which one is at a point.
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/accessibility.rkt")
(provide (struct-out shown-object) written-object? gather own-node object-focused)

;; bounds: in the window's coordinates
(struct shown-object (value name bounds) #:transparent)

;; A name in a text that can be edited: a press or a key without Command, Control or Alt is for the text (rally #698)
(struct written-object shown-object ())
(define (of-node n accepts?)
  (define v (accessibility-node-presents n))
  (define make (if (assq 'written (accessibility-node-extras n)) written-object shown-object))
  (and v (accepts? v) (make v (or (accessibility-node-name n) "") (accessibility-node-bounds n))))
(define (gather nodes accepts?)
  (define found '())
  (let walk ([ns nodes])
    (for ([n (in-list ns)] #:unless (accessibility-node-out-of-view? n))
      (define s (of-node n accepts?))
      (when s (set! found (cons s found)))
      (walk (accessibility-node-children n))))
  (reverse found))
;; An element's node with its rows, and without its children
(define (own-node el) (parameterize ([all-objects? #t]) (node-of el #:below (lambda (_) '()))))

;; The one that the keyboard is on in el, which has the focus: the selected row or cell, or el's own
(define (object-focused el accepts?)
  (define n (own-node el))
  (or (let find ([kids (accessibility-node-children n)])
        (for/or ([k (in-list kids)])
          (or (and (memq 'selected (accessibility-node-states k)) (of-node k accepts?)) (find (accessibility-node-children k)))))
      (of-node n accepts?)))
