#lang racket/base
;; The program's things in a tree, read from its accessibility nodes: ../shown-objects.rkt has what is said of them.
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/accessibility.rkt" "route.rkt")
(provide (struct-out shown-object) gather object-at object-focused)

;; bounds: in the window's coordinates
(struct shown-object (value name bounds) #:transparent)

(define (of-node n accepts?)
  (define v (accessibility-node-presents n))
  (and v (accepts? v) (shown-object v (or (accessibility-node-name n) "") (accessibility-node-bounds n))))
(define (gather nodes accepts?)
  (define found '())
  (let walk ([ns nodes])
    (for ([n (in-list ns)])
      (define s (of-node n accepts?))
      (when s (set! found (cons s found)))
      (walk (accessibility-node-children n))))
  (reverse found))
;; An element's node with its rows, and without its children
(define (own-node el) (parameterize ([all-objects? #t]) (node-of el #:below (lambda (_) '()))))

;; (cons shown-object element) for the innermost one at a point of the window that accepts? takes, with the element that shows it; or #f
(define (object-at r x y accepts?)
  ;; a label takes no press, but one that shows a thing counts here
  (let up ([el (root-find r x y (lambda (el lx ly) (or (property el 'presents) (property el 'objects) (claims? el lx ly))))])
    (and el
         (let ([here (filter (lambda (s) (rect-contains? (shown-object-bounds s) x y)) (gather (list (own-node el)) accepts?))])
           (if (pair? here) (cons (last here) el) (up (element-parent el)))))))
;; The one that the keyboard is on in el, which has the focus: the selected row or cell, or el's own
(define (object-focused el accepts?)
  (define n (own-node el))
  (or (let find ([kids (accessibility-node-children n)])
        (for/or ([k (in-list kids)])
          (or (and (memq 'selected (accessibility-node-states k)) (of-node k accepts?)) (find (accessibility-node-children k)))))
      (of-node n accepts?)))
