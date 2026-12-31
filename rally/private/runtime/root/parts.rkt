#lang racket/base
;; What part of a page an element is (drawing/page-structure.rkt; docs/DESIGN.md §9 "Printing", rally #766), by what it tells assistive technology.
;; An element whose painter draws many things, as a list and a text view do, marks those itself, inside the part that it is here, if it is one.
;;
;;   (draw-as-part! g el thunk)    thunk draws el and all that is in it
;;   (draw-words! g el ops thunk)  thunk draws ops, el's own drawing: a paragraph, where it has words that nothing said a part of
(require (submod "../../drawing/gfx.rkt" recording) "../../drawing/page-structure.rkt" "../../tree/element.rkt" "../../tree/semantics.rkt"
         (only-in "../../base/words.rkt" word) (only-in "../../mechanisms/accessibility.rkt" element-semantics))
(provide draw-as-part! draw-words!)

(define (draw-as-part! g el thunk)
  (define s (element-semantics el))
  (define name (let ([n (semantics-name s)]) (and n (not (string=? n "")) n)))
  (define (draw kind #:alt [alt #f] #:leaf? [leaf? #t]) (in-item g el (lambda () (draw-marked! g el kind thunk #:alt alt #:leaf? leaf?))))
  (define states (semantics-states s))
  (case (semantics-role s)
    [(label) (if name (draw (kind-of-text el)) (thunk))]
    [(button toggle-button combo-box) (draw 'P)]
    [(checkbox switch radio-button) (draw 'P #:alt (word (if (memq 'checked states) 'is-on 'is-off) (or name "")))]
    [(image) (if name (draw 'Figure #:alt name) (thunk))]
    [(slider progress) (define v (semantics-value s)) (if (or name v) (draw 'Figure #:alt (format "~a ~a" (or name "") (or v ""))) (thunk))]
    [(list tree list-box) (draw (if (and (eq? (element-type-name (element-type el)) 'list-view) (property el 'columns)) 'Table 'L) #:leaf? #f)]
    [(grid) (draw 'Table #:leaf? #f)]
    [else (thunk)]))
(define (draw-words! g el ops thunk)
  (define now (marking-now (gfx-marking g)))
  (if (and (bare-text? ops) (or (not now) (eq? (part-kind now) 'L)))
      (in-item g el (lambda () (draw-marked! g (cons el 'words) 'P thunk #:leaf? #t)))
      (thunk)))

;; What stands in a list is an item of it.
(define (in-item g el draw)
  (define now (marking-now (gfx-marking g)))
  (if (and now (eq? (part-kind now) 'L))
      (draw-marked! g (cons el 'item) 'LI (lambda () (draw-marked! g 'body 'LBody draw)))
      (draw)))

;; A text in one of the theme's sizes for titles is a heading.
(define (kind-of-text el)
  (case (property el 'style-class) [(display title) 'H1] [(subtitle) 'H2] [else 'P]))
