#lang racket/base
;; A heading's menu (rally #107).
;; A right press on a heading, or the Menu key or Shift-F10 while a column is selected whole, opens what #:column-menu gives
;; for the column. Elsewhere, and where that is #f, the grid's own #:context-menu does as for any element.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" "../../runtime/element-services.rkt" "../../mechanisms/input.rkt"
         "../../mechanisms/grid-source.rkt" (only-in "../../runtime/menu-service.rkt" menu-service-make) "table.rkt" "geometry.rkt" "selection.rkt")
(provide heading-menu! open-column-menu!)

(define (heading-menu! el e)
  (define x (view-x-of el e)) (define y (event-y e))
  (define s (grid-view-selection el))
  (define-values (what r c) (hit el x y))
  (cond
    [(not (property el 'column-menu)) #f]
    ;; from the keyboard the place is under the element (root.rkt)
    [(>= y (full-h el))
     (define on (and s (grid-selection-column s)))
     (and on (whole-columns? el on) (open-column-menu! el on))]
    [(and (eq? what 'column-heading) (not (on-bar? el x y))) (open-column-menu! el c (rect (event-x e) y 0 0))]
    [else #f]))
;; at: where, in the grid's coordinates; else under the heading.
(define (open-column-menu! el c [at #f])
  (define r (element-root-of el))
  (define given (and r (perform #:default #f #:element el #:name 'column-menu (property el 'column-menu) c)))
  (define m (if (pair? given) ((menu-service-make (root-menus r)) given) (and (element? given) given)))
  (define b (element-absolute-bounds el))
  (define left (max (gutter-w el) (min (view-w el) (column-left el c))))
  (and m
       (begin
         (root-open-overlay! r m #:anchor (rect-translate (or at (rect (+ (view-x el) left) (heading-h el) 0 0)) (rect-x b) (rect-y b))
                             #:placement 'pointer #:focus m #:from el)
         #t)))
