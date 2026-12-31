#lang racket/base
;; How far an element is scrolled, and what scrolls it (layer 1; docs/DESIGN.md §7): what an element type's #:scrolls gives.
;;
;;   (scrolling x x-max y y-max to! page! reveal!)
;;       x y            how far it is scrolled, in points: 0 at the start, x-max and y-max at the end. x counts from where reading
;;                      starts, which is the right side under direction 'rtl; an estimate where not all has been measured
;;       (to! x y)      scrolls there
;;       (page! way)    scrolls a page 'up, 'down, 'left or 'right
;;       (reveal! r)    scrolls as little as shows r, a rectangle in the element's coordinates, or its start where it is larger than the view
(require "../base/contract.rkt" "../base/geom.rkt")
(provide (contract-out
          [struct scrolling ([x (>=/c 0)] [x-max (>=/c 0)] [y (>=/c 0)] [y-max (>=/c 0)]
                             [to! (-> real? real? any)] [page! (-> (or/c 'up 'down 'left 'right) any)] [reveal! (-> rect? any)])]))
(struct scrolling (x x-max y y-max to! page! reveal!))
