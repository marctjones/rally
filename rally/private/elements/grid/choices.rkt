#lang racket/base
;; A cell that takes one of some texts (#:choices, rally #678): editing it opens them as a menu under the cell.
(require "../../base/geom.rkt" "../../tree/element.rkt" (only-in "../../tree/action.rkt" action) "../../runtime/element-services.rkt"
         (only-in "../../runtime/menu-service.rkt" menu-service-make) "state.rkt" "table.rkt" "geometry.rkt")
(provide open-choices!)

;; take!: what the person chose -> any. #t when the menu opened
(define (open-choices! el r c texts take!)
  (define root (element-root-of el))
  (define at (cell-rect el r c))
  (and root at
       (let ([now (grid-view-edit-text-at el r c)] [b (element-absolute-bounds el)])
         (define menu
           ((menu-service-make (root-menus root))
            (for/list ([t (in-list texts)] [i (in-naturals)])
              (action (string->symbol (format "choice-~a" i)) t #:checked? (string=? t now) #:run (lambda () (take! t))))))
         (root-open-overlay! root menu #:anchor (rect-translate at (+ (rect-x b) (view-x el)) (rect-y b)) #:focus menu #:from el)
         #t)))
