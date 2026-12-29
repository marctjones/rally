#lang racket/base
;; A design that is chosen from and not worked (rally #657): elements/design-view.rkt, told by the list of controls what has room for another.
(require "../base/contract.rkt" "../elements/design-view.rkt" (only-in "../tree/element.rkt" element?) "../paint-kit/base.rkt" (only-in "control-list.rkt" control-of control-children))
(provide (rename-out [design design-view])
         (contract-out
          [design-view? (-> any/c boolean?)]
          [element-part (-> element? (or/c #f srcloc?))]
          [struct design-part ([part any/c])]
          [struct design-place ([in any/c] [before any/c])]))

(define (room el) (let ([c (control-of el)]) (if c (control-children c) 0)))
(define-control design design-view-type '() #:without '(room)
  (lambda (_opts pass child) (pass design-view #:room room child)))
