#lang racket/base
;; Which of the program's things is at a point of the window.
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "objects.rkt" "route.rkt")
(provide object-at)

;; (cons shown-object element) for the innermost one at a point of the window that accepts? takes, with the element that shows it; or #f
(define (object-at r x y accepts?)
  ;; a label takes no press, but one that shows a thing counts here
  (let up ([el (root-find r x y (lambda (el lx ly) (or (property el 'presents) (property el 'objects) (claims? el lx ly))))])
    (and el
         (let ([here (filter (lambda (s) (rect-contains? (shown-object-bounds s) x y)) (gather (list (own-node el)) accepts?))])
           (if (pair? here) (cons (last here) el) (up (element-parent el)))))))
