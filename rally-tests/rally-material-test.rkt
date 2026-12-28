#lang racket/base
;; material.rkt: when glass is shown and when its fallback is, as a table; and what a theme makes of a material.
(require rackunit (except-in "../rally/private/drawing/material.rkt" material) (only-in (submod "../rally/private/drawing/material.rkt" checked) material) "../rally/private/drawing/effect.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/drawing/color.rkt")

(define own (material (list (tint-filter 'surface 0.7) (blur-filter 24)) #:fallback 'surface))
(define of-system (material 'sidebar #:fallback 'surface))
(for ([row (in-list
            ;; material   plain? system     blurs? slow?   shown
            (list (list own #f '()        #t #f 'glass)
                  (list own #t '()        #t #f 'plain)
                  (list own #f '()        #f #f 'plain)
                  (list own #f '()        #t #t 'plain)
                  (list of-system #f '(sidebar) #f #t 'system)
                  (list of-system #f '(menu)    #t #f 'plain)
                  (list of-system #t '(sidebar) #t #f 'plain)))])
  (define-values (m plain? system blurs? slow? shown) (apply values row))
  (check-eq? (material-shown m #:plain? plain? #:system system #:blurs? blurs? #:slow? slow?) shown (format "~s" row)))

(test-case "a theme gives a painter the fallback, and the root the glass with its colours"
  (check-equal? (theme-value default-theme own) (theme-color default-theme 'surface))
  (define-values (sigma saturation colour) (material-glass (theme-material default-theme own)))
  (check-equal? (list sigma saturation) '(24 1))
  (check-equal? (tint-filter-color colour) (theme-color default-theme 'surface))
  (check-false (theme-material default-theme 'surface)))
(test-case "each kind of filter once, and only those that glass has"
  (check-exn exn:fail:contract? (lambda () (material (list (blur-filter 2) (blur-filter 3)) #:fallback #f)))
  (check-exn exn:fail:contract? (lambda () (material (list (fade-filter 1/2)) #:fallback #f))))
