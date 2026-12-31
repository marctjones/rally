#lang racket/base
;; What keeps a window's tree clear of what the system covers of the window: a phone's camera and bars, and its keyboard. The window's ground
;; reaches under them, since the root paints it.
(require "../../../base/contract.rkt" "../../../base/geom.rkt" "../../../tree/signal.rkt" "../../../tree/property.rkt" "../../../tree/element.rkt"
         "../../../mechanisms/layout.rkt" "../backend.rkt")
(provide clear-of)

;; metrics: a signal of a host-metrics, or of #f before there is a window
(define (clear-of metrics tree) (clearing #:metrics metrics tree))

;; -> left top right bottom. The keyboard covers the system's bar at the bottom too.
(define (covered el)
  (define m (property el 'metrics))
  (cond [m (define safe (host-metrics-safe m))
           (values (insets-left safe) (insets-top safe) (insets-right safe) (max (insets-bottom safe) (host-metrics-keyboard m)))]
        [else (values 0 0 0 0)]))
(define (only-child el) (car (element-children el)))

(define-element clearing
  #:properties (properties [metrics #f measure #:contract (or/c #f host-metrics?)])
  #:intrinsic (lambda (el)
                (define-values (left top right bottom) (covered el))
                (define s (intrinsic-size (only-child el)))
                (size (+ left right (size-w s)) (+ top bottom (size-h s))))
  #:min-content (lambda (el)
                  (define-values (left _top right _bottom) (covered el))
                  (define w (min-content-width (only-child el)))
                  (and w (+ left right w)))
  #:layout (lambda (el c)
             (define-values (left top right bottom) (covered el))
             (define s (layout-child! (only-child el) (constraints-deflate c (+ left right) (+ top bottom))))
             (place-child! (only-child el) left top)
             (constraints-clamp c (size (+ left right (size-w s)) (+ top bottom (size-h s)))))
  #:role 'group)
