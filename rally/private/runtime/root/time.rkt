#lang racket/base
;; Time: what is due, and when the host is to say that it is.
(require "../../tree/element.rkt" (only-in "../../tree/invoker.rkt" invoke-callback) "state.rkt" "overlays.rkt" "drag.rkt"
         "fingers.rkt")
(provide root-next-deadline root-tick! root-tooltip)

;; The time, in milliseconds, at which the root wants root-tick! called, or #f.
(define (root-next-deadline r)
  (define p (root-tip-pending r))
  (define drag (let ([ds (filter values (list (let ([d (root-dragging r)]) (and d (dragging-scroll-at d))) (press-due r) (pan-due r)))])
                 (and (pair? ds) (apply min ds))))
  (for/fold ([d (if (and p drag) (min (tip-wait-due p) drag) (or drag (and p (tip-wait-due p))))]) ([w (in-hash-values (root-wakes r))]) (if d (min d (car w)) (car w))))
(define (root-tick! r now)
  (for ([(el w) (in-hash (root-wakes r))] #:when (>= now (car w)))
    (set-root-wakes! r (hash-remove (root-wakes r) el))
    (when (eq? (element-root-of el) r) (invoke-callback #:kind 'timer #:name 'element-wake! #:element el (cdr w) now)))
  (drag-scroll! r now)
  (long-presses! r now)
  (run-pan! r now)
  (define p (root-tip-pending r))
  (when (and p (>= now (tip-wait-due p)))
    (set-root-tip-pending! r #f)
    (define owner (tip-wait-owner p))
    (when (still-in r owner) (show-tip! r owner (tip-wait-text p) (tip-wait-anchor p) (tip-wait-placement p)))))
(define (root-tooltip r) (let ([t (root-tip r)]) (and t (cdr t))))
