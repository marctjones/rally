#lang racket/base
;; Time: what is due, and when the host is to say that it is.
(require "../../base/geom.rkt" "../../tree/element.rkt" (only-in "../../tree/invoker.rkt" invoke-callback) "../../mechanisms/tooltip.rkt" "state.rkt" "overlays.rkt" "drag.rkt"
         "fingers.rkt")
(provide root-next-deadline root-tick! root-tooltip)

;; The time, in milliseconds, at which the root wants root-tick! called, or #f.
(define (root-next-deadline r)
  (define p (root-tip-pending r))
  (define drag (let ([ds (filter values (list (let ([d (root-dragging r)]) (and d (dragging-scroll-at d))) (press-due r) (pan-due r)))])
                 (and (pair? ds) (apply min ds))))
  (for/fold ([d (if (and p drag) (min (vector-ref p 3) drag) (or drag (and p (vector-ref p 3))))]) ([w (in-hash-values (root-wakes r))]) (if d (min d (car w)) (car w))))
(define (root-tick! r now)
  (for ([(el w) (in-hash (root-wakes r))] #:when (>= now (car w)))
    (set-root-wakes! r (hash-remove (root-wakes r) el))
    (when (eq? (element-root-of el) r) (invoke-callback #:kind 'timer #:name 'element-wake! #:element el (cdr w) now)))
  (drag-scroll! r now)
  (long-presses! r now)
  (run-pan! r now)
  (define p (root-tip-pending r))
  (when (and p (>= now (vector-ref p 3)))
    (set-root-tip-pending! r #f)
    (define owner (vector-ref p 0))
    (when (element-root-of? r owner)
      (define tip (make-tooltip (property owner 'tooltip) (element-theme owner)))
      (set-root-tip! r (cons owner tip))
      ;; below the pointer, clear of the cursor
      (root-open-overlay! r tip #:anchor (rect (vector-ref p 1) (+ (vector-ref p 2) 20) 0 0)
                          #:placement 'pointer #:kind 'tooltip #:from owner
                          #:on-dismiss (lambda () (set-root-tip! r #f))))))
(define (root-tooltip r) (let ([t (root-tip r)]) (and t (cdr t))))
