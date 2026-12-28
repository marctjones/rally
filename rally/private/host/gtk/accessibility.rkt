#lang racket/base
;; Accessibility (layer 3, Linux only): AccessKit's AT-SPI adapter, one per window.
(require "ffi.rkt" "../native/backend.rkt" "../native/accesskit.rkt" "loop.rkt" "gwin.rkt")
(provide attach-accessibility forget-bridge! bridge-events pump-bridges! bridge-of)

(define bridges '())   ; (list gw evt pump! ak)
(define (attach-accessibility gw start!)
  (cond
    [(eq? (accesskit-available?) #t)
     (define-values (adapter evt pump! a)
       (make-accesskit-adapter (lambda (id action arg) (post! (host-accessibility-action gw id action arg)))
                               #:on-asked start!   ; pump! calls it, on the driver's thread
                               #:window-name (lambda () (gtk_window_get_title (gwin-window gw)))))
     (set! bridges (cons (list gw evt pump! a) bridges))
     (accesskit-set-window-focused! a #t)
     adapter]
    [else (log-info "rally gtk: no accessibility bridge: ~a" (accesskit-available?)) #f]))
(define (forget-bridge! gw)
  (let ([a (bridge-of gw)]) (when a (accesskit-close! a)))
  (set! bridges (filter (lambda (b) (not (eq? (car b) gw))) bridges)))
(define (bridge-events) (map cadr bridges))
(define (pump-bridges!) (for ([b (in-list bridges)]) ((caddr b))))
(define (bridge-of gw) (for/first ([b (in-list bridges)] #:when (eq? (car b) gw)) (cadddr b)))
