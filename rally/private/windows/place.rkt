#lang racket/base
;; Where something is asked (layer 11): a window, a root, or an element, which stands for the window it is in.
(require "../base/contract.rkt" (only-in "../tree/element.rkt" element?) (only-in "../runtime/root.rkt" root?)
         (only-in "../runtime/element-services.rkt" element-root-of) (only-in "window.rkt" window? window-root))
(define place/c (or/c window? root? element?))
(provide place/c (contract-out [root-of (-> symbol? place/c root?)]))
(define (root-of who p)
  (cond [(window? p) (window-root p)]
        [(root? p) p]
        [(element-root-of p)]
        [else (raise-arguments-error who "the element is in no window" "element" p)]))
