#lang racket/base
;; What the system lays behind a window's content (layer 1; docs/DESIGN.md §6 "Paints, shadows and opacity" and §9; rally
;; #262): a host service (service.rkt) for a host that blurs what is behind the window, as a material by name asks
;; (material.rkt). The root leaves those pixels of the frame clear, and tells the host where they are.
;;
;;   (backdrop-service names show!)
;;       names: the materials the system has, some of material.rkt's system-materials
;;       (show! window backdrops)   these are behind window, by the backend's handle of it, and no others any more; asked
;;                                  only when they changed
;;       A backdrop is material.rkt's; one with popup? is behind a popup of the backend's that holds its rect
;;   (memory-backdrops #:names names) -> a service that keeps what it is told, and (window -> its backdrops): for tests
(require racket/contract/base "service.rkt" (only-in "../drawing/material.rkt" system-materials backdrop?))
(define name/c (apply or/c system-materials))
(provide
 (contract-out
  [struct backdrop-service ([names (listof name/c)] [show! (-> any/c (listof backdrop?) any)])]
  [memory-backdrops (->* () (#:names (listof name/c)) (values backdrop-service? (-> any/c (listof backdrop?))))]))

(struct backdrop-service (names show!) #:property prop:host-service #t)

(define (memory-backdrops #:names [names system-materials])
  (define shown (make-weak-hasheq))
  (values (backdrop-service names (lambda (window bs) (hash-set! shown window bs)))
          (lambda (window) (hash-ref shown window '()))))
