#lang racket/base
;; (menu-button items make)   the button (make open! open?) gives, whose press opens a menu of (items) below it: a toolbar's and a
;;     dock's. open?: a signal, whether the menu is open, for assistive technology. The menu is the root's (runtime/menu-service.rkt)
(require "../base/contract.rkt" "../tree/element.rkt" "../tree/signal.rkt" "../runtime/element-services.rkt" "../runtime/menu-service.rkt")
(provide (contract-out [menu-button (-> (-> list?) (-> (-> any) signal? element?) element?)]))

(define (menu-button items make)
  (define (open!)
    (define r (element-root-of b))
    (when r
      (define m ((menu-service-make (root-menus r)) (items) #:on-close (lambda () (signal-set! open? #f))))
      (signal-set! open? #t)
      (root-open-overlay! r m #:anchor (element-shown-bounds b) #:placement 'below #:focus m #:from b
                          #:on-dismiss (lambda () (signal-set! open? #f)))))
  (define open? (signal #f))
  (define b (make open! open?))
  b)
