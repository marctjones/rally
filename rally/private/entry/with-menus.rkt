#lang racket/base
;; A root and a headless host as `rally/element` and `rally/test` give them: with Rally's menus, as a window's root has them
;; (runtime/menu-service.rkt). Arguments and defaults are runtime/root.rkt's and host/headless.rkt's.
(require "../base/contract.rkt" (only-in "../tree/element.rkt" element?) (only-in "../drawing/theme.rkt" theme/c) (only-in "../controls/menu.rkt" menus)
         (prefix-in bare: (only-in "../runtime/root.rkt" make-root)) (only-in "../runtime/root.rkt" root? root-set-menus!)
         (prefix-in bare: (only-in "../host/headless.rkt" make-headless)) (only-in "../host/headless.rkt" headless? headless-root))
(define size/c (and/c real? (not/c negative?)))
(define scale/c (and/c real? positive?))
(provide
 (contract-out
  [make-root (->* (element?) (#:width size/c #:height size/c #:scale scale/c #:theme (or/c #f theme/c) #:request-frame (-> any)
                              #:clock (or/c #f (-> real?)))
                  root?)]
  [make-headless (->* (element?) (#:width size/c #:height size/c #:scale scale/c #:theme (or/c #f theme/c) #:clock (or/c #f (-> real?)))
                      headless?)]))

(define (make-root el #:width [w 400] #:height [h 300] #:scale [scale 1] #:theme [theme #f] #:request-frame [request void]
                   #:clock [clock current-inexact-milliseconds])
  (define r (bare:make-root el #:width w #:height h #:scale scale #:theme theme #:request-frame request #:clock clock))
  (root-set-menus! r menus)
  r)
(define (make-headless el #:width [w 400] #:height [h 300] #:scale [scale 1] #:theme [theme #f] #:clock [clock #f])
  (define hl (bare:make-headless el #:width w #:height h #:scale scale #:theme theme #:clock clock))
  (root-set-menus! (headless-root hl) menus)
  hl)
