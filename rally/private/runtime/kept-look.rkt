#lang racket/base
;; An element's look, kept from the last time it was asked for (paint-kit/base.rkt's element-look).
(require "../base/contract.rkt" "../tree/element.rkt" "../drawing/theme.rkt")
(provide (contract-out
          ;; make is only said to be a procedure: a contract for one would wrap it at each call, many times a frame
          [kept-look (-> element? (or/c #f symbol?) theme? (or/c #f hash?) (or/c #f hash?) procedure? any)]
          [looks-made (-> exact-nonnegative-integer?)]))

;; The look made last for el or its part, or (make) when what it is made from is another: the theme t, the element's type,
;; its own values and style, and a part's rules, the application's s and the theme's th. Each is immutable and kept by its
;; owner, so the same one has the same content, and an element laid out and painted has its look made once (rally #257).
(struct kept (theme type locals style s th answer))
(define made 0)
(define (looks-made) made)               ; so far, for a test to count
(define (kept-look el part t s th make)
  (define table (hash-ref! (element-data el) 'looks make-hasheq))
  (define k (hash-ref table part #f))
  (cond
    [(and k (eq? (kept-theme k) t) (eq? (kept-type k) (element-type el)) (eq? (kept-locals k) (element-locals el))
          (eq? (kept-style k) (element-style-map el)) (eq? (kept-s k) s) (eq? (kept-th k) th))
     (kept-answer k)]
    [else
     (set! made (add1 made))
     (define look (make))
     (hash-set! table part (kept t (element-type el) (element-locals el) (element-style-map el) s th look))
     look]))
