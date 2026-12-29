#lang racket/base
;; An outline as a value (layer 0; docs/DESIGN.md §6 "Drawing values"), for fill-path!. Immutable, and equal to another
;; with the same steps. Pure.
;;
;;   (path '((move 6 3) (line 12 6) (line 6 9) (close)))
;;       (move x y)                     starts a part of the outline here
;;       (line x y)                     a straight line to here
;;       (curve x1 y1 x2 y2 x y)        a cubic curve to x, y, drawn towards the two points before it
;;       (close)                        a line back to where the part started
;;       #:rule 'evenodd                what is inside: with 'nonzero what the outline goes round, a hole being a part that goes the other
;;                                      way; with 'evenodd what a line from outside crosses the outline an odd number of times to reach
;;   (path-steps p)  (path-rule p)      the steps it was made of, and its rule
;;   (path-scale p sx sy)               p, each x and y so many times as large
;;
;; Its predicate is drawing-path?, for racket/base's path? is a file's.
(require "../base/contract.rkt" racket/match)
(define (step? v)
  (match v
    [(list (or 'move 'line) (? rational?) (? rational?)) #t]
    [(list 'curve (? rational?) (? rational?) (? rational?) (? rational?) (? rational?) (? rational?)) #t]
    ['(close) #t]
    [_ #f]))
;; each part of an outline starts with a move
(define (starts-with-moves? steps)
  (for/fold ([open? #f] [ok? #t] #:result ok?) ([s (in-list steps)])
    (case (car s) [(move) (values #t ok?)] [(close) (values #f (and ok? open?))] [else (values open? (and ok? open?))])))
(define steps/c
  (flat-named-contract '(listof (or/c (move x y) (line x y) (curve x1 y1 x2 y2 x y) (close)))
                       (lambda (v) (and (list? v) (andmap step? v) (starts-with-moves? v)))))
(define rule/c (or/c 'nonzero 'evenodd))
(provide
 (contract-out
  [path (->* (steps/c) (#:rule rule/c) drawing-path?)]
  [drawing-path? (-> any/c boolean?)]
  [path-steps (-> drawing-path? steps/c)]
  [path-rule (-> drawing-path? rule/c)]
  [path-scale (-> drawing-path? rational? rational? drawing-path?)]))

(struct drawing-path (steps rule) #:transparent #:constructor-name make-path #:omit-define-syntaxes #:reflection-name 'path)
(define (path steps #:rule [rule 'nonzero]) (make-path steps rule))
(define path-steps drawing-path-steps)
(define path-rule drawing-path-rule)
(define (path-scale p sx sy)
  (make-path
        (for/list ([s (in-list (path-steps p))])
          (cons (car s) (let loop ([ns (cdr s)]) (if (null? ns) '() (list* (* sx (car ns)) (* sy (cadr ns)) (loop (cddr ns)))))))
        (path-rule p)))
