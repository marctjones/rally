#lang racket/base
;; Where a list of rows of any heights is scrolled to (layer 0; rally #138): pure functions over a procedure that gives
;; a row's height. A place is a row, the first in view, and how much of it is above the view: (values top shift). It is
;; found by walking from the place there was, so only the rows in view, and those passed on the way, are asked their
;; height, however many there are, and what happens to the height of another row moves nothing.
;;
;;   n        how many rows there are
;;   height   row -> its height, more than 0; asked again for the same row, so whoever gives it remembers what is dear
;;   room     the height of the view
;;
;;   (settle top shift n height room)        the place that top and shift ask for: shift may be less than 0 or more than
;;                                           the row's height, and there is no going past either end
;;   (settle-to-show i top shift n height room)   as near to a settled place as shows the whole of row i, or its start
;;                                           where it is taller than the view; one that fills the view already stays
;;   (rows-from top shift n height room)     the rows in view: (list (placed-row i y height) ...), y from the view's top
;;   (whole-rows top n height room)          how many rows fit when top is at the view's top, at least 1: a page
(require racket/contract/base)
(define index/c exact-nonnegative-integer?)
(define height/c (-> index/c (>/c 0)))
(provide
 (contract-out
  [struct placed-row ([index index/c] [y real?] [height (>/c 0)])]
  [settle (-> index/c real? index/c height/c (>=/c 0) (values index/c (>=/c 0)))]
  [settle-to-show (-> index/c index/c (>=/c 0) index/c height/c (>=/c 0) (values index/c (>=/c 0)))]
  [rows-from (-> index/c real? index/c height/c (>=/c 0) (listof placed-row?))]
  [whole-rows (-> index/c index/c height/c (>=/c 0) (and/c index/c positive?))]))

(struct placed-row (index y height) #:transparent)

(define (settle top shift n height room)
  (cond
    [(zero? n) (values 0 0)]
    [(>= top n) (settle (sub1 n) (height (sub1 n)) n height room)]
    [else
     (define-values (t s) (walk top shift n height))
     (define left (room-left t s n height room))
     (if (positive? left) (walk t (- s left) n height) (values t s))]))

;; The row that shift leads to from top, and what is left of shift there: past the start it is the start.
(define (walk top shift n height)
  (cond
    [(negative? shift) (if (zero? top) (values 0 0) (walk (sub1 top) (+ shift (height (sub1 top))) n height))]
    [(zero? shift) (values top shift)]
    [else
     (define h (height top))
     (if (and (>= shift h) (< top (sub1 n))) (walk (add1 top) (- shift h) n height) (values top shift))]))

;; How much of the view the rows leave empty.
(define (room-left top shift n height room)
  (let loop ([i top] [left (+ room shift)])
    (if (or (= i n) (<= left 0)) left (loop (add1 i) (- left (height i))))))

(define (settle-to-show i top shift n height room)
  (define h (height i))
  (cond
    [(or (< i top) (and (= i top) (positive? shift) (< (- h shift) room))) (settle i 0 n height room)]
    [(= i top) (values top shift)]
    [else
     ;; the first place that shows its end; for a row as tall as the view, its start
     (define-values (t s) (walk i (min 0 (- h room)) n height))
     (if (or (> t top) (and (= t top) (> s shift))) (values t s) (values top shift))]))

(define (rows-from top shift n height room)
  (let loop ([i top] [y (- shift)] [acc '()])
    (cond [(or (>= i n) (>= y room)) (reverse acc)]
          [else (define h (height i))
                (loop (add1 i) (+ y h) (if (> (+ y h) 0) (cons (placed-row i y h) acc) acc))])))

(define (whole-rows top n height room)
  (let loop ([i top] [left room] [count 0])
    (define h (and (< i n) (height i)))
    (if (and h (<= h left)) (loop (add1 i) (- left h) (add1 count)) (max 1 count))))

(module+ test
  (require rackunit)
  (define hs #(10 30 20 50 10 40))      ; 160 in all
  (define asked '())
  (define (height i) (set! asked (cons i asked)) (vector-ref hs i))
  (define-syntax-rule (place e) (call-with-values (lambda () e) list))
  (test-case "a place is settled by walking, and holds at both ends"
    (check-equal? (place (settle 0 45 6 height 60)) '(2 5))
    (check-equal? (place (settle 2 -25 6 height 60)) '(1 5))
    (check-equal? (place (settle 2 -100 6 height 60)) '(0 0))
    (check-equal? (place (settle 0 1000 6 height 60)) '(3 40) "the last row ends at the view's end")
    (check-equal? (place (settle 9 0 6 height 60)) '(3 40) "rows that were there have gone")
    (check-equal? (place (settle 1 5 6 height 500)) '(0 0) "all of it fits")
    (check-equal? (place (settle 3 5 0 height 60)) '(0 0)))
  (test-case "a row is shown by as little as that takes"
    (check-equal? (place (settle-to-show 1 0 0 6 height 60)) '(0 0) "in view already")
    (check-equal? (place (settle-to-show 3 0 0 6 height 60)) '(2 10))
    (check-equal? (place (settle-to-show 1 3 40 6 height 60)) '(1 0))
    (check-equal? (place (settle-to-show 3 3 5 6 height 60)) '(3 0))
    (check-equal? (place (settle-to-show 3 0 0 6 height 30)) '(3 0) "taller than the view: its start")
    (check-equal? (place (settle-to-show 3 3 5 6 height 30)) '(3 5) "and one that fills it stays"))
  (test-case "the rows in view, and a page"
    (check-equal? (rows-from 1 5 6 height 60) (list (placed-row 1 -5 30) (placed-row 2 25 20) (placed-row 3 45 50)))
    (check-equal? (list (whole-rows 0 6 height 60) (whole-rows 3 6 height 20) (whole-rows 5 6 height 100)) '(3 1 1)))
  (test-case "only the rows passed are asked"
    (define (far i) (set! asked (cons i asked)) (+ 10 (modulo i 7)))
    (set! asked '())
    (settle-to-show 70000 0 0 100000 far 200)
    (settle 50000 60 100000 far 200)
    (check-true (< (length asked) 60) (format "~a" (length asked)))))
