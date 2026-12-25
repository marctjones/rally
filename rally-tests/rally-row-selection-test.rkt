#lang racket/base
;; Which rows are chosen, as a value and without a list (rally #466).
(require rackunit racket/set "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/row-selection.rkt")

(define source (list-source '(a b c d - e f) #:enabled? (lambda (x) (not (eq? x 'd))) #:separator? (lambda (x) (eq? x '-))))
(define rows (source-rows source (hash)))
(define nothing (row-selection #f (set) #f #f))
(define (go s i how) (selection-go s source rows i how))
(define (said s) (list (row-selection-current s) (row-selection-keys s) (row-selection-anchor s)))

(test-case "a row alone, one more, one fewer, and a range from the anchor"
  (define one (go nothing 1 'only))
  (check-equal? (said one) (list 'b (set 'b) 'b))
  (define two (go one 2 'toggle))
  (check-equal? (said two) (list 'c (set 'b 'c) 'c))
  (check-equal? (said (go two 1 'toggle)) (list 'b (set 'c) 'b))
  (define range (go two 6 'to))
  (check-equal? (said range) (list 'f (set 'c 'e 'f) 'c) "what can't be chosen is not in a range")
  (check-equal? (said (go range 0 'to)) (list 'a (set 'a 'b 'c) 'c) "the anchor stays")
  (check-equal? (said one) (list 'b (set 'b) 'b) "a value: what was is as it was"))

(test-case "a row that can't be chosen changes nothing"
  (define one (go nothing 1 'only))
  (for* ([i '(3 4 7 -1)] [how '(only toggle to keep)]) (check-eq? (go one i how) one)))

(test-case "a range with no anchor is from the current row, and with neither it is the row"
  (check-equal? (said (go (row-selection 'b (set) #f #f) 2 'to)) (list 'c (set 'b 'c) 'b))
  (check-equal? (said (go (row-selection 'b (set) 'gone #f) 2 'to)) (list 'c (set 'b 'c) 'b))
  (check-equal? (said (go nothing 2 'to)) (list 'c (set 'c) 'c)))

(test-case "with 'keep only the current row moves; all of them; and where they are"
  (check-equal? (said (go (go nothing 1 'only) 2 'keep)) (list 'c (set 'b) 'b))
  (define all (selection-all nothing source rows))
  (check-equal? (said all) (list #f (set 'a 'b 'c 'e 'f) #f))
  (check-equal? (selection-indices all rows #t) '(0 1 2 5 6))
  (check-equal? (selection-indices (go nothing 2 'only) rows #f) '(2))
  (check-equal? (selection-indices (row-selection 'gone (set 'gone) #f #f) rows #t) '()))

(test-case "a range that grows and shrinks is what it would be made anew"
  (define source (list-source (build-list 40 values)))
  (define rows (source-rows source (hash)))
  (for/fold ([s (selection-go nothing source rows 20 'only)]) ([i '(21 30 25 19 3 39 0 20 22)])
    (define next (selection-go s source rows i 'to))
    (check-equal? (row-selection-keys next) (for/set ([j (in-range (min i 20) (add1 (max i 20)))]) j))
    next)
  (void))
