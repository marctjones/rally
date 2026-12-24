#lang racket/base
;; A range of numbers a person steps through (layer 0; pure): from lo to hi by step, or any number between them when
;; step is #f. What a slider shows is always one of these.
;;
;;   (range-snap 0 10 3 8)       9: the nearest value that is there; the last is 9, not 10
;;   (range-snap 0 1 0.1 0.31)   0.3: steps are counted as the decimals they are written as, so no 0.30000000000000004
;;   (range-step 0 100 5 20 1)   25, and with 'page in place of 1, a tenth of the range or a step, whichever is more
(require racket/contract/base racket/math)
(define step/c (or/c #f (and/c rational? positive?)))
(provide
 (contract-out
  [decimal (-> rational? (and/c rational? exact?))]
  [range-snap (-> rational? rational? step/c rational? rational?)]
  [range-top (-> rational? rational? step/c rational?)]
  [range-step (-> rational? rational? step/c rational? (or/c exact-integer? 'page 'page-back) rational?)]
  [range-fraction (-> rational? rational? rational? (real-in 0 1))]
  [range-at (-> rational? rational? step/c rational? rational?)]))

;; A number as the decimal it is written as: 0.1 is a tenth.
(define (decimal x) (if (exact? x) x (string->number (number->string x) 10 'read 'decimal-as-exact)))
(define (like x . others) (if (andmap exact? others) x (real->double-flonum x)))

;; The last value: hi, or the last step before it.
(define (range-top lo hi step)
  (cond [(<= hi lo) lo]
        [step (define-values (l s) (values (decimal lo) (decimal step)))
              (like (+ l (* s (floor (/ (- (decimal hi) l) s)))) lo hi step)]
        [else hi]))
(define (range-snap lo hi step v)
  (define top (range-top lo hi step))
  (cond [(<= v lo) lo] [(>= v top) top]
        [step (define-values (l s) (values (decimal lo) (decimal step)))
              (like (+ l (* s (exact-round (/ (- (decimal v) l) s)))) lo hi step)]
        [else v]))

;; n steps on from v. With no step, one is a hundredth of the range.
(define (range-step lo hi step v n)
  (define span (max 0 (- hi lo)))
  (define one (or step (/ span 100)))
  (define by (case n [(page) (max one (/ span 10))] [(page-back) (- (max one (/ span 10)))] [else (* n one)]))
  (range-snap lo hi step (+ v by)))

;; How far along v is, from 0 to 1, and the value a fraction of the way along.
(define (range-fraction lo hi v) (if (<= hi lo) 0 (max 0 (min 1 (/ (- v lo) (- hi lo))))))
(define (range-at lo hi step f) (range-snap lo hi step (+ lo (* f (- hi lo)))))

(module+ test
  (require rackunit)
  (check-equal? (range-snap 0 10 3 8) 9)
  (check-equal? (range-snap 0 10 3 100) 9 "the last step, not the end")
  (check-equal? (range-snap 0 1 0.1 0.31) 0.3)
  (check-equal? (range-top 0 0.3 0.1) 0.3)
  (check-equal? (range-snap 5 5 1 9) 5 "an empty range")
  (check-equal? (range-snap 0 1 #f 0.123) 0.123)
  (check-equal? (range-step 0 100 5 20 1) 25)
  (check-equal? (range-step 0 100 5 20 'page) 30)
  (check-equal? (range-step 0 100 5 20 'page-back) 10)
  (check-equal? (range-step 0 100 5 100 1) 100)
  (for* ([k (in-range 11)]) (check-equal? (range-snap 0 1 0.1 (range-at 0 1 0.1 (/ k 10))) (range-at 0 1 0.1 (/ k 10)) "snapping again changes nothing")))
