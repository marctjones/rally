#lang racket/base
;; IMM32's composition, as Rally's (layer 3, no FFI, so its tests run on every OS). An input
;; method's composition string comes with a cursor position and one attribute byte per UTF-16
;; unit; Rally's host-text 'compose wants the text and its selected part (the clause being
;; converted) in characters.
;;
;;   (composition-selection text cursor attrs) -> (values start length)
;;       text: the composition; cursor: GCS_CURSORPOS, in UTF-16 units (or negative: none);
;;       attrs: GCS_COMPATTR's bytes, one per UTF-16 unit, or #f. The selected part is the run
;;       of target clauses (ATTR_TARGET_CONVERTED 1, ATTR_TARGET_NOTCONVERTED 3); with none, an
;;       empty selection at the cursor (or the end).
;;   (utf-16-index->char-index text units)
(require racket/contract/base)
(provide
 (contract-out
  [composition-selection (-> string? exact-integer? (or/c #f bytes?)
                             (values exact-nonnegative-integer? exact-nonnegative-integer?))]
  [utf-16-index->char-index (-> string? exact-nonnegative-integer? exact-nonnegative-integer?)]))

(define (char-units c) (if (> (char->integer c) #xFFFF) 2 1))
(define (utf-16-index->char-index s u)
  (let loop ([k 0] [at 0])
    (if (or (>= k (string-length s)) (>= at u)) k (loop (add1 k) (+ at (char-units (string-ref s k)))))))

(define (target? a) (or (= a 1) (= a 3)))

(define (composition-selection text cursor attrs)
  (define first (and attrs (for/first ([a (in-bytes attrs)] [i (in-naturals)] #:when (target? a)) i)))
  (cond
    [first
     (define end (or (for/first ([a (in-bytes attrs)] [i (in-naturals)] #:when (and (> i first) (not (target? a)))) i)
                     (bytes-length attrs)))
     (define s (utf-16-index->char-index text first))
     (values s (- (utf-16-index->char-index text end) s))]
    [(negative? cursor) (values (string-length text) 0)]
    [else (values (utf-16-index->char-index text cursor) 0)]))

(module+ test
  (require rackunit)
  ;; にほんご, the second clause (ほん) being converted
  (let-values ([(s l) (composition-selection "にほんご" 4 (bytes 0 1 1 0))]) (check-equal? (list s l) '(1 2)))
  ;; no target: the caret
  (let-values ([(s l) (composition-selection "にほ" 2 (bytes 0 0))]) (check-equal? (list s l) '(2 0)))
  (let-values ([(s l) (composition-selection "ab" -1 #f)]) (check-equal? (list s l) '(2 0)))
  ;; a character outside the BMP is two units
  (let-values ([(s l) (composition-selection "\U1F600x" 3 #f)]) (check-equal? (list s l) '(2 0)))
  (let-values ([(s l) (composition-selection "\U1F600xy" 0 (bytes 0 0 3 0))]) (check-equal? (list s l) '(1 1))))
