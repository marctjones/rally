#lang racket/base
;; The number field (layer 4; rally #212): a text field that takes a number in a range, and a stepper beside it: Qt's and
;; GTK's spin box. Up and Down step it, Page Up and Page Down by ten steps, and a button of the stepper for as long as it is held.
;;
;;   (number-field 80 #:min 1 #:max 65535 #:on-change (lambda (n) ...))
;;   (number-field 0.5 #:min 0 #:max 1 #:step 0.05 #:decimals 2)
;;
;; It takes every keyword of a text field, and #:on-change gets numbers in the range, never a text. With #:decimals 0, as it
;; is at first, they are exact whole numbers; with more, inexact ones of at most so many decimals. What is typed is
;; checked as any field's is (elements/text-field.rkt), and stepping puts a new text in as if it were typed, so
;; undo takes it back.
;;
;; Its value may be #f, which shows no text: nothing has been typed yet. It is no number, so #:on-change never gets it.
;;
;; A number is written and read as the person's system writes one (rally #348): 2,5 in Germany, and 2.5 is refused there.
(require (only-in "../base/site.rkt" placed) "../base/contract.rkt" racket/list "../tree/element.rkt" (only-in "../base/range.rkt" decimal) "../mechanisms/layout.rkt" "../runtime/element-services.rkt" "../tree/signal.rkt" "../elements/text-field.rkt" (only-in "../base/platform-lib.rkt" format-number parse-number) (only-in "../base/words.rkt" word)
         "../elements/stepper.rkt" "../paint-kit/base.rkt")
(provide number-field
         (contract-out [number-field? (-> any/c boolean?)]
                       [number-field-text-field (-> number-field? text-field?)]
                       [number->text (->* (rational?) (exact-nonnegative-integer?) string?)]
                       [text->number (->* (string?) (exact-nonnegative-integer?) (or/c rational? invalid?))]
                       [step-number (->* (rational? exact-integer?) (#:step (and/c rational? positive?) #:min real? #:max real?
                                                                     #:decimals exact-nonnegative-integer?)
                                         rational?)]))

;; A number's text and back. The zeros a number does not need are left off, so 2.5 is "2.5" with two decimals too, and
;; there are no group separators, which would move under the caret as a person types.
(define (number->text n [decimals 0])
  (define x (to-decimals (decimal n) decimals))
  (define needed (for/first ([k (in-inclusive-range 0 decimals)] #:when (integer? (* x (expt 10 k)))) k))
  (format-number x #:decimals (min needed 100) #:grouping? #f))
;; Zeros at the end do not count: with one decimal, 2.50 is 2.5.
(define (text->number s [decimals 0])
  (define n (parse-number s))
  (cond [(not n) (invalid (word (if (zero? decimals) 'not-whole 'not-a-number)))]
        [(= n (to-decimals n decimals)) (rounded n decimals)]
        [(zero? decimals) (invalid (word 'not-whole))]
        [(= decimals 1) (invalid (word 'one-decimal))]
        [else (invalid (word 'too-many-decimals decimals))]))

(define (to-decimals n decimals)
  (define p (expt 10 decimals))
  (/ (round (* n p)) p))
(define (rounded n decimals)
  (define r (to-decimals n decimals))
  (if (zero? decimals) r (exact->inexact r)))

;; n and so many steps, kept in the range.
(define (step-number n by #:step [step 1] #:min [low -inf.0] #:max [high +inf.0] #:decimals [decimals 0])
  (define to (+ (decimal n) (* by (decimal step))))
  (define kept (cond [(and (rational? low) (< to (decimal low))) (decimal low)]
                     [(and (rational? high) (> to (decimal high))) (decimal high)]
                     [else to]))
  (rounded kept decimals))

;; Where stepping starts in an empty field
(define (nearest-zero low high) (cond [(> low 0) low] [(< high 0) high] [else 0]))

;; The ends of the range are written with the decimals they have, whatever the field takes.
(define (range-problem n low high)
  (define (say name . ns) (apply word name (for/list ([n (in-list ns)]) (number->text n 15))))
  (cond [(<= low n high) #f]
        [(and (rational? low) (rational? high)) (say 'from-to low high)]
        [(rational? low) (say 'at-least low)]
        [else (say 'at-most high)]))

(define-control number-field text-field-type #:wraps? #t
  (properties [min -inf.0 #:contract real?] [max +inf.0 #:contract real?] [step 1 #:contract (and/c rational? positive?)]
              [decimals 0 #:contract exact-nonnegative-integer?]
              [validate #f #:contract (or/c #f (takes/c (-> rational? (or/c #f string?))))])
  (lambda (opts pass place value)
    ;; each may be a signal
    (define (now k)
      (define v (hash-ref opts k))
      (if (signal? v) (signal-peek v) v))
    (define low+high (list (hash-ref opts '#:min) (hash-ref opts '#:max)))
    (define range (if (ormap signal? low+high)
                      (apply signal-map cons (for/list ([v (in-list low+high)]) (if (signal? v) v (signal v))))
                      (apply cons low+high)))
    (unless (<= (now '#:min) (now '#:max))
      (placed (raise-arguments-error 'number-field "#:min is over #:max" "min" (now '#:min) "max" (now '#:max))))
    (define (step! by)
      (text-field-enter-value! field (step-number (or (text-field-value field) (nearest-zero (now '#:min) (now '#:max))) by #:step (now '#:step) #:decimals (now '#:decimals)
                                                  #:min (now '#:min) #:max (now '#:max))))
    (define buttons
      (stepper #:on-step (lambda (by)
                           (define r (element-root-of field))
                           (when r (root-focus! r field))
                           (step! by))))
    (define field
      (pass text-field value #:role 'spin-button #:grow 1 #:range range #:on-step step!
            #:format (lambda (n) (if n (number->text n (now '#:decimals)) ""))
            #:parse (lambda (s) (text->number s (now '#:decimals)))
            #:validate (lambda (n)
                         (define validate (now '#:validate))
                         (or (range-problem n (now '#:min) (now '#:max)) (and validate (validate n))))))
    ;; a button with nowhere to go is grey
    (define (sync!)
      (define n (text-field-value field))
      (define r (property field 'range))
      (set-property! buttons 'up? (or (not n) (< n (cdr r))))
      (set-property! buttons 'down? (or (not n) (> n (car r)))))
    (watch-properties! field '(value range) sync!)
    (sync!)
    (define el (place row field buttons))
    (hash-set! (element-data el) 'number-field field)
    el))
(define (number-field? v) (and (element? v) (element-datum v 'number-field #f) #t))
(define (number-field-text-field el) (element-datum el 'number-field #f))
