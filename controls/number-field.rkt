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
(require racket/contract/base racket/list "../private/element.rkt" "../layout.rkt" "../root.rkt" "../signal.rkt" "../elements/text-field.rkt"
         "../elements/stepper.rkt" "base.rkt")
(provide number-field
         (contract-out [number-field? (-> any/c boolean?)]
                       [number-field-text-field (-> number-field? text-field?)]
                       [number->text (->* (rational?) (exact-nonnegative-integer?) string?)]
                       [text->number (->* (string?) (exact-nonnegative-integer?) (or/c rational? invalid?))]
                       [step-number (->* (rational? exact-integer?) (#:step (and/c rational? positive?) #:min real? #:max real?
                                                                     #:decimals exact-nonnegative-integer?)
                                         rational?)]))

;; A number's text and back. The zeros a number does not need are left off, so 2.5 is "2.5" with two decimals too.
(define (number->text n [decimals 0])
  (define s (real->decimal-string (decimal n) decimals))
  (regexp-replace (if (zero? decimals) #rx"[.]$" #rx"[.]?0+$") s ""))
(define (text->number s [decimals 0])
  (define t (regexp-replace* #rx"\u2212" (regexp-replace* #px"^\\s+|\\s+$" s "") "-"))
  (define whole? (zero? decimals))
  (cond
    [(regexp-match? #px"^[-+]?\\d+$" t) (rounded (string->number t 10 'read 'decimal-as-exact) decimals)]
    [whole? (invalid "Enter a whole number")]
    [(regexp-match #px"^[-+]?(?:\\d+[.]?(\\d*)|[.](\\d+))$" t)
     => (lambda (m)
          (if (> (string-length (or (cadr m) (caddr m))) decimals)
              (invalid (format "At most ~a decimal~a" decimals (if (= decimals 1) "" "s")))
              (rounded (string->number t 10 'read 'decimal-as-exact) decimals)))]
    [else (invalid "Enter a number")]))

;; A float as the decimal a person reads it as, so that ten steps of 0.1 make 1 and not 0.9999999999999999.
(define (decimal n) (if (exact? n) n (string->number (number->string n) 10 'read 'decimal-as-exact)))
(define (rounded n decimals)
  (define p (expt 10 decimals))
  (define r (/ (round (* n p)) p))
  (if (zero? decimals) r (exact->inexact r)))

;; n and so many steps, kept in the range.
(define (step-number n by #:step [step 1] #:min [low -inf.0] #:max [high +inf.0] #:decimals [decimals 0])
  (define to (+ (decimal n) (* by (decimal step))))
  (define kept (cond [(and (rational? low) (< to (decimal low))) (decimal low)]
                     [(and (rational? high) (> to (decimal high))) (decimal high)]
                     [else to]))
  (rounded kept decimals))

(define (range-problem n low high)
  (cond [(<= low n high) #f]
        [(and (rational? low) (rational? high)) (format "From ~a to ~a" low high)]
        [(rational? low) (format "At least ~a" low)]
        [else (format "At most ~a" high)]))

(define number-field
  (control-procedure 'number-field text-field-type #:wraps? #t
    (properties [min -inf.0 #:contract real?] [max +inf.0 #:contract real?] [step 1 #:contract (and/c rational? positive?)]
                [decimals 0 #:contract exact-nonnegative-integer?]
                [validate #f #:contract (or/c #f (takes/c (-> rational? (or/c #f string?))))])
    (lambda (opts pass place value)
      ;; each may be a signal
      (define (now k)
        (define v (hash-ref opts k))
        (if (signal? v) (signal-ref v) v))
      (define low+high (list (hash-ref opts '#:min) (hash-ref opts '#:max)))
      (define range (if (ormap signal? low+high)
                        (apply signal-map cons (for/list ([v (in-list low+high)]) (if (signal? v) v (signal v))))
                        (apply cons low+high)))
      (unless (<= (now '#:min) (now '#:max))
        (raise-arguments-error 'number-field "#:min is over #:max" "min" (now '#:min) "max" (now '#:max)))
      (define (step! by)
        (text-field-enter-value! field (step-number (text-field-value field) by #:step (now '#:step) #:decimals (now '#:decimals)
                                                    #:min (now '#:min) #:max (now '#:max))))
      (define buttons
        (stepper #:on-step (lambda (by)
                             (define r (element-root-of field))
                             (when r (root-focus! r field))
                             (step! by))))
      (define field
        (pass text-field value #:role 'spin-button #:grow 1 #:range range #:on-step step!
              #:format (lambda (n) (number->text n (now '#:decimals)))
              #:parse (lambda (s) (text->number s (now '#:decimals)))
              #:validate (lambda (n)
                           (define validate (now '#:validate))
                           (or (range-problem n (now '#:min) (now '#:max)) (and validate (validate n))))))
      ;; a button with nowhere to go is grey
      (define (sync!)
        (define n (text-field-value field))
        (define r (property field 'range))
        (set-property! buttons 'up? (< n (cdr r)))
        (set-property! buttons 'down? (> n (car r))))
      (watch-properties! field '(value range) sync!)
      (sync!)
      (define el (place row field buttons))
      (hash-set! (element-data el) 'number-field field)
      el)))
(define (number-field? v) (and (element? v) (element-datum v 'number-field #f) #t))
(define (number-field-text-field el) (element-datum el 'number-field #f))
