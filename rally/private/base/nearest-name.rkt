#lang racket/base
;; The name that a misspelt one was probably meant to be (layer 0): for an option while a module compiles, and for a role or a colour that
;; a program gives.
;;
;;   (nearest-name name names)       the one of names, symbols, that name may be a slip for, or #f
;;   (did-you-mean name names)       "; did you mean X?" for the end of a message, or ""
(require racket/string)
(provide nearest-name did-you-mean)

(define (did-you-mean name names)
  (define meant (nearest-name name names))
  (if meant (format "; did you mean '~a?" meant) ""))

;; At most a third of the letters differ, or one of the two ends as the other does, click for on-click, or it goes on after a whole name:
;; progress-indicator for progress.
(define (nearest-name name names)
  (define s (symbol->string name))
  (define-values (best distance)
    (for/fold ([best #f] [least +inf.0]) ([n (in-list names)])
      (define d (edit-distance s (symbol->string n)))
      (if (< d least) (values n d) (values best least))))
  (cond [(<= distance (max 1 (quotient (string-length s) 3))) best]
        [else (or (for/first ([n (in-list names)] #:when (ends-alike? s (symbol->string n))) n)
                  (for/first ([n (in-list names)] #:when (string-prefix? s (format "~a-" n))) n))]))
(define (ends-alike? a b)
  (define (after-dash? long short)
    (define at (- (string-length long) (string-length short)))
    (and (positive? at) (char=? #\- (string-ref long (sub1 at))) (string=? short (substring long at))))
  (or (after-dash? a b) (after-dash? b a)))

;; How many letters to add, take out, change or swap with the next to make a into b.
(define (edit-distance a b)
  (define columns (add1 (string-length b)))
  (define-values (last _before)
    (for/fold ([above (build-vector columns values)] [above2 #f]) ([ca (in-string a)] [i (in-naturals 1)])
      (define row (make-vector columns i))
      (for ([cb (in-string b)] [j (in-naturals 1)])
        (define changed (+ (vector-ref above (sub1 j)) (if (char=? ca cb) 0 1)))
        (define swapped
          (if (and above2 (> j 1) (char=? ca (string-ref b (- j 2))) (char=? cb (string-ref a (- i 2))))
              (add1 (vector-ref above2 (- j 2)))
              changed))
        (vector-set! row j (min changed swapped (add1 (vector-ref above j)) (add1 (vector-ref row (sub1 j))))))
      (values row above)))
  (vector-ref last (sub1 columns)))

(module+ test
  (require rackunit)
  (define names '(action enabled? on-click width min-width))
  (for ([given '(acton on-clik widht click enabled colour)] [meant '(action on-click width on-click enabled? #f)])
    (check-equal? (nearest-name given names) meant))
  (check-equal? (nearest-name 'progress-indicator '(slider progress)) 'progress)
  (check-equal? (did-you-mean 'colour names) ""))
