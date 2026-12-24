#lang racket/base
;; What a constructor's options are called, while a module compiles (layer 0, for syntax alone; rally #346), so that a misspelt one is an
;; error there and not when its line runs.
;;
;;   (known-options variable names)       what a list of properties, or an element type, is bound to: the variable, whose
;;                                        names, a list of symbols, are known
;;   (known-constructor variable names)   what a constructor is bound to. Applied, its literal keywords are checked, and it is a call
;;                                        of the variable; anywhere else it is the variable
;;   (known-names id)                     the names of what id is bound to, or #f: they are not known
;;   (nearest-name name names)            the one that name may be a slip for, or #f
(require (for-template racket/base))
(provide known-options known-constructor known-names nearest-name)

(struct known (variable its)
  #:property prop:procedure
  (lambda (self stx)
    (define variable (known-variable self))
    (cond
      [(identifier? stx) variable]
      ;; the caller's own application, so that what it means there holds
      [else
       (when (constructor? self) (check-keywords! stx (known-its self)))
       (datum->syntax stx (cons variable (cdr (syntax-e stx))) stx stx)])))
(struct constructor known ())
(define known-options known)
(define known-constructor constructor)
(define (known-names id)
  (define v (syntax-local-value id (lambda () #f)))
  (and (known? v) (known-its v)))

(define (check-keywords! stx names)
  (define name (car (syntax-e stx)))
  (let loop ([rest (cdr (syntax-e stx))])
    (define parts (if (syntax? rest) (syntax-e rest) rest))
    (when (pair? parts)
      (define k (syntax-e (car parts)))
      (when (keyword? k)
        (define given (string->symbol (keyword->string k)))
        (unless (or (eq? given 'key) (memq given names))
          (define meant (nearest-name given (cons 'key names)))
          (raise-syntax-error (syntax-e name)
                              (if meant (format "no option ~s; did you mean #:~a?" k meant) (format "no option ~s" k))
                              stx (car parts))))
      (loop (cdr parts)))))

;; At most a third of the letters differ, or one of the two ends as the other does: click for on-click.
(define (nearest-name name names)
  (define s (symbol->string name))
  (define-values (best distance)
    (for/fold ([best #f] [least +inf.0]) ([n (in-list names)])
      (define d (edit-distance s (symbol->string n)))
      (if (< d least) (values n d) (values best least))))
  (cond [(<= distance (max 1 (quotient (string-length s) 3))) best]
        [else (for/first ([n (in-list names)] #:when (ends-alike? s (symbol->string n))) n)]))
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
    (check-equal? (nearest-name given names) meant)))
