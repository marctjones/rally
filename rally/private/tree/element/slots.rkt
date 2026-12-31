#lang racket/base
;; What an element was given, kept by its properties' numbers (type.rkt; docs/DESIGN.md §4, rally #797).
;;
;; Most elements are given two or three of the fifty or more properties their type has, and a layout reads some fifteen of each
;; child, nearly all of them not given. So an element keeps no place for a property it was not given: two fixnums say which it was
;; given, a bit for each number, and one small vector holds those values in the order of their numbers. A read of one not given is one
;; test of a bit; of one given, a count of the bits below it. The vector is never changed, only replaced, so what read it keeps a
;; whole one, and `eq?` on it says that nothing was given or taken since.
;;
;;   (slot-ref el i)        what el was given for the property numbered i, or `none`
;;   (slot-set! el i v)     gives it; (slot-clear! el i) takes it back
;;   (slot-index el name)   the number of the property called name in el's type, or #f. With a quoted name it costs no search:
;;                          a constant for a property that every element has, and else two vector reads
;;   (slots-retyped! el type)   el's type changes to one whose numbers may differ
;;   (slot-values el)       what el was given: a list of (cons name value), in the order of the numbers
(require racket/fixnum racket/unsafe/ops (for-syntax racket/base "../../base/option-names.rkt") "../property.rkt" "type.rkt" "node.rkt" "base.rkt")
(provide slot-ref slot-set! slot-clear! slot-index slot-values own-value-at slots-retyped!)

;; The bit of number i within its word; numbers below word-slots are in the first word.
(define-syntax-rule (bit-of i) (unsafe-fxlshift 1 i))

;; el's value at i within word `set`, whose values begin at `before` in the vector; a macro, so that a constant i folds.
(define-syntax-rule (word-ref el set i before)
  (let ([s set] [b (bit-of i)])
    (if (unsafe-fx= 0 (unsafe-fxand s b))
        none
        (unsafe-vector-ref (element-own el) (unsafe-fx+ before (fxpopcount (unsafe-fxand s (unsafe-fx- b 1))))))))
;; (own-value-at el i): slot-ref's body in place. i must be a number of el's type: nothing checks it.
(define-syntax-rule (own-value-at el-expr i-expr)
  (let ([el el-expr] [i i-expr])
    (if (unsafe-fx< i word-slots)
        (word-ref el (element-set0 el) i 0)
        (word-ref el (element-set1 el) (unsafe-fx- i word-slots) (fxpopcount (element-set0 el))))))

(define (check-index who el i)
  (unless (and (fixnum? i) (fx<= 0 i) (fx< i (element-type-slot-count (element-type el))))
    (raise-arguments-error who "the element's type has no property of this number" "number" i
                           "type" (element-type-name (element-type el)))))
(define (slot-ref el i)
  (check-index 'slot-ref el i)
  (own-value-at el i))

;; Where the value of number i is, or would go, in el's vector, and whether el has it.
(define (place el i)
  (define first? (fx< i word-slots))
  (define set (if first? (element-set0 el) (element-set1 el)))
  (define b (bit-of (if first? i (fx- i word-slots))))
  (values (fx+ (if first? 0 (fxpopcount (element-set0 el))) (fxpopcount (fxand set (fx- b 1))))
          (not (fx= 0 (fxand set b)))
          first? b))
(define (slot-set! el i v)
  (check-index 'slot-set! el i)
  (define-values (at has? first? b) (place el i))
  (define old (element-own el))
  (define n (vector-length old))
  (define new (make-vector (if has? n (fx+ n 1)) v))
  (vector-copy! new 0 old 0 at)
  (vector-copy! new (fx+ at 1) old (if has? (fx+ at 1) at) n)
  (set-element-own! el new)
  (unless has?
    (if first? (set-element-set0! el (fxior (element-set0 el) b)) (set-element-set1! el (fxior (element-set1 el) b)))))
(define (slot-clear! el i)
  (check-index 'slot-clear! el i)
  (define-values (at has? first? b) (place el i))
  (when has?
    (define old (element-own el))
    (define n (vector-length old))
    (define new (make-vector (fx- n 1) #f))
    (vector-copy! new 0 old 0 at)
    (vector-copy! new at old (fx+ at 1) n)
    (if first? (set-element-set0! el (fxand (element-set0 el) (fxnot b))) (set-element-set1! el (fxand (element-set1 el) (fxnot b))))
    (set-element-own! el new)))

(define (slot-values el)
  (define specs (element-type-specs (element-type el)))
  (for*/list ([i (in-range (vector-length specs))] [v (in-value (own-value-at el i))] #:unless (eq? v none))
    (cons (property-spec-name (vector-ref specs i)) v)))

;; el's type is now `new`, whose properties may have other numbers: what el was given goes by name to the new numbers, and what
;; `new` has no property for is dropped (a reload, marks.rkt's refresh-type!). Call it before the element's type is set.
(define (slots-retyped! el new)
  (define given (slot-values el))
  (set-element-set0! el 0) (set-element-set1! el 0) (set-element-own! el (vector->immutable-vector (vector)))
  (set-element-type! el new)
  (for ([g (in-list given)])
    (define i (type-index-of-name new (car g)))
    (when i (slot-set! el i (cdr g)))))

;; ---- a property's number by its name -------------------------------------------------------------------------------------
(define (index-by-name el name) (type-index-of-name (element-type el) name))
(begin-for-syntax
  (define base-names (known-names #'base-properties))
  (define (base-index name)
    (for/first ([n (in-list base-names)] [i (in-naturals)] #:when (eq? n name)) i)))
(define-syntax (slot-index stx)
  (syntax-case stx (quote)
    [(_ el (quote name))
     (identifier? #'name)
     (cond
       [(base-index (syntax-e #'name)) => (lambda (i) #`(begin el #,i))]
       [else
        ;; the name's number, asked once, when the module that reads starts
        (with-syntax ([nn (syntax-local-lift-expression #'(property-name-number 'name))])
          #'(let ([i (type-slot-index (element-type el) nn)]) (and (unsafe-fx>= i 0) i)))])]
    [(_ el name) #'(index-by-name el name)]
    [id (identifier? #'id) #'index-by-name]))
