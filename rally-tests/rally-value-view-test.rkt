#lang racket/base
;; A Racket value as a tree (rally-kit/value-view.rkt, rally #594).
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/contract racket/list racket/promise racket/set
         "../rally/main.rkt" "../rally/test.rkt" "../rally-kit/value-view.rkt" "../rally-kit/private/value-parts.rkt")

(define (parts v #:fields [fields (lambda (_) #f)]) (node-parts (value-node #f v) #:fields fields))
(define (texts v) (map node-text (parts v)))

(test-case "each sort of value says what is in it"
  (check-equal? (texts '(1 "a")) '("0: 1" "1: \"a\""))
  (check-equal? (texts '(1 . 2)) '("car: 1" "cdr: 2"))
  (check-equal? (texts #(x)) '("0: 'x"))
  (check-equal? (texts (hash 'b 2 'a 1)) '("'a: 1" "'b: 2"))
  (check-equal? (texts (hash '(1) 2)) '("'(1) → 2"))
  (check-equal? (map node-text (node-parts (first (parts (hash '(1) 2))))) '("key: '(1)" "value: 2"))
  (check-equal? (texts (box 3)) '("holds: 3"))
  (check-equal? (texts (signal 4)) '("holds: 4"))
  (check-equal? (texts (set 'x)) '("0: 'x"))
  (check-regexp-match #rx"^datum: '[(]#<syntax.* a> #<syntax.* b>[)]$" (first (texts #'(a b))))
  (check-regexp-match #rx"written at: .*value-view-test.rkt:" (last (texts #'(a b))))
  (check-equal? (length (texts #'x)) 1))

(struct point (x y) #:transparent)
(struct secret (x))
(test-case "a struct shows its fields as far as the inspector's power goes, by their names when somebody knows them"
  (check-equal? (texts (point 1 2)) '("field 1: 1" "field 2: 2"))
  (check-equal? (map node-text (parts (point 1 2) #:fields (lambda (v) (and (point? v) '(x y))))) '("x: 1" "y: 2"))
  (check-true (node-leaf? (value-node #f (secret 1))))
  (define here (current-inspector))
  (define made (parameterize ([current-inspector (make-inspector here)]) (struct inner (x)) (inner 5)))
  (check-equal? (texts made) '("field 1: 5")))

(test-case "nothing is run: a promise is not forced, and a value that raises as it prints says so"
  (define ran? #f)
  (define p (delay (set! ran? #t) 1))
  (check-true (node-leaf? (value-node #f p)))
  (check-false ran?)
  (force p)
  (check-equal? (texts p) '("holds: 1"))
  (struct bad () #:property prop:custom-write (lambda (v o m) (error "no")))
  (check-equal? (node-text (value-node #f (bad))) "cannot be printed")
  (check-regexp-match #rx"Cannot be read" (first (texts (contract (vectorof string? #:flat? #f) (vector 1) 'a 'b)))))

(test-case "many parts come in ranges, at every size"
  (define v (build-vector 25000 values))
  (define ranges (parts v))
  (check-equal? (length ranges) 3)
  (check-equal? (node-text (last ranges)) "20000 to 24999")
  (define inner (node-parts (last ranges)))
  (check-equal? (node-text (last inner)) "24900 to 24999")
  (check-equal? (node-text (last (node-parts (last inner)))) "24999: 24999")
  (check-equal? (length (parts (for/hash ([i 1000]) (values i i)))) 10))

(test-case "a contract is named where it is known"
  (define/contract (twice n) (-> integer? integer?) (* 2 n))
  (check-equal? (node-kind (value-node #f twice)) "takes 1, contract (-> integer? integer?)")
  (check-equal? (node-kind (value-node #f '(1 2))) "list of 2"))

(test-case "an exception shows its message, its calls and its own fields"
  (define e (with-handlers ([values values]) (car 1)))
  (check-regexp-match #rx"^message: \"car: contract" (first (texts e)))
  (check-equal? (length (parts e)) 2))

(test-case "a value that holds itself opens as far as a person goes, and what is open stays open when a signal gives another"
  (define v (vector 1 #f))
  (vector-set! v 1 v)
  (define s (signal v #:equal? eq?))
  (define el (value-view s #:name "It" #:height 300))
  (define hl (make-headless el #:width 500 #:height 300))
  (headless-frame! hl)
  (define (rows) (length (find-all hl #:role 'tree-item)))
  (check-equal? (rows) 1)
  (headless-key! hl 'tab)
  (headless-key! hl 'home) (headless-key! hl 'right) (headless-frame! hl)
  (check-equal? (rows) 3)
  (headless-key! hl 'end) (headless-key! hl 'right) (headless-frame! hl)
  (check-equal? (rows) 5)
  (signal-set! s (vector 7 (vector 8 9)))
  (headless-frame! hl)
  (check-equal? (rows) 5)
  (check-not-false (find hl #:name "1: 9")))
