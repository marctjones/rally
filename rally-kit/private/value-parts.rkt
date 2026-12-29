#lang racket/base
;; What a Racket value is made of, as rows for a tree (rally #594). Knows nothing of a view; value-view.rkt shows it.
;;
;;   (value-node label v)     a node: the value, and what it is called in the one that it is in
;;   (node-parts n #:fields)  the nodes under it, worked out when they are asked for, so a value that holds itself is no trouble
;;   (node-leaf? n)           whether there are none, without making them
;;   (node-text n) (node-kind n)   the row, and what sort of thing it is: "a list of 3", with its contract when it is known
;;
;; A part's key is the way to it from the top, so what is open stays open when the value is looked at again.
;; More parts than `most-parts` come in ranges, so a row is never one of a million. Nothing of the program is run but what its values print with:
;; a promise is not forced, a sequence is not walked, and a struct shows its fields as far as the current inspector controls it.
(require racket/contract/base racket/list racket/string racket/promise racket/set
         (only-in "../../rally/main.rkt" signal? signal-peek) "../words.rkt")
(define fields/c (-> any/c (or/c #f (listof symbol?))))
(provide
 (contract-out
  [struct node ([key list?] [label (or/c #f string?)] [value any/c])]
  [value-node (-> (or/c #f string?) any/c node?)]
  [node-parts (->* (node?) (#:fields fields/c) (listof node?))]
  [node-leaf? (-> node? boolean?)]
  [node-text (-> node? string?)]
  [node-kind (-> node? (or/c #f string?))]
  [fields/c contract?]))

(define most-parts 100)

;; key: the steps from the top, the last first
(struct node (key label value))
(define (value-node label v) (node '() label v))

;; some of the parts of one value, numbered from `from`; ref gives one by its number
(struct span (from to ref))
;; an entry of a hash whose key is worth opening too
(struct entry (key value))

;; ---- what there is under one ------------------------------------------------------------------------

(define (node-parts n #:fields [fields (lambda (_) #f)])
  (define (under label v step) (node (cons step (node-key n)) label v))
  ;; count things in a row
  (define (numbered from to ref)
    (define count (- to from))
    (cond
      [(<= count most-parts) (for/list ([i (in-range from to)]) (under (number->string i) (ref i) i))]
      [else
       (define each (let wider ([each most-parts]) (if (<= (/ count each) most-parts) each (wider (* each most-parts)))))
       (for/list ([a (in-range from to each)])
         (define b (min to (+ a each)))
         (under #f (span a b ref) (list a b)))]))
  (define (all vs) (define v (list->vector vs)) (numbered 0 (vector-length v) (lambda (i) (vector-ref v i))))
  (define v (node-value n))
  ;; what a value has may be behind a contract of the program's that is broken, and then says so
  (with-handlers ([exn:fail? (lambda (e) (list (under (kit-word 'value-fails) (exn-message e) 'fails)))])
    (cond
      [(span? v) (numbered (span-from v) (span-to v) (span-ref v))]
      [(entry? v) (list (under (kit-word 'value-key) (entry-key v) 'key) (under (kit-word 'value-value) (entry-value v) 'value))]
      [(signal? v) (list (under (kit-word 'value-holds) (signal-peek v) 'holds))]
      [(syntax? v)
       (define e (syntax-e v))
       (append (if (syntax-parts? e) (list (under (kit-word 'value-datum) e 'datum)) '())
               (list (under (kit-word 'value-place) (place-of v) 'place)))]
      [(list? v) (all v)]
      [(pair? v) (list (under "car" (car v) 'car) (under "cdr" (cdr v) 'cdr))]
      [(mpair? v) (list (under "mcar" (mcar v) 'car) (under "mcdr" (mcdr v) 'cdr))]
      [(vector? v) (numbered 0 (vector-length v) (lambda (i) (vector-ref v i)))]
      [(box? v) (list (under (kit-word 'value-holds) (unbox v) 'holds))]
      [(weak-box? v) (list (under (kit-word 'value-holds) (weak-box-value v) 'holds))]
      [(and (promise? v) (promise-forced? v) (not (promise-running? v))) (list (under (kit-word 'value-holds) (force v) 'holds))]
      [(hash? v)
       ;; in the order of what they print as, for as many as a person reads. An entry's step is its key when that is plain
       (define keys (let ([ks (hash-keys v)]) (if (<= (length ks) most-parts) (sort ks string<? #:key brief #:cache-keys? #t) ks)))
       (define (part k i) (define x (hash-ref v k (lambda () (kit-word 'value-gone))))
         (if (simple? k) (under (brief k) x (list 'key k)) (under #f (entry k x) i)))
       (if (<= (length keys) most-parts)
           (for/list ([k (in-list keys)] [i (in-naturals)]) (part k i))
           (let ([ks (list->vector keys)])
             (numbered 0 (vector-length ks) (lambda (i) (define k (vector-ref ks i)) (entry k (hash-ref v k (lambda () (kit-word 'value-gone))))))))]
      [(set? v) (all (set->list v))]
      [(exn? v)
       (append (list (under (kit-word 'value-message) (exn-message v) 'message)
                     (under (kit-word 'value-calls) (calls-of v) 'calls))
               (struct-parts v under fields #:from 2))]
      [(struct? v) (struct-parts v under fields)]
      [else '()])))

(define (syntax-parts? e) (or (pair? e) (vector? e) (box? e) (hash? e) (prefab-struct-key e)))
(define (place-of stx)
  (cond [(syntax-source stx) (format "~a:~a:~a" (syntax-source stx) (or (syntax-line stx) "?") (or (syntax-column stx) "?"))] [else (kit-word 'value-nowhere)]))
(define (calls-of e)
  (for/list ([c (in-list (continuation-mark-set->context (exn-continuation-marks e)))] [_ 100])
    (define at (cdr c))
    (string-append (if (car c) (symbol->string (car c)) "…") (if at (format "  ~a:~a" (srcloc-source at) (srcloc-line at)) ""))))

;; The fields that the inspector shows; what it hides is one row, however many they are
(define hidden (string->uninterned-symbol "hidden"))
(define (struct-parts v under fields #:from [from 0])
  (define slots (cdr (vector->list (struct->vector v hidden))))
  (define names (or (fields v) '()))
  (define named? (= (length names) (length slots)))
  (for/list ([s (in-list slots)] [i (in-naturals)] #:when (>= i from))
    (if (eq? s hidden)
        (under (kit-word 'value-hidden) hidden i)
        (under (if named? (symbol->string (list-ref names i)) (kit-word 'value-field (number->string (add1 i)))) s i))))

(define (node-leaf? n)
  (define v (node-value n))
  (cond [(or (span? v) (entry? v) (signal? v) (syntax? v) (box? v) (weak-box? v) (mpair? v) (exn? v)) #f]
        [(pair? v) #f]
        [(vector? v) (zero? (vector-length v))]
        [(hash? v) (hash-empty? v)]
        [(promise? v) (not (and (promise-forced? v) (not (promise-running? v))))]
        [(set? v) (set-empty? v)]
        [(eq? v hidden) #t]
        [(struct? v) (= 1 (vector-length (struct->vector v)))]
        [else #t]))

;; ---- how one is said --------------------------------------------------------------------------------

(define longest 200)
;; On one line. What it prints with is the program's, and may raise
(define (brief v)
  (define text
    (with-handlers ([exn:fail? (lambda (_) (kit-word 'value-unprintable))])
      (parameterize ([error-print-width longest] [print-unreadable #t]) (format "~.v" v))))
  (string-replace text "\n" " "))
(define (simple? v) (or (symbol? v) (string? v) (number? v) (keyword? v) (char? v) (boolean? v) (null? v)))

(define (node-text n)
  (define v (node-value n))
  (define said
    (cond [(span? v) (kit-word 'value-range (number->string (span-from v)) (number->string (sub1 (span-to v))))]
          [(entry? v) (string-append (brief (entry-key v)) " → " (brief (entry-value v)))]
          [(eq? v hidden) ""]
          [(signal? v) (kit-word 'value-signal (brief (signal-peek v)))]
          [else (brief v)]))
  (cond [(not (node-label n)) said] [(string=? said "") (node-label n)] [else (string-append (node-label n) ": " said)]))

(define (node-kind n)
  (define v (node-value n))
  (define (count word n) (kit-word word (number->string n)))
  (define sort-of
    (cond
      [(or (span? v) (entry? v) (eq? v hidden)) #f]
      [(null? v) #f]
      [(list? v) (count 'value-list (length v))]
      [(vector? v) (count (if (immutable? v) 'value-vector 'value-mutable-vector) (vector-length v))]
      [(hash? v) (count (if (immutable? v) 'value-hash 'value-mutable-hash) (hash-count v))]
      [(set? v) (count 'value-set (set-count v))]
      [(and (string? v) (> (string-length v) 40)) (count 'value-string (string-length v))]
      [(procedure? v) (kit-word 'value-procedure (arity-text (procedure-arity v)))]
      [else #f]))
  (define c (with-handlers ([exn:fail? (lambda (_) #f)]) (value-contract v)))
  (define said (and c (kit-word 'value-contract (brief-name (contract-name c)))))
  (cond [(and sort-of said) (string-append sort-of ", " said)] [else (or said sort-of)]))
(define (brief-name name) (string-replace (parameterize ([error-print-width longest]) (format "~.s" name)) "\n" " "))
(define (arity-text a)
  (define (one a) (if (arity-at-least? a) (format "~a+" (arity-at-least-value a)) (number->string a)))
  (string-join (map one (if (list? a) a (list a))) ", "))
