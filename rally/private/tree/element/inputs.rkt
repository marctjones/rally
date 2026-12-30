#lang racket/base
;; What an element is made from, as a value, and an element brought up to date with a new one (docs/DESIGN.md §6, "Skipping unchanged subtrees"; rally #146).
(require racket/list "../property.rkt" "../signal.rkt" "../constructor.rkt" "../owner.rkt"
         "type.rkt" "node.rkt" "reading.rkt" "attached.rkt" "writing.rkt" "children.rkt")
(provide (struct-out inputs) make-inputs checked-inputs inputs-type-now inputs-with-key same-inputs? element-inputs inputs->element
         update-element! update-arguments!)

;; ---- inputs: rebuilding without redoing ----------------------------------------------------------
;;
;; What an element is made from, as a value: its type, its key, its arguments (property name -> value
;; or signal) and its children (inputs, or elements already made). Code that runs a view again gives
;; the new inputs to the element made from the old ones. The type's property table says which
;; arguments changed; only those are set, and an element and subtree whose inputs are the same are
;; not touched at all (docs/DESIGN.md §6, "Skipping unchanged subtrees"; rally #146).
;; owner: whose code made it, or #f for the program's. The element is that owner's too, whoever shows it and whenever it is made.
(struct inputs (type key arguments children owner))

;; (inputs type #:prop value ... child ...): takes what type's constructor takes, and checks as much,
;; but makes nothing. A child is inputs or an element, #f is dropped and a list taken apart.
(define make-inputs
  (make-keyword-procedure
   (lambda (kws vals c . args)
     (unless (element-type? c) (raise-argument-error 'inputs "element-type?" c))
     (define content (element-type-content c))
     (define (child? v) (or (inputs? v) (element? v)))
     (define content? (and content (pair? args) (car args) (not (child? (car args)))))
     (define kids (filter values (flatten (if content? (cdr args) args))))
     (define-values (key given)
       (for/fold ([key #f] [given (if content? (hasheq content (car args)) (hasheq))])
                 ([k (in-list kws)] [v (in-list vals)])
         (define name (string->symbol (keyword->string k)))
         (if (eq? name 'key) (values v given) (values key (hash-set given name v)))))
     (checked-inputs c key given kids))))
;; The same from a hash of the arguments, by property name.
(define (checked-inputs c key given kids)
  (for ([k (in-list kids)] #:unless (or (inputs? k) (element? k)))
    (raise-argument-error (element-type-name c) "(or/c inputs? element?)" k))
  (for ([(name v) (in-hash given)])
    (unless (type-property c name) (raise-arguments-error (element-type-name c) (format "no property ~a" name)))
    (check-argument (element-type-name c) (type-property c name) v))
  (define twice (check-duplicates (filter values (map child-key kids))))
  (when twice (raise-arguments-error (element-type-name c) "two children have one key" "key" twice))
  (inputs c key given kids (current-owner)))

;; The same inputs under another key: a keyed view's items name their elements.
(define (inputs-type-now i) (latest (inputs-type i)))
(define (inputs-with-key i key) (struct-copy inputs i [key key]))

(define (child-key k) (if (inputs? k) (inputs-key k) (element-key k)))

;; Whether b asks for what a did, for the same owner. An argument the table marks #:incomparable never is the same.
(define (same-inputs? a b)
  (and (eq? (inputs-type-now a) (inputs-type-now b))
       (eq? (inputs-owner a) (inputs-owner b))
       (equal? (inputs-key a) (inputs-key b))
       (same-arguments? (inputs-type-now a) (inputs-arguments a) (inputs-arguments b))
       (let loop ([as (inputs-children a)] [bs (inputs-children b)])
         (cond [(null? as) (null? bs)]
               [(null? bs) #f]
               [else (and (same-child? (car as) (car bs)) (loop (cdr as) (cdr bs)))]))))
(define (same-child? a b)
  (if (and (inputs? a) (inputs? b)) (same-inputs? a b) (eq? a b)))
(define (same-arguments? c as bs)
  (and (= (hash-count as) (hash-count bs))
       (for/and ([(name v) (in-hash as)])
         (define new (hash-ref bs name none))
         (and (not (eq? new none)) (property-same? (type-property c name) v new)))))

;; The inputs el was last given, or #f for an element its constructor made.
(define (element-inputs el) (element-datum el 'inputs #f))

(define (inputs->element i [within #f])
  (run-as (inputs-owner i) (lambda () (inputs->owned-element i within))))
(define (inputs->owned-element i within)
  (define el (make-element (inputs-type-now i) #:key (inputs-key i)))
  (for ([(name v) (in-hash (inputs-arguments i))])
    (if (signal? v) (bind-property! el name v) (set-local! el name v)))
  (for ([k (in-list (inputs-children i))])
    (append-child! el (cond [(inputs? k) (inputs->element k within)] [else (release! k within) k])))
  (hash-set! (element-data el) 'inputs i)
  el)

;; The element for i, given the one made from earlier inputs: el itself, with what changed set, when
;; its type, key and owner are i's; else a new one, for the caller to put in el's place. An element among the
;; children may stand elsewhere in the new inputs than in the old: it moves. within: the element whose
;; update this is part of.
(define (update-element! el i [within el])
  (define old (element-inputs el))
  (cond
    [(not (and old (eq? (inputs-type-now old) (inputs-type-now i)) (equal? (inputs-key old) (inputs-key i))
               (eq? (inputs-owner old) (inputs-owner i)))) (inputs->element i within)]
    [(same-inputs? old i) el]
    [else
     (update-arguments! el (inputs-arguments old) (inputs-arguments i))
     (update-children! el (inputs-children i) within)
     (hash-set! (element-data el) 'inputs i)
     el]))

;; old and new: hashes from a property's name to the value or signal given for it. Sets on el what
;; differs. For a control its own procedure made, whose element has no inputs of its own.
(define (update-arguments! el old new)
  (for ([name (in-hash-keys old)] #:unless (hash-has-key? new name) #:when (type-property (type-of el) name))
    (unbind! el name)
    (clear-property! el name))
  (for ([(name v) (in-hash new)])
    (define p (the-property el name))
    (unless (property-same? p (hash-ref old name none) v)
      (unbind! el name)
      (cond [(signal? v) (define before (hash-ref (element-locals el) name none))
                         (bind-property! el name v)
                         (unless (property-same? p before (signal-peek v)) (changed! el p))]
            [(property-spec-comparable? p) (set-property! el name v)]
            [else (set-local! el name v) (changed! el p)]))))
(define (unbind! el name)
  (when (element-binding el name)
    (hash-remove! (hash-ref (element-data el) 'bindings) name)
    (unlink! el name)))
;; k, an element given among inputs, leaves the container it has inside `within`, whose new inputs say
;; where it is now. In any other container it stays, and to put it here is an error.
(define (release! k within)
  (define p (element-parent k))
  (when (and p within (memq within (element-ancestors k))) (remove-child! p k)))

;; A child with a key continues the old child with that key; one without continues the next old child
;; without, in order, when the types agree.
(define (update-children! el new within)
  (define old (element-children el))
  (define by-key (for/hash ([c (in-list old)] #:when (element-key c)) (values (element-key c) c)))
  (define kids
    (for/fold ([acc '()] [unkeyed (filter (lambda (c) (not (element-key c))) old)] #:result (reverse acc))
              ([k (in-list new)])
      (define key (child-key k))
      (define was (if key (hash-ref by-key key #f) (and (pair? unkeyed) (car unkeyed))))
      (values (cons (cond [(element? k) (unless (eq? (element-parent k) el) (release! k within)) k]
                          [was (update-element! was k within)]
                          [else (inputs->element k within)])
                    acc)
              (if (or key (null? unkeyed)) unkeyed (cdr unkeyed)))))
  (unless (and (= (length kids) (length old)) (andmap eq? kids old)) (set-children! el kids)))
