#lang racket/base
;; A record declared once (layer 0; rally #595): its struct, what each part may be, and what a person reads of each. A form shows it
;; (controls/record-form.rkt), a dialog asks for one (controls/ask-record.rkt), and a program's request takes one. This module loads
;; nothing that draws, so a script or a server can read the same declaration.
;;
;;   (define-record server
;;     [name    "Name"    (text-value #:validate (lambda (s) (and (string=? s "") "A server has a name")))]
;;     [port    "Port"    (number-value #:min 1 #:max 65535) #:default 80 #:help "80 for most"]
;;     [secure? "Encrypt" (boolean-value)])
;;
;; gives the immutable struct `server`, whose constructor refuses a value that is not right, and `server-record`, the declaration.
;;
;; A kind says what a part may be: text-value, number-value, boolean-value or choice-value. It is data. Its problem is what is wrong
;; with a value, in words for a person, or #f. What a kind starts as, when the part has no default, may be nothing yet: `unset`.
(require "contract.rkt" racket/list "words.rkt" "invalid.rkt" (for-syntax racket/base racket/syntax syntax/parse))
(provide
 define-record unset unset? (struct-out record-part) check-record
 (struct-out value-kind) (struct-out text-kind) (struct-out number-kind) (struct-out boolean-kind) (struct-out choice-kind)
 field-problem field-start must-fill?
 (contract-out
  [text-value (->* () (#:lines exact-positive-integer? #:placeholder string? #:format (-> any/c string?) #:parse (-> string? any/c)
                       #:validate (-> any/c (or/c #f string?)))
                   value-kind?)]
  [number-value (->* () (#:min real? #:max real? #:step (and/c rational? positive?) #:decimals exact-nonnegative-integer?) value-kind?)]
  [boolean-value (-> value-kind?)]
  [choice-value (->* ((non-empty-listof any/c)) (#:label (-> any/c string?)) value-kind?)]
  [record-declaration (-> symbol? (listof record-part?) procedure? (-> any/c boolean?) record-declaration?)]
  [record-declaration? (-> any/c boolean?)]
  [record-declaration-name (-> record-declaration? symbol?)]
  [record-declaration-fields (-> record-declaration? (listof record-part?))]
  [record-declaration-make (-> record-declaration? procedure?)]
  [record-declaration-of? (-> record-declaration? (-> any/c boolean?))]
  [hash->record (-> record-declaration? (hash/c symbol? any/c) any/c)]
  [record->hash (-> record-declaration? any/c (hash/c symbol? any/c))]
  [struct record-problems ([each (listof (cons/c symbol? string?))])]))

(struct value-kind ())
(struct text-kind value-kind (lines placeholder format parse validate))
(struct number-kind value-kind (min max step decimals))
(struct boolean-kind value-kind ())
(struct choice-kind value-kind (options label))
(define (text-value #:lines [lines 1] #:placeholder [placeholder ""] #:format [format #f] #:parse [parse #f] #:validate [validate #f])
  (when (and (> lines 1) (or format parse validate))
    (raise-arguments-error 'text-value "a text of several lines takes no #:format, #:parse or #:validate" "lines" lines))
  (unless (eq? (and format #t) (and parse #t))
    (raise-arguments-error 'text-value "#:format and #:parse go together: one writes the value and the other reads it"))
  (text-kind lines placeholder format parse validate))
(define (number-value #:min [low -inf.0] #:max [high +inf.0] #:step [step 1] #:decimals [decimals 0])
  (unless (<= low high) (raise-arguments-error 'number-value "#:min is over #:max" "min" low "max" high))
  (number-kind low high step decimals))
(define (boolean-value) (boolean-kind))
(define (choice-value options #:label [label (lambda (v) (format "~a" v))]) (choice-kind options label))

;; ---- what is wrong with a value ----------------------------------------------------------------------

(define-values (unset unset?)
  (let () (struct unset ()) (define it (unset)) (values it (lambda (v) (eq? v it)))))

(define (kind-problem k v)
  (cond
    [(unset? v) (cond [(number-kind? k) (word (if (zero? (number-kind-decimals k)) 'not-whole 'not-a-number))]
                      [(choice-kind? k) (word 'choose-one)]
                      [else (word 'fill-in)])]
    [(text-kind? k) (text-problem k v)]
    [(number-kind? k) (number-problem k v)]
    [(boolean-kind? k) (and (not (boolean? v)) (word 'yes-or-no))]
    [else (and (not (member v (choice-kind-options k))) (word 'choose-one))]))
;; One that is written and read by the program's procedures is right when it comes back as it went
(define (text-problem k v)
  (define write (text-kind-format k))
  (define read (if write
                   (with-handlers ([exn:fail:contract? (lambda (e) (invalid (word 'not-right)))]) ((text-kind-parse k) (write v)))
                   (if (string? v) v (invalid (word 'not-a-text)))))
  (cond [(invalid? read) (invalid-message read)]
        [(not (equal? read v)) (word 'not-right)]
        [(text-kind-validate k) => (lambda (validate) (validate v))]
        [else #f]))
(define (number-problem k v)
  (define low (number-kind-min k)) (define high (number-kind-max k)) (define decimals (number-kind-decimals k))
  (define (say n) (number->string (if (and (rational? n) (integer? n)) (inexact->exact n) n)))
  (cond [(not (rational? v)) (word (if (zero? decimals) 'not-whole 'not-a-number))]
        [(zero? decimals) (if (exact-integer? v) (range-problem v low high say) (word 'not-whole))]
        [else (range-problem v low high say)]))
(define (range-problem v low high say)
  (cond [(<= low v high) #f]
        [(and (rational? low) (rational? high)) (word 'from-to (say low) (say high))]
        [(rational? low) (word 'at-least (say low))]
        [else (word 'at-most (say high))]))

(define (kind-start k)
  (cond [(boolean-kind? k) #f]
        [(text-kind? k)
         (define v (if (text-kind-parse k) ((text-kind-parse k) "") ""))
         (if (invalid? v) unset v)]
        [else unset]))

;; ---- a declaration --------------------------------------------------------------------------------------

;; default: #f, or a thunk. entry: #f, or the form's own control for it (record-form.rkt)
(struct record-part (key label kind default help entry))
(struct record-declaration (name fields make of?))

(define (field-problem f v) (kind-problem (record-part-kind f) v))
;; Whether a person has to fill it in: left empty, it is wrong
(define (must-fill? f)
  (define k (record-part-kind f))
  (and (not (boolean-kind? k)) (kind-problem k (kind-start k)) #t))
(define (field-start f)
  (define default (record-part-default f))
  (if default (default) (kind-start (record-part-kind f))))

;; The guard of a record's struct
(define (check-record name fields vals)
  (for ([f (in-list fields)] [v (in-list vals)])
    (define p (field-problem f v))
    (when p (raise-arguments-error name (format "~a: ~a" (record-part-label f) p) (symbol->string (record-part-key f)) v))))

;; What is wrong with a hash that was to be a record: for each key, in words
(struct record-problems (each) #:transparent)
;; The record that a hash from keys to values stands for, or its record-problems. What is not in the hash is its default.
(define (hash->record d h)
  (define fields (record-declaration-fields d))
  (define vals (for/list ([f (in-list fields)]) (hash-ref h (record-part-key f) (lambda () (field-start f)))))
  (define keys (map record-part-key fields))
  (define wrong
    (append (for*/list ([(k v) (in-hash h #t)] #:unless (memq k keys)) (cons k (word 'no-such-field)))
            (for*/list ([(f v) (in-parallel fields vals)] [p (in-value (field-problem f v))] #:when p) (cons (record-part-key f) p))))
  (if (null? wrong) (apply (record-declaration-make d) vals) (record-problems wrong)))
(define (record->hash d r)
  (unless ((record-declaration-of? d) r)
    (raise-arguments-error 'record->hash "it is not a record of this declaration" "declaration" (record-declaration-name d) "given" r))
  (for/hasheq ([f (in-list (record-declaration-fields d))] [v (in-list (rest (vector->list (struct->vector r))))])
    (values (record-part-key f) v)))

(define-syntax (define-record stx)
  (define-splicing-syntax-class details
    (pattern (~seq (~alt (~optional (~seq #:default default:expr)) (~optional (~seq #:help help:expr)) (~optional (~seq #:entry entry:expr))) ...)))
  (syntax-parse stx
    [(_ name:id [part:id label:expr kind:expr d:details] ...+)
     #:fail-when (check-duplicate-identifier (syntax->list #'(part ...))) "a field is declared twice"
     #:with declaration (format-id #'name "~a-record" #'name)
     #:with of? (format-id #'name "~a?" #'name)
     #'(begin
         (define fields
           (list (record-part 'part label kind (~? (lambda () d.default) #f) (~? d.help #f) (~? d.entry #f)) ...))
         (struct name (part ...) #:transparent
           #:guard (lambda (part ... who) (check-record 'name fields (list part ...)) (values part ...)))
         (define declaration (record-declaration 'name fields (lambda (part ...) (name part ...)) of?)))]))
