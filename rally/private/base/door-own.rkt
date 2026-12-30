#lang racket/base
;; What a program says of a request of its own at its door (layer 0; docs/DESIGN.md §13.6, rally #649): plain data, in a module that loads no
;; window, so that the program and the tools that a model's host starts (rally/door-mcp) read the same declaration.
;;
;;   (door-tool name kind #:title #:description #:inputs #:needs)
;;       name         what a client asks for, and a model's tool is called
;;       kind         'read   gives something and changes nothing
;;                    'ask    puts something to the person, and waits for the answer
;;                    'act    changes something without asking
;;       description  for a model: what it does and when to use it
;;       inputs       a record's declaration (record.rkt): then the program gets the record. Or, for what a record cannot say, a JSON schema of an object, of the words in `known-words`: what those say is checked by the door, so another
;;                    word is refused here rather than believed
;;       needs        'read, 'ask or 'act: what a client must be let in for to use it, the kind unless given and never less: what only gives something
;;                    may be kept for clients that were let in for more (rally #670)
;;   window-access/c            what a program says its door gives of the windows themselves: #f, 'read or 'act
;;   (door-tool-schema t)       the inputs as a JSON schema, for the client
;;   (door-tool-input t v)      what the program is given for the input v, or a wrong-input that says what is wrong
(require racket/contract/base racket/list racket/string "record.rkt" (only-in "invalid.rkt" invalid invalid? invalid-message))
(provide
 window-access/c
 (contract-out
  [door-tool (->* (door-tool-name/c door-tool-kind/c #:description string?) (#:title (or/c #f string?) #:inputs (or/c door-inputs/c record-declaration?) #:needs door-tool-kind/c) door-tool?)]
  [door-tool? (-> any/c boolean?)]
  [door-tool-name (-> door-tool? string?)]
  [door-tool-title (-> door-tool? string?)]
  [door-tool-description (-> door-tool? string?)]
  [door-tool-kind (-> door-tool? door-tool-kind/c)]
  [door-tool-needs (-> door-tool? door-tool-kind/c)]
  [enough? (-> door-tool-kind/c door-tool-kind/c boolean?)]
  [door-tool-inputs (-> door-tool? (or/c hash? record-declaration?))]
  [door-tool-schema (-> door-tool? hash?)]
  [door-tool-input (-> door-tool? any/c any)]
  [struct wrong-input ([what string?])]
  [door-inputs/c flat-contract?]
  [record-schema (-> record-declaration? hash?)]
  [hash->input (-> record-declaration? (hash/c symbol? any/c) any)]      ; v: of the types that the schema says
))

;; What Rally's own requests and tools are called: a program's own take none of these names
(define taken (append '("windows" "tree" "text" "watch" "act" "wait") '("hello" "start" "stop" "log" "picture" "inspect")))

(define door-tool-kind/c (or/c 'read 'ask 'act))
;; What a program's door lets clients do with its windows themselves (rally #736): nothing, read them, or also run the actions of what is in them
(define window-access/c (or/c #f 'read 'act))
(define door-tool-name/c
  (flat-named-contract 'a-name-that-Rally-has-not-taken
                       (lambda (v) (and (string? v) (regexp-match? #px"^[A-Za-z0-9_-]{1,64}$" v) (not (member v taken))))))

;; Whether a client that may do the one may do the other: one that may act may ask, and one that may ask may read
(define (enough? may needed)
  (define (rank k) (case k [(read) 0] [(ask) 1] [else 2]))
  (<= (rank needed) (rank may)))

(struct tool (name kind title description inputs schema needs))
(struct wrong-input (what))
(define door-tool-schema tool-schema)
(define door-tool? tool?)
(define door-tool-name tool-name)
(define door-tool-kind tool-kind)
(define door-tool-needs tool-needs)
(define door-tool-title tool-title)
(define door-tool-description tool-description)
(define door-tool-inputs tool-inputs)
(define (door-tool name kind #:description description #:title [title #f] #:inputs [inputs (hasheq 'type "object" 'properties (hasheq))] #:needs [needs kind])
  (unless (enough? needs kind)
    (raise-arguments-error 'door-tool "a client must be let in at least for what the request does" "kind" kind "needs" needs))
  (tool name kind (or title (string-titlecase (regexp-replace* #rx"[_-]" name " "))) description inputs
        (if (record-declaration? inputs) (record-schema inputs) inputs) needs))

(define (door-tool-input t v)
  (define inputs (tool-inputs t))
  (cond [(input-fault (tool-schema t) v) => wrong-input]
        [(record-declaration? inputs) (hash->input inputs v)]
        [else v]))

;; ---- the inputs -----------------------------------------------------------------------------------

(define types '("string" "integer" "number" "boolean" "array" "object"))
;; a word -> what may stand under it
(define known-words
  (hasheq 'type (lambda (v) (and (member v types) #t))
          'title string? 'description string? 'default (lambda (_) #t)
          'enum (lambda (v) (and (pair? v) (list? v)))
          'minimum real? 'maximum real? 'minLength exact-nonnegative-integer? 'maxLength exact-nonnegative-integer?
          'minItems exact-nonnegative-integer? 'maxItems exact-nonnegative-integer?
          'items (lambda (v) (schema? v))
          'properties (lambda (v) (and (hash? v) (for/and ([(k s) (in-hash v)]) (and (symbol? k) (schema? s)))))
          'required (lambda (v) (and (list? v) (andmap string? v)))
          'additionalProperties not))
(define (schema? v)
  (and (hash? v)
       (for/and ([(word said) (in-hash v)]) (let ([ok? (hash-ref known-words word #f)]) (and ok? (ok? said))))
       (for/and ([name (in-list (hash-ref v 'required '()))]) (hash-has-key? (hash-ref v 'properties (hasheq)) (string->symbol name)))))
(define door-inputs/c
  (flat-named-contract 'a-JSON-schema-of-an-object-in-the-words-that-a-door-checks
                       (lambda (v) (and (schema? v) (equal? (hash-ref v 'type #f) "object")))))

;; What a schema without a type speaks of, by its words, or #f
(define (implied-type schema)
  (for/or ([about (in-list '(("string" minLength maxLength) ("number" minimum maximum) ("array" minItems maxItems items) ("object" properties required additionalProperties)))])
    (and (ormap (lambda (word) (hash-has-key? schema word)) (cdr about)) (car about))))
(define (input-fault schema v [at "the input"])
  (define (say what . more) (string-append at ": expected " (apply format what more)))
  (define (within lowest highest n what)
    (cond [(and lowest (< n lowest)) (say "at least ~a~a" lowest what)] [(and highest (> n highest)) (say "at most ~a~a" highest what)] [else #f]))
  (define (word k) (hash-ref schema k #f))
  (or (let ([type (or (word 'type) (implied-type schema))])
        (and type
             (not (case type
                    [("string") (string? v)] [("integer") (exact-integer? v)] [("number") (rational? v)] [("boolean") (boolean? v)]
                    [("array") (list? v)] [else (hash? v)]))
             (say "~a ~a" (if (member type '("integer" "array" "object")) "an" "a") type)))
      (let ([all (word 'enum)]) (and all (not (member v all)) (say "one of ~a" (string-join (map (lambda (e) (format "~s" e)) all) ", "))))
      (cond
        [(real? v) (within (word 'minimum) (word 'maximum) v "")]
        [(string? v) (within (word 'minLength) (word 'maxLength) (string-length v) " characters")]
        [(list? v)
         (or (within (word 'minItems) (word 'maxItems) (length v) " items")
             (let ([items (word 'items)])
               (and items (for/or ([e (in-list v)] [i (in-naturals 1)]) (input-fault items e (format "item ~a of ~a" i at))))))]
        [(hash? v)
         ;; one that says nothing of its type may be anything; an object has what is named, and no more
         (define fields (hash-ref schema 'properties (hasheq)))
         (and (or (word 'type) (implied-type schema))
              (or (for/or ([name (in-list (hash-ref schema 'required '()))])
                    (and (not (hash-has-key? v (string->symbol name))) (format "~a is missing in ~a" name at)))
                  (for/or ([k (in-list (sort (hash-keys v) symbol<?))])
                    (define s (hash-ref fields k #f))
                    (if s (input-fault s (hash-ref v k) (symbol->string k)) (format "~a has nothing called ~a" at k)))))]
        [else #f])))

;; ---- a record's declaration -----------------------------------------------------------------------

;; A choice is said by its label, since its options can be any values.
(define (choice-labels k) (map (choice-kind-label k) (choice-kind-options k)))
(define (record-schema d)
  (define parts (record-declaration-fields d))
  (define (of-kind k)
    (cond [(text-kind? k) (hasheq 'type "string")]
          [(number-kind? k)
           (define (bound s word n) (if (rational? n) (hash-set s word (if (integer? n) (inexact->exact n) (exact->inexact n))) s))
           (bound (bound (hasheq 'type (if (zero? (number-kind-decimals k)) "integer" "number")) 'minimum (number-kind-min k)) 'maximum (number-kind-max k))]
          [(boolean-kind? k) (hasheq 'type "boolean")]
          [else (hasheq 'type "string" 'enum (choice-labels k))]))
  (hasheq 'type "object"
          'properties (for/hasheq ([p (in-list parts)])
                        (define s (hash-set (of-kind (record-part-kind p)) 'title (record-part-label p)))
                        (values (record-part-key p) (if (record-part-help p) (hash-set s 'description (record-part-help p)) s)))
          ;; what starts as something that is right may be left out
          'required (for/list ([p (in-list parts)] #:unless (or (record-part-default p) (boolean-kind? (record-part-kind p)))) (symbol->string (record-part-key p)))))

;; What is wrong with what nobody could type in the part's field, or #f: a text of one line has no line break, and a number no more decimals than it is
;; shown with. The record itself takes both, since a program may have worked them out
(define (untypable k said)
  (cond [(text-kind? k) (and (= (text-kind-lines k) 1) (regexp-match? #px"[\n\r\v\f\u85\u2028\u2029]" said) "expected a text on one line")]
        [(number-kind? k)
         (define decimals (number-kind-decimals k))
         (and (inexact? said) (not (= said (string->number (real->decimal-string said decimals) 10 'read 'decimal-as-inexact)))
              (format "expected at most ~a decimals" decimals))]
        [else #f]))
(define (hash->input d v)
  (define (value-of p said)
    (define k (record-part-kind p))
    (cond [(choice-kind? k) (list-ref (choice-kind-options k) (index-of (choice-labels k) said))]
          [(untypable k said) => invalid]
          [(and (text-kind? k) (text-kind-parse k)) ((text-kind-parse k) said)]
          [else said]))
  (define given
    (for*/hasheq ([p (in-list (record-declaration-fields d))] [key (in-value (record-part-key p))] #:when (hash-has-key? v key)) (values key (value-of p (hash-ref v key)))))
  (define unread (for/first ([(k x) (in-hash given #t)] #:when (invalid? x)) (format "~a: ~a" k (invalid-message x))))
  (define made (if unread #f (hash->record d given)))
  (cond [unread (wrong-input unread)]
        [(record-problems? made) (wrong-input (string-join (for/list ([p (in-list (record-problems-each made))]) (format "~a: ~a" (car p) (cdr p))) "; "))]
        [else made]))
