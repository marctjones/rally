#lang racket/base
;; What a program says of a request of its own at its door (layer 0; docs/DESIGN.md §13.6, rally #649): plain data, in a module that loads no
;; window, so that the program and the tools that a model's host starts (rally/door-mcp) read the same declaration.
;;
;;   (door-tool name kind #:title #:description #:inputs)
;;       name         what a client asks for, and a model's tool is called
;;       kind         'read   gives something and changes nothing
;;                    'ask    puts something to the person, and waits for the answer
;;                    'act    changes something without asking
;;       description  for a model: what it does and when to use it
;;       inputs       a JSON schema of an object, of the words in `known-words`: what those say is checked by the door, so another
;;                    word is refused here rather than believed
;;   (input-fault inputs v)     what is wrong with v, a string, or #f
(require racket/contract/base racket/list racket/string)
(provide
 built-in-requests built-in-tools
 (contract-out
  [door-tool (->* (door-tool-name/c door-tool-kind/c #:description string?) (#:title (or/c #f string?) #:inputs door-inputs/c) door-tool?)]
  [door-tool? (-> any/c boolean?)]
  [door-tool-name (-> door-tool? string?)]
  [door-tool-title (-> door-tool? string?)]
  [door-tool-description (-> door-tool? string?)]
  [door-tool-kind (-> door-tool? door-tool-kind/c)]
  [door-tool-inputs (-> door-tool? hash?)]
  [door-inputs/c flat-contract?]
  [input-fault (-> hash? any/c (or/c #f string?))]))

;; What Rally's own requests and tools are called: a program's own take none of these names
(define built-in-requests '("windows" "tree" "text" "watch" "act"))
(define built-in-tools '("windows" "tree" "text" "act" "wait"))
(define taken (append built-in-requests built-in-tools '("hello" "start" "stop" "log" "picture" "inspect")))

(define door-tool-kind/c (or/c 'read 'ask 'act))
(define door-tool-name/c
  (flat-named-contract 'a-name-that-Rally-has-not-taken
                       (lambda (v) (and (string? v) (regexp-match? #px"^[A-Za-z0-9_-]{1,64}$" v) (not (member v taken))))))

(struct tool (name kind title description inputs))
(define door-tool? tool?)
(define door-tool-name tool-name)
(define door-tool-kind tool-kind)
(define door-tool-title tool-title)
(define door-tool-description tool-description)
(define door-tool-inputs tool-inputs)
(define (door-tool name kind #:description description #:title [title #f] #:inputs [inputs (hasheq 'type "object" 'properties (hasheq))])
  (tool name kind (or title (string-titlecase (regexp-replace* #rx"[_-]" name " "))) description inputs))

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

(define (input-fault schema v [at "the input"])
  (define (say what . more) (string-append at ": expected " (apply format what more)))
  (define (within lowest highest n what)
    (cond [(and lowest (< n lowest)) (say "at least ~a~a" lowest what)] [(and highest (> n highest)) (say "at most ~a~a" highest what)] [else #f]))
  (define (word k) (hash-ref schema k #f))
  (or (let ([type (word 'type)])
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
         (define fields (hash-ref schema 'properties #f))
         (and fields
              (or (for/or ([name (in-list (hash-ref schema 'required '()))])
                    (and (not (hash-has-key? v (string->symbol name))) (format "~a is missing in ~a" name at)))
                  (for/or ([k (in-list (sort (hash-keys v) symbol<?))])
                    (define s (hash-ref fields k #f))
                    (if s (input-fault s (hash-ref v k) (symbol->string k)) (format "~a has nothing called ~a" at k)))))]
        [else #f])))
