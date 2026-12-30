#lang rally
;; A store in a file: JSON, so that other programs can read it. The steps are written and nothing else, since all the rest follows
;; from them. So who changed what is known after the program was closed. What is read is checked: a file can come from anywhere.
(require racket/contract/base (only-in racket/file call-with-atomic-output-file) json "store.rkt")
(provide (contract-out [store->jsexpr (-> store? jsexpr?)] [jsexpr->store (-> any/c store?)]
                       [write-store! (-> store? path-string? void?)] [read-store (-> path-string? store?)]
                       [thing->jsexpr (-> thing? jsexpr?)]))

(define format-name "rally-demo-store 2")
(define (value->jsexpr v)
  (cond [(eq? v 'absent) 'null]
        [(symbol? v) (hasheq 'name (symbol->string v))]
        [(ref? v) (hasheq 'thing (ref-id v))]
        [(passage? v) (hasheq 'field (symbol->string (passage-field v)) 'start (passage-start v) 'end (passage-end v) 'words (passage-words v))]
        [(list? v) (map value->jsexpr v)]
        [else v]))
(define (step->jsexpr s)
  (hasheq 'id (step-id s) 'copy (step-copy s) 'number (step-number s) 'seen (for/hasheq ([(k v) (in-hash (step-seen s))]) (values (string->symbol k) v))
          'label (step-label s) 'author (step-author s) 'time (step-time s) 'role (symbol->string (step-role s)) 'undoes (or (step-undoes s) 'null)
          'changes (for/list ([c (in-list (step-changes s))])
                     (hasheq 'id (change-id c) 'field (symbol->string (change-field c)) 'before (value->jsexpr (change-before c)) 'after (value->jsexpr (change-after c))))))
(define (store->jsexpr s) (hasheq 'format format-name 'steps (map step->jsexpr (reverse (store-steps s)))))
(define (thing->jsexpr t) (hasheq 'id (thing-id t) 'kind (symbol->string (thing-kind t)) 'fields (thing-fields t)))

(define (bad what) (raise-user-error (format "This is not a file of cards: ~a." what)))
(define (get h key ok?)
  (define v (if (hash? h) (hash-ref h key (lambda () (bad (format "~a is missing" key)))) (bad "a part has another form")))
  (if (ok? v) v (bad (format "~a is not right" key))))
(define (name h key) (string->symbol (get h key string?)))
(define (jsexpr->value v)
  (cond [(eq? v 'null) 'absent]
        [(list? v) (map jsexpr->value v)]
        [(not (hash? v)) v]
        [(hash-has-key? v 'name) (name v 'name)]
        [(hash-has-key? v 'thing) (ref (get v 'thing id/c))]
        [else (passage (name v 'field) (get v 'start exact-nonnegative-integer?) (get v 'end exact-nonnegative-integer?) (get v 'words string?))]))
(define (jsexpr->step h)
  (define role (name h 'role))
  (unless (memq role '(change undo redo)) (bad "a role is not right"))
  (define undoes (get h 'undoes (lambda (v) (or (eq? v 'null) (id/c v)))))
  (step (get h 'id id/c) (get h 'copy string?) (get h 'number exact-positive-integer?)
        (for/hash ([(k v) (in-hash (get h 'seen (lambda (v) (and (hash? v) (andmap exact-positive-integer? (hash-values v))))))]) (values (symbol->string k) v))
        (get h 'label string?) (get h 'author string?) (get h 'time exact-integer?)
        (for/list ([c (in-list (get h 'changes list?))]) (change (get c 'id id/c) (name c 'field) (jsexpr->value (get c 'before void)) (jsexpr->value (get c 'after void))))
        role (and (string? undoes) undoes) #f))

(define (jsexpr->store j)
  (unless (and (hash? j) (equal? format-name (hash-ref j 'format #f))) (bad "it does not say that it is one"))
  (define s (store-from-steps (map jsexpr->step (get j 'steps list?))))
  ;; everything that the steps lead to must be a whole thing or fact
  (for ([id (in-list (remove-duplicates (for*/list ([x (in-list (store-steps s))] [c (in-list (step-changes x))]) (change-id c))))])
    (define (field k) (store-value s id k))
    (define (check k ok?) (unless (ok? (field k)) (bad (format "~a of ~a is not right" k id))))
    (unless (memq #t (list (field 'removed) (and (eq? 'absent (field 'kind)) (eq? 'absent (field 'subject)))))
      (cond
        [(eq? 'absent (field 'kind))
         (check 'subject (lambda (v) (store-thing s v)))
         (check 'object (lambda (v) (if (ref? v) (store-thing s (ref-id v)) (plain/c v))))
         (check 'relation (lambda (v) (and (symbol? v) (not (eq? v 'absent)))))
         (check 'state (lambda (v) (memq v '(proposed confirmed refused))))
         (check 'why string?) (check 'author string?)
         (check 'places (lambda (v) (and (list? v) (andmap passage? v))))]
        [else
         (check 'kind symbol?)
         (for ([v (in-hash-values (thing-fields (store-thing s id)))]) (unless (plain/c v) (bad (format "a field of ~a is not right" id))))])))
  s)

(define (write-store! s path) (call-with-atomic-output-file path (lambda (out _) (write-json (store->jsexpr s) out #:indent 1) (newline out))))
(define (read-store path)
  (jsexpr->store (with-handlers ([exn:fail:read? (lambda (_) (bad "it can't be read"))]) (call-with-input-file path read-json))))
