#lang racket/base
;; Things as one immutable value, for a program that keeps its data in a `work` (rally/work): what is there, and a file for it.
;;
;; The value is a hash of a thing's id to a hash of its fields, so Work tells changes apart field by field, and two steps that changed
;; different things or fields can be taken back in any order. Each change here is a function of the value, for work-change to call.
;;
;;   (define-values (v id) (add-thing no-things 'card (hasheq 'title "Lease")))
;;   (define state (signal (work v)))
;;   (signal-update! state (lambda (w) (work-change w "Rename" (lambda (v) (set-field v id 'title "Old lease")))))
;;
;; The file is JSON: the things, and the steps that led to them when the program wants them there. Whoever gets such a file can read what was
;; deleted, so offer a copy without them: work-forget-steps.
(require racket/contract/base racket/file racket/list racket/random file/sha1 json "../../../rally/work.rkt")
(provide
 (contract-out
  [things? (-> any/c boolean?)]
  [no-things things?]
  [struct thing ([id id/c] [kind symbol?] [fields (hash/c symbol? any/c #:immutable #t)])]
  ;; ---- asking
  [store-thing (-> things? any/c (or/c #f thing?))]
  [store-things (->* (things?) ((or/c #f symbol? (listof symbol?))) (listof thing?))]          ; as they came
  [store-value (-> things? any/c symbol? any/c)]                                              ; 'absent where there is none
  [thing-field (->* (thing? symbol?) (any/c) any/c)]
  ;; ---- changing
  [add-thing (-> things? symbol? fields/c (values things? id/c))]
  [set-field (-> things? id/c (and/c symbol? (not/c own?)) plain/c things?)]
  [remove-thing (-> things? any/c things?)]
  ;; ---- the file
  [work->jsexpr (-> work? jsexpr?)]
  [jsexpr->work (->* (any/c) (#:check (or/c #f (-> any/c (or/c #f string?)))) work?)]
  [write-work! (-> work? path-string? void?)]
  [write-things! (->* (things? path-string?) (jsexpr?) void?)]                                ; with what work->steps-data gave, or without steps
  [read-work (->* (path-string?) (#:check (or/c #f (-> any/c (or/c #f string?)))) work?)])
 id/c plain/c fields/c)

(define (things? v) (and (hash? v) (immutable? v) (hash-equal? v)))
(define no-things (hash))
(struct thing (id kind fields) #:transparent)

(define id/c (and/c string? (lambda (s) (< 0 (string-length s) 200))))
(define (plain/c v) (or (string? v) (boolean? v) (exact-integer? v) (and (flonum? v) (< -inf.0 v +inf.0)) (and (list? v) (andmap plain/c v))))
;; What an entry has beside the program's fields. order: when it came
(define (own? k) (and (memq k '(kind order)) #t))
(define fields/c (hash/c (and/c symbol? (not/c own?)) plain/c #:immutable #t))

;; ---- asking -----------------------------------------------------------------------------------------

(define (entry->thing id e) (thing id (hash-ref e 'kind) (hash-remove (hash-remove e 'kind) 'order)))
(define (store-thing v id) (define e (hash-ref v id #f)) (and e (entry->thing id e)))
(define (store-things v [kind #f])
  (define (wanted? k) (cond [(not kind) #t] [(symbol? kind) (eq? kind k)] [else (memq k kind)]))
  (define found (for/list ([(id e) (in-hash v)] #:when (wanted? (hash-ref e 'kind))) (cons id e)))
  (define (before? a b)                                ; two copies can have made one at the same moment
    (define x (hash-ref (cdr a) 'order)) (define y (hash-ref (cdr b) 'order))
    (or (< x y) (and (= x y) (string<? (car a) (car b)))))
  (for/list ([p (in-list (sort found before?))]) (entry->thing (car p) (cdr p))))
(define (store-value v id field) (hash-ref (hash-ref v id (hasheq)) field 'absent))
(define (thing-field t name [default ""]) (hash-ref (thing-fields t) name default))

;; ---- changing ---------------------------------------------------------------------------------------

;; The place of a new thing is a moment and no counter in the value: every new thing would change that, and then no earlier one could be taken
;; back by itself. No moment is given twice.
(define last-moment 0)
(define (next-moment)
  (set! last-moment (max (add1 last-moment) (inexact->exact (floor (* 1000 (current-inexact-milliseconds))))))
  last-moment)
(define (add-thing v kind fields)
  (define id (bytes->hex-string (crypto-random-bytes 8)))       ; so that two copies never give the same one
  (values (hash-set v id (hash-set* fields 'kind kind 'order (next-moment))) id))
(define (set-field v id name value)
  (define e (hash-ref v id (lambda () (raise-arguments-error 'set-field "there is no such thing" "id" id))))
  (if (equal? value (hash-ref e name none)) v (hash-set v id (hash-set e name value))))
(define none (string->uninterned-symbol "none"))
(define (remove-thing v id) (hash-remove v id))

;; ---- the file ---------------------------------------------------------------------------------------

(define format-name "rally-demo-things 1")
(define (work->jsexpr w) (things->jsexpr (work-value w) (work->steps-data w)))
(define (things->jsexpr v steps)
  (hasheq 'format format-name
          'things (for/list ([t (in-list (store-things v))])
                    (hasheq 'id (thing-id t) 'kind (symbol->string (thing-kind t)) 'order (store-value v (thing-id t) 'order) 'fields (thing-fields t)))
          'steps steps))

;; What is read is checked, since a file can come from anywhere. Steps that don't lead to what is there are left out by Work.
(define (jsexpr->work j #:check [check #f])
  (define (bad what) (raise-user-error (format "This is not a file of cards: ~a." what)))
  (define (get h key ok?)
    (define v (if (hash? h) (hash-ref h key (lambda () (bad (format "~a is missing" key)))) (bad "a part has another form")))
    (if (ok? v) v (bad (format "~a is not right" key))))
  (unless (and (hash? j) (equal? format-name (hash-ref j 'format #f))) (bad "it does not say that it is one"))
  (define v
    (for/fold ([v no-things]) ([h (in-list (get j 'things list?))])
      (define id (string->immutable-string (get h 'id id/c)))
      (when (hash-has-key? v id) (bad (format "~a is there twice" id)))
      (define fields (get h 'fields fields/c))
      (hash-set v id (for/fold ([e (hasheq 'kind (string->symbol (get h 'kind string?)) 'order (get h 'order exact-nonnegative-integer?))]) ([(k x) (in-hash fields)]) (hash-set e k x)))))
  (define wrong (and check (check v)))
  (when wrong (raise-user-error wrong))
  (work-restart (work no-things #:check check) v #:steps (hash-ref j 'steps '())))

(define (write-work! w path) (write-things! (work-value w) path (work->steps-data w)))
(define (write-things! v path [steps '()]) (call-with-atomic-output-file path (lambda (out _) (write-json (things->jsexpr v steps) out #:indent 1) (newline out))))
(define (read-work path #:check [check #f])
  (jsexpr->work #:check check
                (with-handlers ([exn:fail:read? (lambda (_) (raise-user-error "This is not a file of cards: it can't be read."))]) (call-with-input-file path read-json))))
