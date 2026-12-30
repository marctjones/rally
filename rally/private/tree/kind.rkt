#lang racket/base
;; A kind of thing of the program's own (layer 1; docs/DESIGN.md section 11, rally #706): what Rally has to know of invoices to name one, to take
;; one for a command, and to write one down in a script, a recording or a request at the door and find it again.
;;
;;   (kind 'invoice invoice? #:label invoice-name #:key invoice-number #:find (lambda (number place) (find-invoice number)))
;;       name    a symbol, for the program's code and for what is written down
;;       test    which things are of the kind. It is kept as it was given, since what may be asked for is known by it (allow-asking-for!)
;;       label   what a person reads for a thing
;;       key     plain data that says which thing it is, and find gives the thing back for it, or #f when it is gone. Both or neither: without
;;               them a thing is known on the screen alone
;;       key-help  a sentence for who writes a key without having seen one, as an assistant: "A table and a name, as [\"Repairs\", \"New frets\"]"
;;   (kind-find k key place)     place: where it is asked from, an element, a window or a value of a framework's, as several documents may be open.
;;                               On the interface thread. What it gives is of the kind, or it is the program's mistake
;;
;; The thing stays the program's: Rally keeps none, and looks for it anew each time.
(require racket/contract/base "owner.rkt")
(provide
 (contract-out
  [kind (->i ([name symbol?] [test (procedure-arity-includes/c 1)])
             (#:label [label (procedure-arity-includes/c 1)] #:key [key (procedure-arity-includes/c 1)] #:find [find (procedure-arity-includes/c 2)] #:key-help [key-help string?])
             #:pre/name (key find) "#:key and #:find come together" (eq? (unsupplied-arg? key) (unsupplied-arg? find))
             [_ kind?])]
  [kind? (-> any/c boolean?)]
  [kind-name (-> kind? symbol?)]
  [kind-test (-> kind? (procedure-arity-includes/c 1))]
  [kind-of? (-> kind? any/c boolean?)]
  [kind-label (-> kind? any/c string?)]
  [kind-keyed? (-> kind? boolean?)]
  [keyed/c flat-contract?]
  [kind-key-help (-> kind? (or/c #f string?))]
  [kind-key (-> keyed/c any/c key-data?)]
  [kind-find (-> keyed/c key-data? any/c any)]
  [key-data? (-> any/c boolean?)]))

(struct thing-kind (name test label key find owner key-help)
  #:property prop:custom-write (lambda (k out mode) (fprintf out "#<kind: ~a>" (thing-kind-name k))))
(define (kind name test #:label [label (lambda (v) (format "~a" v))] #:key [key #f] #:find [find #f] #:key-help [key-help #f])
  (thing-kind name test label key find (current-owner) key-help))
(define kind-key-help thing-kind-key-help)
(define kind? thing-kind?)
(define kind-name thing-kind-name)
(define kind-test thing-kind-test)
(define (kind-keyed? k) (and (thing-kind-key k) #t))
(define keyed/c (flat-named-contract "a kind that has a #:key and a #:find" (lambda (v) (and (kind? v) (kind-keyed? v)))))

;; What can be written down and read again as the same, so neither an infinity nor +nan.0
(define (key-data? v)
  (or (string? v) (symbol? v) (boolean? v) (rational? v) (and (list? v) (andmap key-data? v))))

;; The kind's procedures run as the code that made it, whoever asks
(define (asked k f . vs) (run-as (thing-kind-owner k) (lambda () (apply f vs))))
(define (kind-of? k v) (and (asked k (thing-kind-test k) v) #t))
(define (kind-label k v) (gives k '#:label string? "string?" (asked k (thing-kind-label k) (own k 'kind-label v))))
(define (kind-key k v) (gives k '#:key key-data? "a string, a symbol, a boolean, a number, or a list of these" (asked k (thing-kind-key k) (own k 'kind-key v))))
(define (kind-find k key place)
  (define found (asked k (thing-kind-find k) key place))
  (and found (gives k '#:find (lambda (v) (kind-of? k v)) "a thing of the kind, or #f" found)))
(define (own k who v)
  (unless (kind-of? k v) (raise-arguments-error who "the thing is not of this kind" "kind" (kind-name k) "thing" v))
  v)
(define (gives k option right? expected v)
  (unless (right? v)
    (raise-arguments-error 'kind "a procedure of the kind gave something else than it should" "kind" (kind-name k)
                           "option" (unquoted-printing-string (format "~a" option)) "expected" (unquoted-printing-string expected) "given" v))
  v)
