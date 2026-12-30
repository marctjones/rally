#lang racket/base
;; A dialog that asks for a record (rally #595; docs/DESIGN.md section 11): a form made from its declaration, over the window.
;;
;;   (ask-for-record! r declaration #:title s #:start record-or-hash #:done s #:check proc #:on-answer proc)
;;       (on-answer record), or (on-answer #f) after Escape or Cancel. start: a record, or a hash of the parts that are known; the others
;;       are their defaults, or empty until they are filled in. check: a record -> what is wrong with it as a whole, or #f
;;   (record-need declaration title #:done s #:check proc)      a command's need (tree/command.rkt) that is met so
;;   (value-need name title kind #:default thunk #:done s)      the same for one value, as (value-need 'days "For how many days?" (number-value #:min 1))
;;
;; What the person types is a draft, a hash from each part's key to its value, and becomes a record when it is right and they are done.
(require "../base/contract.rkt" racket/list "../base/record.rkt" "../base/words.rkt" "../base/invalid.rkt" "../base/geom.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../tree/action.rkt"
         "../tree/signal.rkt" "../tree/command.rkt" (only-in "../tree/command-run.rkt" use) "../runtime/root.rkt" (only-in "../drawing/theme.rkt" call-with-theme) "../elements/dialog.rkt" "../elements/text.rkt" "record-form.rkt")
(define check/c (or/c #f (-> any/c (or/c #f string?))))
(define start/c (or/c #f (hash/c symbol? any/c) any/c))
(provide as-said said->value
 (contract-out
  [ask-for-record! (->* (root? record-declaration? #:title string? #:on-answer (-> any/c any)) (#:start start/c #:done string? #:check check/c) void?)]
  [record-need (->* (record-declaration? (or/c string? procedure?)) (#:done string? #:check check/c) need?)]
  [value-need (->* (symbol? (or/c string? procedure?) value-kind?) (#:default (or/c #f (-> any/c)) #:done string?) need?)]))

(define (draft-of d start)
  (define given
    (cond [(not start) (hasheq)]
          [(hash? start)
           (for ([k (in-hash-keys start)] #:unless (memq k (map record-part-key (record-declaration-fields d))))
             (raise-arguments-error 'ask-for-record! "#:start has a part that the record does not" "part" k "record" (record-declaration-name d)))
           start]
          [else (record->hash d start)]))
  (for/hasheq ([f (in-list (record-declaration-fields d))])
    (define k (record-part-key f))
    (values k (hash-ref given k (lambda () (field-start f))))))

(define (ask-for-record! r d #:title title #:start [start #f] #:done [done (word 'ok)] #:check [check #f] #:on-answer on-answer)
  (check-program 'ask-for-record!)
  (define draft (signal (draft-of d start)))
  (define whole (signal #f))         ; what is wrong with the record as a whole
  (define form
    (record-form (for/list ([f (in-list (record-declaration-fields d))])
                   (define k (record-part-key f))
                   (declared-field f (lambda (h) (hash-ref h k)) (lambda (h v) (hash-set h k v))))
                 draft #:min-width 320 #:on-change (lambda (new) (signal-set! whole #f) (signal-set! draft new))))
  (define (end! answer)
    (root-close-overlay! r layer)
    (perform #:name 'on-answer on-answer answer))
  (define (try!)
    (when (null? (record-form-check! form))
      (define made (hash->record d (signal-ref draft)))
      (define wrong (and check (perform #:default #f #:name 'check check made)))
      (if wrong (signal-set! whole wrong) (end! made))))
  (define said (text (signal-map (lambda (w) (or w "")) whole) #:style-class 'error #:live 'polite #:wrap? #t #:visible? (signal-map string? whole)))
  (define layer
    (call-with-theme (root-current-theme r) (lambda ()
      (make-dialog-layer (list form said) (lambda () (end! #f)) #:title title #:default (action 'done done #:run try!)))))
  (root-open-overlay! r layer #:anchor (rect 0 0 0 0) #:kind 'modal #:on-dismiss (lambda () (perform #:name 'on-answer on-answer #f))
                      #:focus ((hash-ref (element-data layer) 'first-focus)))
  (void))

(define (record-need d title #:done [done (word 'ok)] #:check [check #f])
  (check-program 'record-need)
  (need-of d title done check (record-declaration-of? d) values values))
(define (need-of d title done check right? value record #:called [called record-part-label])
  (define (uses v)
    (define h (record->hash d (record v)))
    (for/list ([p (in-list (record-declaration-fields d))])
      (define said (as-said (record-part-kind p) (hash-ref h (record-part-key p))))
      (use (record-part-key p) (called p) #f said (cond [(string? said) said] [(boolean? said) (word (if said 'yes 'no))] [else (format "~a" said)]))))
  ;; no record that is shown stands for it: a command that makes a new one is no command on those there are
  (asked-need (lambda (v) #f) title '() #f
              (lambda (r title answer!) (ask-for-record! r d #:title title #:done done #:check check #:on-answer (lambda (v) (when v (answer! (value v))))))
              right? d check value uses))
;; One value: a record of one part, of which the command gets the part
(define (value-need name title kind #:default [default #f] #:done [done (word 'ok)])
  (check-program 'value-need)
  (define part (record-part name (string-titlecase (regexp-replace* #rx"-" (symbol->string name) " ")) kind default #f #f))
  (need-of (record-declaration name (list part) one one?) title done #f (lambda (v) (not (field-problem part v))) one-value one #:called (lambda (_) title)))   ; its title is the question
(struct one (value) #:transparent)
;; A part's value as command-run-with takes it (base/door-own.rkt's hash->input the other way)
(define (as-said k v)
  (cond [(choice-kind? k) ((choice-kind-label k) v)]
        [(and (text-kind? k) (text-kind-format k)) => (lambda (write) (write v))]
        [else v]))
;; and back, in a box, or #f for what the kind can't be any more
(define (said->value k v)
  (cond [(choice-kind? k) (for/first ([o (in-list (choice-kind-options k))] #:when (equal? v ((choice-kind-label k) o))) (box o))]
        [(and (text-kind? k) (text-kind-parse k)) => (lambda (read) (and (string? v) (let ([x (read v)]) (and (not (invalid? x)) (box x)))))]
        [else (box v)]))
