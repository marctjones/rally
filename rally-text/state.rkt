#lang racket/base
;; Layer 4 of the text engine (docs/TEXT-ENGINE-DESIGN.md §4.4): an editor state is an immutable
;; value (the text, its properties, the selection and the extensions' fields), and a transaction
;; (a change set, an optional new selection, effects and annotations) gives the next one.
;; Extensions take part in exactly four typed ways:
;;
;;   state fields          a value in the state: an initial value and a pure update
;;                         (old-value transaction new-state) -> new-value
;;   decoration providers  state -> decoration set, usually reading a field
;;   transaction filters   (state transaction) -> transaction, or #f to refuse it
;;   listeners             (old-state new-state transaction) -> any, after a transaction commits;
;;                         the only place side effects belong
;;
;; Choices (recorded in §4.4):
;; - The state carries its configuration (which fields, providers, filters and listeners are in
;;   force), as CodeMirror's does, so a state is complete on its own and two documents can have
;;   different extensions. state-reconfigure gives a state with another set: a field that stays
;;   keeps its value, a new one starts from its init, a removed one is gone. That is how unloading
;;   an extension removes it.
;; - Fields update in the order they were given, each seeing the new state with the fields before
;;   it already updated.
;; - Text properties are part of the document, beside the text (properties.rkt): mapped through
;;   every change, and set with the set-property effect. Their changes are not in undo yet (§8).
;; - Undo is an ordinary extension (history-extension): a field holding the undo tree, and
;;   undo-transaction / redo-transaction, which build transactions like any command's.
(require racket/list "rope.rkt" "changes.rkt" "markers.rkt" "properties.rkt" "decorations.rkt" "history.rkt")
(provide editor-state? make-editor-state editor-state-text editor-state-selection editor-state-properties
         editor-state-length editor-state-string state-field-ref state-reconfigure
         state-field state-field? state-field-name
         decoration-provider decoration-provider? state-decorations state-decorations-in
         transaction-filter transaction-filter? transaction-listener transaction-listener?
         effect-type effect-type? effect effect? effect-value effect-of? effect-map
         annotation-type annotation-type? user-event-annotation add-to-history-annotation time-annotation
         make-transaction transaction? transaction-start transaction-changes transaction-selection
         transaction-effects transaction-annotation transaction-doc-changed? transaction-new-selection
         transaction-with-selection
         apply-transaction state-dispatch state-dispatch/filtered state-filter
         set-property-effect remove-property-effect
         history-extension history-field undo-transaction redo-transaction state-history
         history-boundary-transaction)

;; ---- extensions -----------------------------------------------------------------------------------

(struct sfield (name init update))
;; init: the first value, or a procedure of the new state that gives it.
(define (state-field name #:init init #:update update) (sfield name init update))
(define (state-field? v) (sfield? v))
(define (state-field-name f) (sfield-name f))
(struct decoration-provider (name proc))
(struct transaction-filter (name proc))
(struct transaction-listener (name proc))

(struct config (fields providers filters listeners))
(define (make-config who exts)
  (define flat (flatten exts))
  (for ([e flat])
    (unless (or (state-field? e) (decoration-provider? e) (transaction-filter? e) (transaction-listener? e))
      (raise-argument-error who "a state field, decoration provider, transaction filter or listener" e)))
  (config (remove-duplicates (filter state-field? flat) eq?) (filter decoration-provider? flat)
          (filter transaction-filter? flat) (filter transaction-listener? flat)))

;; ---- effects and annotations ----------------------------------------------------------------------

;; An effect is a typed message ("fold this range"). Its type may say how to map its value through a
;; change set, for a filter that moves an effect into another transaction.
(struct etype (name mapper))
(define (effect-type name #:map [mapper #f]) (etype name mapper))
(define (effect-type? v) (etype? v))
(define (make-effect-type name) (etype name #f))
(struct effect (kind value) #:transparent)
(define (effect-of? e type) (eq? (effect-kind e) type))
;; The effect mapped through c, or #f when its type's map drops it; unchanged with no map.
(define (effect-map e c)
  (define m (etype-mapper (effect-kind e)))
  (cond [(not m) e] [(m (effect-value e) c) => (lambda (v) (effect (effect-kind e) v))] [else #f]))

(struct annotation-type (name))
;; What the person did: 'typing, 'delete, 'paste, 'undo, 'redo, a command's name...
(define user-event-annotation (annotation-type 'user-event))
;; #f keeps a transaction out of undo: it is no step, and the person's own steps are carried through it.
(define add-to-history-annotation (annotation-type 'add-to-history))
;; Milliseconds, for grouping typing into one undo step (without it, no step joins the last).
(define time-annotation (annotation-type 'time))

;; ---- states and transactions ----------------------------------------------------------------------

(struct editor-state (text selection properties fields config))
(define (editor-state-length s) (text-length (editor-state-text s)))
(define (editor-state-string s) (text->string (editor-state-text s)))

(define (make-editor-state [doc ""] #:selection [sel #f] #:properties [props empty-property-set] #:extensions [exts '()])
  (define t (cond [(text? doc) doc] [(string? doc) (string->text doc)] [(bytes? doc) (bytes->text doc)]
                  [else (raise-argument-error 'make-editor-state "(or/c text? string? bytes?)" doc)]))
  (define s0 (editor-state t (or sel (selection-cursor 0)) props (hasheq) (make-config 'make-editor-state exts)))
  (check-selection 'make-editor-state (editor-state-selection s0) (text-length t))
  (init-fields s0 (config-fields (editor-state-config s0)) (hasheq)))

(define (init-fields s fields kept)
  (for/fold ([s (struct-copy editor-state s [fields kept])]) ([f fields] #:unless (hash-has-key? kept f))
    (define init (sfield-init f))
    (struct-copy editor-state s [fields (hash-set (editor-state-fields s) f (if (procedure? init) (init s) init))])))

(define (state-reconfigure s exts)
  (define cfg (make-config 'state-reconfigure exts))
  (define kept (for/hasheq ([f (config-fields cfg)] #:when (hash-has-key? (editor-state-fields s) f))
                 (values f (hash-ref (editor-state-fields s) f))))
  (init-fields (struct-copy editor-state s [config cfg]) (config-fields cfg) kept))

(define (state-field-ref s f)
  (hash-ref (editor-state-fields s) f
            (lambda () (raise-arguments-error 'state-field-ref "the state has no such field" "field" (state-field-name f)))))

(define (check-selection who sel len)
  (unless (and (selection? sel) (selection-length-ok? sel len))
    (raise-arguments-error who "the selection is not inside the document" "selection" sel "length" len)))

(struct transaction (start changes selection effects annotations))

;; changes: a change set for the state's document, or a list of (list from to string) ranges in it.
;; selection: the selection after, or #f to map the old one. annotations: (cons type value) pairs.
(define (make-transaction s #:changes [ch '()] #:selection [sel #f] #:effects [effs '()] #:annotations [anns '()])
  (define len (editor-state-length s))
  (define cs (if (changes? ch) ch (changes len ch)))
  (unless (= (changes-length cs) len)
    (raise-arguments-error 'make-transaction "the change set is for a document of another length"
                           "change set" (changes-length cs) "document" len))
  (when sel (check-selection 'make-transaction sel (changes-new-length cs)))
  (for ([e effs]) (unless (effect? e) (raise-argument-error 'make-transaction "a list of effects" effs)))
  ;; of two annotations of one type the later wins
  (transaction s cs sel effs (for/hasheq ([a anns]) (values (car a) (cdr a)))))

(define (transaction-annotation tr type [default #f]) (hash-ref (transaction-annotations tr) type default))
(define (transaction-doc-changed? tr) (not (changes-empty? (transaction-changes tr))))
;; tr with another selection after it (for a filter that moves the caret); all else kept.
(define (transaction-with-selection tr sel)
  (check-selection 'transaction-with-selection sel (changes-new-length (transaction-changes tr)))
  (struct-copy transaction tr [selection sel]))
(define (transaction-new-selection tr)
  (or (transaction-selection tr) (selection-map (editor-state-selection (transaction-start tr)) (transaction-changes tr))))

;; Properties are set and removed by effects, in the new document's coordinates.
(define set-property-effect (make-effect-type 'set-property))      ; value: (list from to key value)
(define remove-property-effect (make-effect-type 'remove-property)) ; value: (list from to key)

;; The state the transaction gives. No filter runs here (state-dispatch runs them).
(define (apply-transaction s tr)
  (define cs (transaction-changes tr))
  (unless (= (changes-length cs) (editor-state-length s))
    (raise-arguments-error 'apply-transaction "the transaction is for a document of another length"
                           "transaction" (changes-length cs) "state" (editor-state-length s)))
  (define props
    (for/fold ([ps (property-set-map (editor-state-properties s) cs)]) ([e (transaction-effects tr)])
      (cond [(effect-of? e set-property-effect) (apply property-set-put ps (effect-value e))]
            [(effect-of? e remove-property-effect) (apply property-set-remove ps (effect-value e))]
            [else ps])))
  (define s1 (struct-copy editor-state s
                          [text (changes-apply cs (editor-state-text s))]
                          [selection (transaction-new-selection tr)]
                          [properties props]))
  (for/fold ([s1 s1]) ([f (config-fields (editor-state-config s))])
    (define v ((sfield-update f) (state-field-ref s f) tr s1))
    (struct-copy editor-state s1 [fields (hash-set (editor-state-fields s1) f v)])))

;; Runs the filters in order: each may give back the transaction, another one for the same state,
;; or #f to refuse it.
(define (state-filter s tr)
  (for/fold ([tr tr]) ([f (config-filters (editor-state-config s))])
    #:break (not tr)
    (define tr2 ((transaction-filter-proc f) s tr))
    (unless (or (not tr2) (and (transaction? tr2) (= (changes-length (transaction-changes tr2)) (editor-state-length s))))
      (raise-arguments-error 'state-dispatch "a filter gave back something other than a transaction for this state or #f"
                             "filter" (transaction-filter-name f) "result" tr2))
    tr2))

;; Filters, then the transaction, then the listeners. The new state, or #f when a filter refused.
;; A listener that raises does not undo the commit: the error is logged and the others still run.
(define (state-dispatch s tr)
  (define-values (s2 tr*) (state-dispatch/filtered s tr))
  s2)

;; As state-dispatch, and also the transaction that was applied, as the filters left it (one may
;; have rewritten it): (values new-state transaction), or (values #f #f) when a filter refused. What
;; is told of the change (views, watchers) is told this one, not the one asked for.
(define (state-dispatch/filtered s tr)
  (define tr* (state-filter s tr))
  (cond
    [(not tr*) (values #f #f)]
    [else
     (define s2 (apply-transaction s tr*))
     (for ([l (config-listeners (editor-state-config s))])
       (with-handlers ([exn:fail? (lambda (e) (log-error "rally-text: listener ~a: ~a" (transaction-listener-name l) (exn-message e)))])
         ((transaction-listener-proc l) s s2 tr*)))
     (values s2 tr*)]))

;; Each provider's decorations, as (cons name decoration-set), in the order they were given.
(define (state-decorations s)
  (for/list ([p (config-providers (editor-state-config s))]) (cons (decoration-provider-name p) ((decoration-provider-proc p) s))))
(define (state-decorations-in s from to)
  (append* (for/list ([p (state-decorations s)]) (decorations-in (cdr p) from to))))

;; ---- undo as an extension -------------------------------------------------------------------------

;; The field holds (cons history last) where last is (cons user-event time) of the step that may
;; still take more typing, or #f.
(define history-move-effect (make-effect-type 'history-move))
(define group-events '(typing delete))

(define (history-update group-ms)
  (lambda (old tr new-state)
    (define h (car old))
    (define moved (for/first ([e (transaction-effects tr)] #:when (effect-of? e history-move-effect)) (effect-value e)))
    (define ev (transaction-annotation tr user-event-annotation))
    ;; With no time annotation a step is never joined to the last: the update stays pure.
    (define time (transaction-annotation tr time-annotation))
    (cond
      [moved (cons moved #f)]
      [(not (transaction-doc-changed? tr)) old]
      ;; A change kept out of undo: Undo takes back the steps before it and leaves it in the text.
      [(eq? (transaction-annotation tr add-to-history-annotation #t) #f) (cons (history-map h (transaction-changes tr)) (cdr old))]
      [else
       (define last (cdr old))
       (define group? (and last time (cdr last) (memq ev group-events) (eq? ev (car last)) (<= (- time (cdr last)) group-ms)))
       (define cs (transaction-changes tr))
       (define start (transaction-start tr))
       (cons (history-record h cs (editor-state-text start)
                             #:selection-before (editor-state-selection start)
                             #:selection-after (editor-state-selection new-state)
                             #:time (or time 0) #:group? (and group? #t))
             (and (memq ev group-events) (cons ev time)))])))

(define history-field (state-field 'history #:init (cons empty-history #f) #:update (history-update 500)))

;; The extension: the history field, grouping typing (or deleting) that comes within group-ms of
;; the last into one step. Use history-field for the default 500 ms.
(define (history-extension #:group-ms [group-ms 500])
  (if (= group-ms 500) history-field (state-field 'history #:init (cons empty-history #f) #:update (history-update group-ms))))

(define (find-history-field who s)
  (or (for/first ([f (config-fields (editor-state-config s))] #:when (eq? (state-field-name f) 'history)) f)
      (raise-arguments-error who "the state has no history extension")))
(define (state-history s) (history-of 'state-history s))
(define (history-of who s) (car (state-field-ref s (find-history-field who s))))

(define (move-transaction who s step event)
  (define-values (h2 cs sel) (step (history-of who s) (editor-state-text s)))
  (and h2 (make-transaction s #:changes cs #:selection sel
                            #:effects (list (effect history-move-effect h2))
                            #:annotations (list (cons user-event-annotation event)))))

;; A transaction that changes nothing but ends the step that may still take typing: the next edit is
;; a step of its own, however soon it comes (an application's change of a document's language, for one).
(define (history-boundary-transaction s)
  (make-transaction s #:effects (list (effect history-move-effect (history-of 'history-boundary-transaction s)))))

;; A transaction that undoes the last step, or #f when there is none.
(define (undo-transaction s) (move-transaction 'undo-transaction s history-undo 'undo))
;; A transaction that redoes the step last undone (or child, another branch), or #f.
(define (redo-transaction s [child #f]) (move-transaction 'redo-transaction s (lambda (h t) (history-redo h t child)) 'redo))

