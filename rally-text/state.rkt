#lang racket/base
;; Layer 4 of the text engine: an editor state is an immutable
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
;;   every change, and set with the set-property effect. Undo takes them back with the text
;;   (document-changes.rkt).
;; - Undo is an ordinary extension (history-extension): a field holding the undo tree, and
;;   undo-transaction / redo-transaction, which build transactions like any command's. Whose step a
;;   transaction is, its source annotation says; the extension's queues say which sources are kept.
(require racket/list racket/stream "rope.rkt" "changes.rkt" "markers.rkt" "properties.rkt" "decorations.rkt" (submod "history.rkt" unchecked) "change.rkt" "document-changes.rkt")
(provide editor-state? make-editor-state editor-state-text editor-state-selection editor-state-properties
         editor-state-length editor-state-string state-field-ref state-reconfigure editor-state-extensions
         state-field state-field? state-field-name
         decoration-provider decoration-provider? state-decorations state-decorations-in
         transaction-filter transaction-filter? transaction-listener transaction-listener?
         effect-type effect-type? effect effect? effect-value effect-of? effect-map
         annotation-type annotation-type? user-event-annotation add-to-history-annotation time-annotation
         source-annotation author-annotation label-annotation group-annotation relies-on-annotation
         make-transaction transaction? transaction-start transaction-changes transaction-selection
         transaction-effects transaction-annotation transaction-doc-changed? transaction-new-selection
         transaction-with-selection transaction-with-annotation
         apply-transaction state-dispatch state-dispatch/filtered state-filter
         set-property-effect remove-property-effect
         history-extension history-field undo-transaction redo-transaction undo-at-transaction state-history
         history-boundary-transaction state-undo-plan state-past
         ;; for rich-text.rkt: main.rkt leaves them out
         state-document transaction-document-change document-change-effects transaction-with-changes
         property-effect? transaction-moves-history? state-field-named)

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
;; Who or what made the change, any value compared with equal?; 'person without it. The undo queues choose by it.
(define source-annotation (annotation-type 'source))
;; Any value that says more of who made it, such as an assistant that types for the person; #f without it. It is told, and no queue chooses by it.
(define author-annotation (annotation-type 'author))
;; What an Undo command calls the step, a string.
(define label-annotation (annotation-type 'label))
;; Any value: the changes of one source with one group are undone together, as a program's in one run.
(define group-annotation (annotation-type 'group))
;; A list of steps (numbers of the history's nodes) the change was made from, which its text does not show.
(define relies-on-annotation (annotation-type 'relies-on))

;; ---- states and transactions ----------------------------------------------------------------------

(struct editor-state (text selection properties fields config))
(define (editor-state-length s) (rope-length (editor-state-text s)))
(define (editor-state-string s) (rope->string (editor-state-text s)))

(define (make-editor-state [doc ""] #:selection [sel #f] #:properties [props empty-property-set] #:extensions [exts '()])
  (define t (cond [(rope? doc) doc] [(string? doc) (string->rope doc)] [(bytes? doc) (bytes->rope doc)]
                  [else (raise-argument-error 'make-editor-state "(or/c rope? string? bytes?)" doc)]))
  (define s0 (editor-state t (or sel (selection-cursor 0)) props (hasheq) (make-config 'make-editor-state exts)))
  (check-selection 'make-editor-state (editor-state-selection s0) (rope-length t))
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

;; What s was made with, flat, so that another state can be given the same.
(define (editor-state-extensions s)
  (define c (editor-state-config s))
  (append (config-fields c) (config-providers c) (config-filters c) (config-listeners c)))

(define (state-field-ref s f)
  (hash-ref (editor-state-fields s) f
            (lambda () (raise-arguments-error 'state-field-ref "the state has no such field" "field" (state-field-name f)))))

;; The value of the state's field of that name, #f without one: for a field whose first value an extension's maker chooses, so
;; that no one field value can be asked for. The name is one that no other field has.
(define (state-field-named s name)
  (for/first ([(f v) (in-hash (editor-state-fields s))] #:when (eq? (state-field-name f) name)) v))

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
;; tr that says one thing more, in place of what it said of that
(define (transaction-with-annotation tr type value)
  (struct-copy transaction tr [annotations (hash-set (transaction-annotations tr) type value)]))
;; tr with another selection after it (for a filter that moves the caret); all else kept.
(define (transaction-with-selection tr sel)
  (check-selection 'transaction-with-selection sel (changes-new-length (transaction-changes tr)))
  (struct-copy transaction tr [selection sel]))
;; tr with other changes, selection and effects, and its annotations.
(define (transaction-with-changes tr cs sel effects)
  (when sel (check-selection 'transaction-with-changes sel (changes-new-length cs)))
  (struct-copy transaction tr [changes cs] [selection sel] [effects effects]))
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

;; The field holds the history and, for each source, the run of typing or deleting that its next edit may still join.
(struct undo-state (history runs))
(struct run (event time author token))
;; A run's group: a value equal? only to itself, so no two runs, and no program's group, are one.
(struct token ())
(define history-move-effect (make-effect-type 'history-move))
(define group-events '(typing delete))

(define (state-document s) (document (editor-state-text s) (editor-state-properties s)))
(define (property-effect->step e)
  (define v (effect-value e))
  (cond [(effect-of? e set-property-effect) (list (pstep (first v) (second v) (third v) (fourth v) #t))]
        [(effect-of? e remove-property-effect) (list (pstep (first v) (second v) (third v) #f #f))]
        [else '()]))
(define (step->property-effect p)
  (define range (list (pstep-from p) (pstep-to p) (pstep-key p)))
  (if (pstep-put? p) (effect set-property-effect (append range (list (pstep-value p)))) (effect remove-property-effect range)))
(define (property-effect? e) (or (effect-of? e set-property-effect) (effect-of? e remove-property-effect)))
;; What a transaction does to the text and its properties, and the effects that set and remove the properties of a change.
(define (transaction-document-change tr)
  (document-change (transaction-changes tr) (append-map property-effect->step (transaction-effects tr))))
(define (document-change-effects c) (map step->property-effect (document-change-properties c)))
;; Whether tr brings its own history, as undo and redo do: its change has to be applied as it is.
(define (transaction-moves-history? tr) (for/or ([e (in-list (transaction-effects tr))]) (effect-of? e history-move-effect)))

(define (history-update group-ms)
  (lambda (old tr new-state)
    (define h (undo-state-history old))
    (define runs (undo-state-runs old))
    (define moved (for/first ([e (transaction-effects tr)] #:when (effect-of? e history-move-effect)) (effect-value e)))
    (define change (transaction-document-change tr))
    (cond
      [moved (undo-state moved (hash))]
      [(change-empty? change) old]
      ;; A change kept out of undo: Undo takes back the steps before it and leaves it in the text.
      [(eq? (transaction-annotation tr add-to-history-annotation #t) #f) (undo-state (history-map h change (state-document (transaction-start tr))) runs)]
      [else
       (define source (transaction-annotation tr source-annotation 'person))
       (define author (transaction-annotation tr author-annotation))
       (define ev (transaction-annotation tr user-event-annotation))
       ;; With no time annotation a step is never joined to the last: the update stays pure.
       (define time (transaction-annotation tr time-annotation))
       (define last (hash-ref runs source #f))
       (define group
         (cond [(transaction-annotation tr group-annotation)]
               [(not (and time (memq ev group-events))) #f]
               [(and last (eq? ev (run-event last)) (equal? author (run-author last)) (<= (- time (run-time last)) group-ms)) (run-token last)]
               [else (token)]))
       (define start (transaction-start tr))
       (undo-state (history-record h change (state-document start) #:source source #:author author #:group group
                                   #:label (transaction-annotation tr label-annotation)
                                   ;; a change that sets no selection has none to bring back: undoing it maps the one there is
                                   #:selection-before (and (transaction-selection tr) (editor-state-selection start))
                                   #:selection-after (transaction-selection tr)
                                   #:time (or time 0)
                                   #:relies-on (transaction-annotation tr relies-on-annotation '()))
                   (if (token? group) (hash-set runs source (run ev time author group)) (hash-remove runs source)))])))

(define (make-history-field group-ms h)
  (state-field 'history #:init (undo-state h (hash)) #:update (history-update group-ms)))
(define history-field (make-history-field 500 empty-history))

;; The extension: the history field, grouping typing (or deleting) that comes within group-ms of
;; the last into one step. queues: what is kept, the one that Undo means without a queue first. limit: how many
;; steps are kept, #f for all. Use history-field for the defaults.
(define (history-extension #:group-ms [group-ms 500] #:queues [queues (list person-queue)] #:limit [limit 10000])
  (if (and (eqv? group-ms 500) (equal? queues (list person-queue)) (eqv? limit 10000))
      history-field
      (make-history-field group-ms (make-history #:queues queues #:limit limit))))

(define (find-history-field who s)
  (or (for/first ([f (config-fields (editor-state-config s))] #:when (eq? (state-field-name f) 'history)) f)
      (raise-arguments-error who "the state has no history extension")))
(define (state-history s) (history-of 'state-history s))
(define (history-of who s) (undo-state-history (state-field-ref s (find-history-field who s))))

(define (move-transaction who s step event)
  (define-values (h2 c sel) (step (history-of who s) (state-document s)))
  (and h2 (make-transaction s #:changes (document-change-text c) #:selection sel
                            #:effects (cons (effect history-move-effect h2) (document-change-effects c))
                            #:annotations (list (cons user-event-annotation event)))))

;; A transaction that changes nothing but ends the step that may still take typing: the next edit is
;; a step of its own, however soon it comes (an application's change of a document's language, for one).
(define (history-boundary-transaction s)
  (make-transaction s #:effects (list (effect history-move-effect (history-of 'history-boundary-transaction s)))))

;; A transaction that undoes the queue's last step, or #f when there is none. Without a queue, the first.
(define (undo-transaction s #:queue [q #f])
  (move-transaction 'undo-transaction s (lambda (h d) (history-undo h d #:queue q)) 'undo))
;; A transaction that undoes the step id, for the person unless another source is given, or #f (history-undo-at).
(define (undo-at-transaction s id #:dependents [dependents 'refuse] #:source [source 'person])
  (move-transaction 'undo-at-transaction s (lambda (h d) (history-undo-at h d id #:dependents dependents #:source source)) 'undo))
;; What undo-at-transaction would do, before it is done (history-undo-plan).
(define (state-undo-plan s id #:dependents [dependents 'refuse])
  (history-undo-plan (history-of 'state-undo-plan s) (state-document s) id #:dependents dependents))
;; The states on the way to s, newest first, as moments (history-past). An earlier one is to look at: it has the text, the
;; properties and s's fields and providers as they start with those, but an empty history, and no filters or listeners.
(define (state-past s)
  (define looking (struct-copy config (editor-state-config s) [filters '()] [listeners '()]))
  (define (look-at d)
    (init-fields (editor-state (document-text d) (selection-cursor 0) (document-properties d) (hasheq) looking) (config-fields looking) (hasheq)))
  (define now (state-document s))
  (for/stream ([m (in-stream (history-past (history-of 'state-past s) now))])
    (history-moment-with-value m (if (eq? (history-moment-value m) now) s (look-at (history-moment-value m))))))
;; A transaction that redoes the queue's step last undone (or child, another branch), or #f.
(define (redo-transaction s [child #f] #:queue [q #f])
  (move-transaction 'redo-transaction s (lambda (h d) (history-redo h d child #:queue q)) 'redo))
