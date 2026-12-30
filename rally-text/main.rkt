#lang racket/base
;; rally-text for a program: the names of model.rkt, which says what is where, with their contracts. rally/editor and rally/text give these.
;; Rally's own modules take model.rkt, whose functions are called for each key and each line drawn, and check nothing (rally #465).
;;
;; A contract here looks at what it is given and not at what comes back beyond its kind: a list of a hundred thousand
;; properties is not walked again. A function that is given is looked at for its arguments and not wrapped, since it can run for each frame.
(require racket/contract/base (only-in racket/stream stream?) "model.rkt")
(define at/c exact-nonnegative-integer?)      ; a place in a text, a length or a count
(provide
 (except-out (all-from-out "model.rkt") bytes->rope empty-rope rope->bytes rope->string rope-append rope-byte-length rope-char-ref rope-chunk-max rope-chunk-min rope-chunks rope-delete
             rope-depth rope-insert rope-invariant-errors rope-leaf-count rope-length rope-line->offset rope-line-count rope-line-end rope-line-string
             rope-lines-in rope-offset->byte rope-offset->line rope-ref-string rope-replace rope-shared-ends rope? string->rope change-apply
             change-compose change-depends? change-empty? change-joins? change-map-selection change-rebase change? changes changes-apply
             changes-between changes-compose changes-compose* changes-depend? changes-empty changes-empty? changes-invert changes-length
             changes-map-pos changes-new-length changes-rebase changes-replacements changes-sections changes-single changes-touches? changes? rep rep?
             struct:rep rep-del rep-ins rep-ilen keyed-change keyed-change? keyed-remove keyed-set list-change list-change? list-changes-between
             list-splice parts-change parts-change? value-change value-change? caret empty-marker-set make-selection marker marker? struct:marker
             marker-pos marker-side marker-map marker-set->list marker-set-add marker-set-count marker-set-map marker-set-position marker-set-ref
             marker-set-remove marker-set? sel-range sel-range? struct:sel-range sel-range-anchor sel-range-head sel-range-empty? sel-range-from
             sel-range-to selection-add selection-cursor selection-length-ok? selection-main selection-main-index selection-map selection-ranges
             selection-single selection? empty-property-set property-set->list property-set-at property-set-count property-set-in property-set-map
             property-set-paste property-set-put property-set-remove property-set-slice property-set? decoration decoration? struct:decoration
             decoration-kind decoration-from decoration-to decoration-spec decoration-side decoration-line decoration-mark decoration-replace
             decoration-set decoration-set->list decoration-set-add decoration-set-count decoration-set-depth decoration-set-filter
             decoration-set-invariant-errors decoration-set-map decoration-set-remove-starting decoration-set? decoration-widget decorations-in
             decorations-on-line empty-decoration-set add-to-history-annotation annotation-type annotation-type? apply-transaction decoration-provider
             decoration-provider? editor-state-length editor-state-properties editor-state-selection editor-state-string editor-state-text
             editor-state? effect effect-map effect-of? effect-type effect-type? effect-value effect? group-annotation history-boundary-transaction
             history-extension history-field label-annotation make-editor-state make-transaction redo-transaction relies-on-annotation
             remove-property-effect set-property-effect source-annotation author-annotation state-decorations state-decorations-in state-dispatch
             state-dispatch/filtered state-field state-field-name state-field-ref state-field? state-filter state-history state-past state-reconfigure
             state-undo-plan time-annotation transaction-annotation transaction-changes transaction-doc-changed? transaction-effects
             transaction-filter transaction-filter? transaction-listener transaction-listener? transaction-new-selection transaction-selection
             transaction-start transaction-with-selection transaction? undo-at-transaction undo-transaction user-event-annotation multi-edit
             multi-insert-transaction multi-transaction range-edit range-edit-from range-edit-ins range-edit-select range-edit-to range-edit?
             selection-count selection-drop selection-range-at selection-select-matches selection-set-main selection-strings selection-update
             text-find-all state-styled-text styled-text styled-text? struct:styled-text styled-text-string styled-text-properties styled-text-effects
             styled-text-join styled-text-keys styled-text-plain? styled-text-property? styled-text-split html->styled-text styled-text->html
             rtf->styled-text styled-text->rtf change-places empty-rangeset ent ent? ent-from ent-to ent-value list->rangeset rangeset->list
             rangeset-at rangeset-insert rangeset-map rangeset-overlapping rangeset-remove-starting rangeset? sorted-list->rangeset)
 (contract-out
  ;; text storage (rope.rkt)
  [bytes->rope (->* (bytes?) (#:invalid (or/c 'replace 'error)) rope?)]
  [empty-rope rope?]
  [rope->bytes (-> rope? bytes?)]
  [rope->string (-> rope? string?)]
  [rope-append (-> rope? rope? rope?)]
  [rope-byte-length (-> rope? at/c)]
  [rope-char-ref (-> rope? at/c char?)]
  [rope-chunk-max (parameter/c (and/c exact-integer? (>=/c 16)))]
  [rope-chunk-min (-> exact-positive-integer?)]
  [rope-chunks (-> rope? list?)]
  [rope-delete (-> rope? at/c at/c rope?)]
  [rope-depth (-> rope? at/c)]
  [rope-insert (-> rope? at/c string? rope?)]
  [rope-invariant-errors (-> rope? list?)]
  [rope-leaf-count (-> rope? at/c)]
  [rope-length (-> rope? at/c)]
  [rope-line->offset (-> rope? exact-positive-integer? at/c)]
  [rope-line-count (-> rope? exact-positive-integer?)]
  [rope-line-end (-> rope? exact-positive-integer? at/c)]
  [rope-line-string (-> rope? exact-positive-integer? string?)]
  [rope-lines-in (-> rope? at/c at/c list?)]
  [rope-offset->byte (-> rope? at/c at/c)]
  [rope-offset->line (-> rope? at/c exact-positive-integer?)]
  [rope-ref-string (-> rope? at/c at/c string?)]
  [rope-replace (-> rope? at/c at/c string? rope?)]
  [rope-shared-ends (-> rope? rope? (values at/c at/c))]
  [rope? (-> any/c boolean?)]
  [string->rope (-> string? rope?)]
  ;; a change of any kind of data (change.rkt)
  [change-apply (-> change? any/c (values any/c change?))]
  [change-compose (->* (change? change?) ((or/c change? #f)) (or/c change? #f))]
  [change-depends? (-> change? change? boolean?)]
  [change-empty? (-> change? boolean?)]
  [change-joins? (-> change? change? boolean?)]
  [change-map-selection (-> change? any/c any/c)]
  [change-rebase (->* (change? change?) ((or/c change? #f)) (values (or/c change? #f) (or/c change? #f)))]
  [change? (-> any/c boolean?)]
  ;; change sets (changes.rkt)
  [changes (-> at/c (listof (list/c at/c at/c string?)) changes?)]
  [changes-apply (-> changes? rope? rope?)]
  [changes-between (-> rope? rope? changes?)]
  [changes-compose (-> changes? changes? changes?)]
  [changes-compose* (-> at/c (listof changes?) changes?)]
  [changes-depend? (-> changes? changes? boolean?)]
  [changes-empty (-> at/c changes?)]
  [changes-empty? (-> changes? boolean?)]
  [changes-invert (-> changes? rope? changes?)]
  [changes-length (-> changes? at/c)]
  [changes-map-pos (->* (changes? at/c) (#:side (or/c 'before 'after)) at/c)]
  [changes-new-length (-> changes? at/c)]
  [changes-rebase (-> changes? changes? (values changes? changes?))]
  [changes-replacements (-> changes? list?)]
  [changes-sections (-> changes? list?)]
  [changes-single (-> at/c at/c at/c string? changes?)]
  [changes-touches? (-> changes? at/c boolean?)]
  [changes? (-> any/c boolean?)]
  [struct rep ([del at/c] [ins string?] [ilen at/c])]
  ;; changes of lists, hashes and whole values (data-changes.rkt)
  [keyed-change (->* () () #:rest (listof keyed-change?) change?)]
  [keyed-change? (-> any/c boolean?)]
  [keyed-remove (-> (non-empty-listof any/c) change?)]
  [keyed-set (-> (non-empty-listof any/c) any/c change?)]
  [list-change (-> at/c list? change?)]     ; it says itself what is wrong with an item
  [list-change? (-> any/c boolean?)]
  [list-changes-between (-> list? list? change?)]
  [list-splice (-> list? at/c at/c list? change?)]
  [parts-change (->* () () #:rest (listof (or/c change? #f)) change?)]
  [parts-change? (-> any/c boolean?)]
  [value-change (-> any/c any/c change?)]
  [value-change? (-> any/c boolean?)]
  ;; markers and selections (markers.rkt)
  [caret (-> at/c sel-range?)]
  [empty-marker-set marker-set?]
  [make-selection (->* ((non-empty-listof sel-range?)) (at/c) selection?)]
  [struct marker ([pos at/c] [side (or/c 'before 'after)])]
  [marker-map (-> marker? changes? marker?)]
  [marker-set->list (-> marker-set? list?)]
  [marker-set-add (->* (marker-set? any/c at/c) (#:side (or/c 'before 'after)) marker-set?)]
  [marker-set-count (-> marker-set? at/c)]
  [marker-set-map (-> marker-set? changes? marker-set?)]
  [marker-set-position (-> marker-set? any/c (or/c at/c #f))]
  [marker-set-ref (-> marker-set? any/c (or/c marker? #f))]
  [marker-set-remove (-> marker-set? any/c marker-set?)]
  [marker-set? (-> any/c boolean?)]
  [struct sel-range ([anchor at/c] [head at/c])]
  [sel-range-empty? (-> sel-range? boolean?)]
  [sel-range-from (-> sel-range? at/c)]
  [sel-range-to (-> sel-range? at/c)]
  [selection-add (-> selection? sel-range? selection?)]
  [selection-cursor (-> at/c selection?)]
  [selection-length-ok? (-> selection? at/c boolean?)]
  [selection-main (-> selection? sel-range?)]
  [selection-main-index (-> selection? at/c)]
  [selection-map (-> selection? changes? selection?)]
  [selection-ranges (-> selection? pair?)]
  [selection-single (->* (at/c) (at/c) selection?)]
  [selection? (-> any/c boolean?)]
  ;; text properties (properties.rkt)
  [empty-property-set property-set?]
  [property-set->list (-> property-set? list?)]
  [property-set-at (-> property-set? at/c hash?)]
  [property-set-count (-> property-set? at/c)]
  [property-set-in (-> property-set? at/c at/c list?)]
  [property-set-map (-> property-set? changes? property-set?)]
  [property-set-paste (-> property-set? at/c (listof (list/c at/c at/c any/c any/c)) property-set?)]
  [property-set-put (-> property-set? at/c at/c any/c any/c property-set?)]
  [property-set-remove (-> property-set? at/c at/c any/c property-set?)]
  [property-set-slice (-> property-set? at/c at/c list?)]
  [property-set? (-> any/c boolean?)]
  ;; decorations (decorations.rkt)
  [struct decoration ([kind (or/c 'mark 'replace 'widget 'line)] [from at/c] [to at/c] [spec any/c] [side (or/c 'before 'after #f)])]
  [decoration-line (-> at/c any/c decoration?)]
  [decoration-mark (-> at/c at/c any/c decoration?)]
  [decoration-replace (->* (at/c at/c) (any/c) decoration?)]
  [decoration-set (->* () ((listof decoration?)) decoration-set?)]
  [decoration-set->list (-> decoration-set? list?)]
  [decoration-set-add (->* (decoration-set?) () #:rest (listof decoration?) decoration-set?)]
  [decoration-set-count (-> decoration-set? at/c)]
  [decoration-set-depth (-> decoration-set? at/c)]
  [decoration-set-filter (-> decoration-set? (procedure-arity-includes/c 1) decoration-set?)]
  [decoration-set-invariant-errors (-> decoration-set? list?)]
  [decoration-set-map (-> decoration-set? changes? decoration-set?)]
  [decoration-set-remove-starting (-> decoration-set? at/c at/c (values decoration-set? list?))]
  [decoration-set? (-> any/c boolean?)]
  [decoration-widget (->* (at/c any/c) (#:side (or/c 'before 'after)) decoration?)]
  [decorations-in (-> decoration-set? at/c at/c list?)]
  [decorations-on-line (-> decoration-set? rope? exact-positive-integer? list?)]
  [empty-decoration-set decoration-set?]
  ;; editor states and transactions (state.rkt)
  [add-to-history-annotation annotation-type?]
  [annotation-type (-> any/c annotation-type?)]
  [annotation-type? (-> any/c boolean?)]
  [apply-transaction (-> editor-state? transaction? editor-state?)]
  [decoration-provider (-> any/c (procedure-arity-includes/c 1) decoration-provider?)]
  [decoration-provider? (-> any/c boolean?)]
  [editor-state-length (-> editor-state? at/c)]
  [editor-state-properties (-> editor-state? property-set?)]
  [editor-state-selection (-> editor-state? selection?)]
  [editor-state-string (-> editor-state? string?)]
  [editor-state-text (-> editor-state? rope?)]
  [editor-state? (-> any/c boolean?)]
  [effect (-> effect-type? any/c effect?)]
  [effect-map (-> effect? changes? (or/c effect? #f))]
  [effect-of? (-> effect? effect-type? boolean?)]
  [effect-type (->* (any/c) (#:map (or/c #f (procedure-arity-includes/c 2))) effect-type?)]
  [effect-type? (-> any/c boolean?)]
  [effect-value (-> effect? any/c)]
  [effect? (-> any/c boolean?)]
  [group-annotation annotation-type?]
  [history-boundary-transaction (-> editor-state? transaction?)]
  [history-extension (->* () (#:group-ms real? #:queues (non-empty-listof undo-queue?) #:limit (or/c exact-positive-integer? #f)) state-field?)]
  [history-field state-field?]
  [label-annotation annotation-type?]
  [make-editor-state (->* () ((or/c rope? string? bytes?) #:selection (or/c selection? #f) #:properties property-set? #:extensions list?) editor-state?)]
  [make-transaction (->* (editor-state?) (#:changes (or/c changes? (listof (list/c at/c at/c string?))) #:selection (or/c selection? #f) #:effects (listof effect?) #:annotations (listof (cons/c annotation-type? any/c))) transaction?)]
  [redo-transaction (->* (editor-state?) ((or/c at/c #f) #:queue (or/c undo-queue? #f)) (or/c transaction? #f))]
  [relies-on-annotation annotation-type?]
  [remove-property-effect effect-type?]
  [set-property-effect effect-type?]
  [source-annotation annotation-type?]
  [author-annotation annotation-type?]
  [state-decorations (-> editor-state? list?)]
  [state-decorations-in (-> editor-state? at/c at/c list?)]
  [state-dispatch (-> editor-state? transaction? (or/c editor-state? #f))]
  [state-dispatch/filtered (-> editor-state? transaction? (values (or/c editor-state? #f) (or/c transaction? #f)))]
  [state-field (->* (any/c #:init any/c #:update (procedure-arity-includes/c 3)) () state-field?)]
  [state-field-name (-> state-field? any/c)]
  [state-field-ref (-> editor-state? state-field? any/c)]
  [state-field? (-> any/c boolean?)]
  [state-filter (-> editor-state? transaction? (or/c transaction? #f))]
  [state-history (-> editor-state? history?)]
  [state-past (-> editor-state? stream?)]
  [state-reconfigure (-> editor-state? list? editor-state?)]
  [state-undo-plan (->* (editor-state? at/c) (#:dependents (or/c 'with 'only 'refuse)) (or/c undo-plan? #f))]
  [time-annotation annotation-type?]
  [transaction-annotation (->* (transaction? annotation-type?) (any/c) any/c)]
  [transaction-changes (-> transaction? changes?)]
  [transaction-doc-changed? (-> transaction? boolean?)]
  [transaction-effects (-> transaction? list?)]
  [transaction-filter (-> any/c (procedure-arity-includes/c 2) transaction-filter?)]
  [transaction-filter? (-> any/c boolean?)]
  [transaction-listener (-> any/c (procedure-arity-includes/c 3) transaction-listener?)]
  [transaction-listener? (-> any/c boolean?)]
  [transaction-new-selection (-> transaction? selection?)]
  [transaction-selection (-> transaction? (or/c selection? #f))]
  [transaction-start (-> transaction? editor-state?)]
  [transaction-with-selection (-> transaction? selection? transaction?)]
  [transaction? (-> any/c boolean?)]
  [undo-at-transaction (->* (editor-state? at/c) (#:dependents (or/c 'with 'only 'refuse) #:source any/c) (or/c transaction? #f))]
  [undo-transaction (->* (editor-state?) (#:queue (or/c undo-queue? #f)) (or/c transaction? #f))]
  [user-event-annotation annotation-type?]
  ;; several selections (multi.rkt)
  [multi-edit (-> at/c selection? (listof (or/c range-edit? (list/c at/c at/c string?) #f)) (values changes? selection?))]
  [multi-insert-transaction (->* (editor-state? (or/c string? (listof string?))) (#:annotations (listof (cons/c annotation-type? any/c))) transaction?)]
  [multi-transaction (->* (editor-state? (procedure-arity-includes/c 2)) (#:effects (listof effect?) #:annotations (listof (cons/c annotation-type? any/c))) transaction?)]
  [range-edit (->* (at/c at/c string?) (#:select (or/c 'end 'start 'select)) range-edit?)]
  [range-edit-from (-> range-edit? at/c)]
  [range-edit-ins (-> range-edit? string?)]
  [range-edit-select (-> range-edit? (or/c 'end 'start 'select))]
  [range-edit-to (-> range-edit? at/c)]
  [range-edit? (-> any/c boolean?)]
  [selection-count (-> selection? exact-positive-integer?)]
  [selection-drop (-> selection? at/c selection?)]
  [selection-range-at (-> selection? at/c (or/c at/c #f))]
  [selection-select-matches (->* (rope? string?) (#:near at/c #:case-sensitive? any/c #:whole-word? any/c #:within (or/c (cons/c at/c at/c) #f)) (or/c selection? #f))]
  [selection-set-main (-> selection? at/c selection?)]
  [selection-strings (-> rope? selection? list?)]
  [selection-update (-> selection? (procedure-arity-includes/c 2) selection?)]
  [text-find-all (->* (rope? string?) (#:case-sensitive? any/c #:whole-word? any/c #:within (or/c (cons/c at/c at/c) #f)) list?)]
  ;; styled text (styled-text.rkt)
  [state-styled-text (-> editor-state? at/c at/c styled-text?)]
  [struct styled-text ([string string?] [properties list?])]
  [styled-text-effects (-> styled-text? at/c list?)]
  [styled-text-join (->* ((listof styled-text?)) (string?) styled-text?)]
  [styled-text-keys (listof symbol?)]
  [styled-text-plain? (-> styled-text? boolean?)]
  [styled-text-property? (-> any/c any/c boolean?)]
  [styled-text-split (-> styled-text? list?)]
  ;; what other programs copy: HTML (html.rkt)
  [html->styled-text (->* (string?) (#:rich? boolean?) (or/c #f styled-text?))]
  [styled-text->html (-> styled-text? string?)]
  ;; and RTF (rtf.rkt)
  [rtf->styled-text (->* (string?) (#:rich? boolean?) (or/c #f styled-text?))]
  [styled-text->rtf (-> styled-text? string?)]
  ;; where a change is (document-changes.rkt)
  [change-places (-> change? list?)]
  ;; the interval tree (rangeset.rkt)
  [empty-rangeset rangeset?]
  [struct ent ([from at/c] [to exact-integer?] [value any/c])]
  [list->rangeset (-> (listof ent?) rangeset?)]
  [rangeset->list (-> rangeset? list?)]
  [rangeset-at (-> rangeset? at/c (values (or/c ent? #f) (or/c at/c #f)))]
  [rangeset-insert (-> rangeset? ent? rangeset?)]
  [rangeset-map (-> rangeset? changes? (procedure-arity-includes/c 3) rangeset?)]
  [rangeset-overlapping (-> rangeset? at/c at/c list?)]
  [rangeset-remove-starting (-> rangeset? at/c at/c (values rangeset? list?))]
  [rangeset? (-> any/c boolean?)]
  [sorted-list->rangeset (-> (listof ent?) rangeset?)]))
