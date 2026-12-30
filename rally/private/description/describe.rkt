#lang racket/base
;; Views as data (layer 4; docs/DESIGN.md §11, C3; rally #127, #128): a view described by a tree of
;; immutable values, which description/description-view.rkt draws. Code that must not hold elements or
;; procedures of the application (a confined extension, one in its own place) shows a view this way.
;;
;;   (column/data #:gap 8
;;     (field/data name #:label "Name" #:key 'name #:on-change 'renamed)
;;     (list/data (list (item 1 "Inbox") (item 2 "Sent")) #:key 'boxes #:on-select 'chosen)
;;     (button/data "Save" #:action 'save))
;;
;; The vocabulary is closed: row, column, text, button, field, list, table, form, editor and grid. A constructor takes
;; the keywords of the element of that name whose values are data. Where the element takes a callback the
;; description gives a symbol, and what happens comes back as a view-event with that id.
;;
;; The keywords are read from the elements' property tables (description/view-kinds.rkt) while this module
;; compiles. When it runs no element module is instantiated, so a place that only describes views
;; loads no drawing library. Values are checked against the elements' contracts where the view is drawn.
(require racket/contract/base (only-in racket/list flatten) "../tree/action.rkt" (only-in "../tree/keys.rkt" shortcut/c) (only-in "../drawing/icon.rkt" icon-name?) "../tree/view-values.rkt"
         "../tree/text-sides.rkt" "../mechanisms/cell-look.rkt" (only-in "../mechanisms/grid-source.rkt" cell-style?)      ; neither draws
         (for-syntax racket/base racket/syntax "view-kinds.rkt" "../tree/property.rkt"))
(define event-id/c (or/c #f symbol?))
;; Why something is off is data too, but not a step that it offers, which is a procedure
(define described-enabled/c (and/c enabled/c plain-data?))
(define actions/c (non-empty-listof (or/c 'move 'copy)))
(define natural/c exact-nonnegative-integer?)
(define properties/c (listof (list/c natural/c natural/c symbol? plain-data?)))
(define range/c (list/c natural/c natural/c natural/c natural/c))
(provide
 (contract-out
  [plain-data? (-> any/c boolean?)]
  [struct description ([kind symbol?] [key plain-data?] [properties (and/c hash? immutable? plain-data?)]
                     [children (listof description?)])
    #:omit-constructor]
  [item (->* (plain-data? string?)
             (#:cells (listof string?) #:detail (or/c #f string?) #:icon (or/c #f symbol?) #:enabled? described-enabled/c
              #:presents plain-data? #:text (or/c #f string?) #:children (listof item?))
             item?)]
  [item? (-> any/c boolean?)]
  [item-key (-> item? any/c)]
  [item-label (-> item? any/c)]
  [item-cells (-> item? any/c)]
  [item-detail (-> item? any/c)]
  [item-icon (-> item? any/c)]
  [item-enabled? (-> item? any/c)]
  [item-presents (-> item? any/c)]
  [item-text (-> item? any/c)]
  [item-children (-> item? any/c)]
  [action-data (->* (symbol? string?)
                    (#:keys (listof shortcut/c) #:enabled? described-enabled/c #:checked? (or/c 'none boolean?) #:icon (or/c #f icon-name?))
                    action-data?)]
  [action-data? (-> any/c boolean?)]
  [action-data-id (-> action-data? any/c)]
  [action-data-title (-> action-data? any/c)]
  [action-data-keys (-> action-data? any/c)]
  [action-data-enabled? (-> action-data? any/c)]
  [action-data-checked? (-> action-data? any/c)]
  [action-data-icon (-> action-data? any/c)]
  [drag-description (->* () (#:text (or/c #f string?) #:html (or/c #f string?) #:files (listof path-string?) #:value plain-data?
                             #:actions actions/c #:on-end event-id/c)
                         drag-description?)]
  [drag-description? (-> any/c boolean?)]
  [row-drag-description (->* (symbol?) (#:actions actions/c #:on-end event-id/c) row-drag-description?)]
  [row-drag-description? (-> any/c boolean?)]
  [drop-description (->* (symbol? (non-empty-listof (or/c 'text 'html 'rtf 'files 'value (list/c 'value symbol?))))
                         (#:actions actions/c #:places (non-empty-listof (or/c 'before 'on 'after)))
                         drop-description?)]
  [drop-description? (-> any/c boolean?)]
  [struct dropped ([form (or/c 'text 'html 'rtf 'files 'value)] [value plain-data?] [action (or/c 'move 'copy)]
                   [row plain-data?] [place (or/c #f 'before 'on 'after)])]
  ;; an editor's and a grid's (rally #407)
  [struct text-edited ([version natural/c] [number exact-positive-integer?] [replacements (listof list?)])]
  [struct rich-text-edited ([version natural/c] [number exact-positive-integer?] [replacements (listof list?)] [steps (listof list?)])]
  [struct text-selected ([version natural/c] [number natural/c] [from natural/c] [to natural/c])]
  [struct cells-edited ([version natural/c] [number exact-positive-integer?] [edits (listof (list/c range/c string?))])]
  [struct columns-moved ([version natural/c] [number exact-positive-integer?] [first natural/c] [last natural/c] [before natural/c])]
  [struct cells-dropped ([version natural/c] [number natural/c] [form (or/c 'text 'html 'rtf 'files 'value)] [value plain-data?] [action (or/c 'move 'copy)]
                         [place (or/c (list/c 'cell natural/c natural/c) (list/c 'before-row natural/c) (list/c 'before-column natural/c))])]
  [cell-data (->* (string?) (#:kind (or/c 'plain 'header 'row-header 'section) #:align (or/c 'start 'center 'end)
                             #:style (or/c #f cell-style? (and/c hash? immutable? plain-data?)) #:editable? boolean?)
                  cell-data?)]
  [cell-data? (-> any/c boolean?)]
  [cell-data-text (-> cell-data? any/c)]
  [cell-data-kind (-> cell-data? any/c)]
  [cell-data-align (-> cell-data? any/c)]
  [cell-data-style (-> cell-data? any/c)]
  [cell-data-editable? (-> cell-data? any/c)]
  ;; the author's side of a described editor's text
  [shared-text (->* () (string? #:properties properties/c) shared-text?)]
  [shared-text? (-> any/c boolean?)]
  [shared-text-string (-> shared-text? string?)]
  [shared-text-properties (-> shared-text? properties/c)]
  [shared-text-version (-> shared-text? natural/c)]
  [shared-text-held (-> shared-text? natural/c)]
  [shared-text-take (-> shared-text? (or/c text-edited? rich-text-edited?) shared-text?)]
  [shared-text-change (->* (shared-text? string?) (#:properties (or/c #f properties/c)) shared-text?)]
  [struct view-event ([id symbol?] [key plain-data?] [value plain-data?])]))

(define (item key label #:cells [cells '()] #:detail [detail #f] #:icon [icon #f] #:enabled? [enabled? #t]
              #:presents [presents #f] #:text [text #f] #:children [children '()])
  (item* key label cells detail icon enabled? presents text children))
(define (action-data id title #:keys [keys '()] #:enabled? [enabled? #t] #:checked? [checked? 'none] #:icon [icon #f])
  (action-data* id title keys enabled? checked? icon))

(define (cell-data text #:kind [kind 'plain] #:align [align 'start] #:style [style #f] #:editable? [editable? #t])
  (cell-data* text kind align (if (cell-style? style) (cell-style->data style) style) editable?))

(define unset (string->uninterned-symbol "unset"))
(define (drag-description #:text [text #f] #:html [html #f] #:files [files '()] #:value [value #f]
                          #:actions [actions '(move copy)] #:on-end [on-end #f])
  (drag-description* text html files value actions on-end))
(define (row-drag-description tag #:actions [actions '(move copy)] #:on-end [on-end #f])
  (row-drag-description* tag actions on-end))
(define (drop-description id takes #:actions [actions '(move copy)] #:places [places '(before after)])
  (drop-description* id takes actions places))
(define (describe kind key names given children)
  (description kind key
             (for/hasheq ([n (in-list names)] [v (in-list given)] #:unless (eq? v unset)) (values n v))
             (filter values (flatten children))))

;; One constructor for each kind, named kind/data: a keyword for each of its properties, its content
;; as an optional first argument, or its children as the rest.
(define-syntax (define-constructors stx)
  (define (constructor k)
    (define content (kind-content k))
    (define specs (for/list ([p (in-list (kind-properties k))] #:unless (eq? (property-spec-name p) content)) p))
    (define names (map property-spec-name specs))
    (with-syntax ([name (format-id stx "~a/data" k)]
                  [kind k]
                  [(id ...) (generate-temporaries names)]
                  [(prop ...) names]
                  [(kw ...) (for/list ([n (in-list names)]) (string->keyword (symbol->string n)))]
                  [(value/c ...) (for/list ([p (in-list specs)]) (if (callback-property? p) #'event-id/c #'plain-data?))])
      (with-syntax ([((arg ...) ...) #'((kw [id unset]) ...)]
                    [((dom ...) ...) #'((kw value/c) ...)])
        (cond
          [content
           #`(begin
               (provide (contract-out [name (->* () (plain-data? #:key plain-data? dom ... ...) description?)]))
               (define (name [content unset] #:key [key #f] arg ... ...)
                 (describe 'kind key '(#,content prop ...) (list content id ...) '())))]
          [else
           #`(begin
               (provide (contract-out [name (->* () (#:key plain-data? dom ... ...) #:rest (listof (or/c #f description? list?)) description?)]))
               (define (name #:key [key #f] arg ... ... . children)
                 (describe 'kind key '(prop ...) (list id ...) children)))]))))
  #`(begin #,@(map constructor view-kinds)))
(define-constructors)
