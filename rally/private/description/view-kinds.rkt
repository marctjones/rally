#lang racket/base
;; The closed vocabulary of views as data (layer 4; docs/DESIGN.md §11, C3; rally #127, #128, #407): ten
;; kinds, each over an element type. A kind's properties are read from the type's property table
;; (define-element), so a description cannot drift from the constructor. What a table's property is
;; in a description follows from the table too:
;;
;;   a callback (its contract takes a procedure, not just any value)   the id of an event, a symbol
;;   #:incomparable (a painter)                                        not in descriptions
;;   anything else                                                     plain data its contract accepts
;;
;; A description says what is shown and the theme says how, so the look properties are left out;
;; #:style-class picks among the theme's looks. A kind adds a few properties of its own, for what a
;; constructor takes as an object (a list's source is #:items here).
;;
;; describe.rkt reads this module while it compiles, to write the constructors; the renderer
;; (description/description-view.rkt) reads it as it runs, to check a description.
(require racket/contract/base racket/list
         "../tree/element.rkt" "../tree/view-values.rkt" "../tree/property.rkt" "../mechanisms/layout.rkt" "../tree/action.rkt" (only-in "../tree/keys.rkt" key-spec/c) "../drawing/icon.rkt" "../paint-kit/base.rkt"
         "../elements/text.rkt" "../elements/button.rkt" "../elements/text-field.rkt" "../elements/list-view.rkt"
         "../elements/text-view.rkt" "../elements/grid-view.rkt" "../mechanisms/cell-look.rkt")
(provide
 (contract-out
  [view-kinds (listof symbol?)]
  [kind-type (-> symbol? element-type?)]
  [kind-content (-> symbol? (or/c #f symbol?))]        ; the property a first argument gives
  [kind-children? (-> symbol? boolean?)]
  [kind-properties (-> symbol? (listof property-spec?))]
  [callback-property? (-> property-spec? boolean?)]
  [choice-pair/c flat-contract?]
  [check-view (-> any/c description?)]
  ;; v checked, with a number for how much it holds: characters, styled ranges and cells
  [weigh-view (-> any/c (struct/c checked description? exact-nonnegative-integer?))])
 (struct-out checked))

(struct kind (type* content* children?* own omit))

;; What no description gives: how things look, and what only the element's own code can use.
(define everywhere-omitted
  (append (map property-spec-name look-properties)
          '(theme scale style look-from cursor drag drop clip-children? context-menu)))

(define choice-pair/c (cons/c plain-data? string?))
(define items/c (listof item?))
(define columns/c (non-empty-listof (or/c string? column/c)))

;; rows of heights of their own need a procedure, or #:row's elements, so a description gives one height or none
(define (some-of? v all) (and (pair? v) (list? v) (andmap (lambda (x) (and (memq x all) #t)) v)))
(define (id-or-false? v) (or (not v) (symbol? v)))
(define (drag-ok? d)
  (and (drag-description? d)
       (string-or-false? (drag-description-text d)) (string-or-false? (drag-description-html d))
       (list? (drag-description-files d)) (andmap path-string? (drag-description-files d))
       (or (drag-description-text d) (drag-description-html d) (pair? (drag-description-files d)) (drag-description-value d)) #t
       (some-of? (drag-description-actions d) '(move copy)) (id-or-false? (drag-description-on-end d))))
(define (row-drag-ok? d)
  (and (row-drag-description? d) (symbol? (row-drag-description-tag d))
       (some-of? (row-drag-description-actions d) '(move copy)) (id-or-false? (row-drag-description-on-end d))))
(define (drop-ok? d)
  (and (drop-description? d) (symbol? (drop-description-id d))
       (let ([takes (drop-description-takes d)])
         (and (pair? takes) (list? takes)
              (for/and ([t (in-list takes)])
                (or (and (memq t '(text html rtf files value)) #t)
                    (and (list? t) (= (length t) 2) (eq? (car t) 'value) (symbol? (cadr t)))))))
       (some-of? (drop-description-actions d) '(move copy)) (some-of? (drop-description-places d) '(before on after))))
(define (string-or-false? v) (or (not v) (string? v)))

(define natural? exact-nonnegative-integer?)
(define track/c (real-in 1 10000))                ; a column's width
(define event? (or/c #f procedure?))             ; what a description gives an event's id for, as for a callback of the element's own
(define editor-own
  (properties [text "" #:contract string?] [version #f #:contract (or/c #f natural?)] [edit 0 #:contract natural?]
              [styles '() #:contract list?] [line-numbers? #f #:contract boolean?]
              [measure #f #:contract (or/c #f (real-in 1 10000))] [lines #f #:contract (or/c #f (integer-in 1 1000))]
              [line-spacing 1.25 #:contract (real-in 1 10)]
              [on-change #f #:contract event?] [on-select #f #:contract event?]))
(define grid-own
  (properties [cells '() #:contract list?] [version 0 #:contract natural?] [edit 0 #:contract natural?]
              [rows 0 #:contract (integer-in 0 (hash-ref description-limits 'rows))]
              [columns 0 #:contract (integer-in 0 (hash-ref description-limits 'columns))]
              [column-names '() #:contract (listof string?)]
              [column-width 100 #:contract track/c]
              [column-widths (hash) #:contract (and/c immutable? (hash/c natural? track/c #:flat? #t))]
              [row-height #f #:contract (or/c #f 'content (real-in 4 2000))]
              [frozen-rows 0 #:contract (integer-in 0 100)] [frozen-columns 0 #:contract (integer-in 0 100)]
              ;; (row column end-row end-column), as grid-source.rkt's grid-selection
              [selection #f #:contract (or/c #f (list/c natural? natural? natural? natural?))]
              [on-need #f #:contract event?]))

;; What an element takes as procedures and a description gives as data (rally #249), for every kind.
(define drag-own (properties [drag #f #:contract (or/c #f drag-ok?)] [drop #f #:contract (or/c #f drop-ok?)]))
(define list-own (properties [drag-row #f #:contract (or/c #f row-drag-ok?)] [drop-row #f #:contract (or/c #f drop-ok?)]
                              [items '() #:contract items/c] [actions '() #:contract (listof action-data?)]
                             [row-height #f #:contract (or/c #f (>/c 0))]
                             ;; the set of the rows chosen, as a list: a set is no plain data
                             [selected-keys '() #:contract (listof plain-data?)]))
(define kinds
  (hasheq
   'row (kind stack-type #f #t drag-own '(orientation))
   'column (kind stack-type #f #t drag-own '(orientation))
   'text (kind text-type 'text #f drag-own '())
   'button (kind button-type 'label #f
                 (append drag-own (properties [label #f #:contract (or/c #f string?)] [icon #f #:contract (or/c #f icon-name?)]))
                 ;; the last three are how a control made of a button describes itself
                 '(center? actions value expanded?))
   ;; kind 'text takes a string, 'number a real, 'check a boolean and 'choice one of the choices' values
   'field (kind text-field-type 'value #f
                (append drag-own (properties [value #f #:contract plain-data?] [label #f #:contract (or/c #f string?)]
                            [kind 'text #:contract (or/c 'text 'number 'check 'choice)]
                            [choices '() #:contract (listof choice-pair/c)]))
                ;; procedures that answer, which no event's id can stand for
                '(format parse validate on-problem on-step range on-edit suggestions))
   ;; only a table has headings to sort by
   'list (kind list-view-type 'items #f (append drag-own list-own) '(source columns sorted on-sort))
   'table (kind list-view-type 'items #f
                (append drag-own list-own (properties [columns '("") #:contract columns/c])) '(source expanded on-expand))
   'form (kind grid-type #f #t drag-own '(columns rows))
   ;; a text of several lines. What takes a procedure, or a value that is no plain data, is named here
   'editor (kind text-view-type 'text #f editor-own
                 '(document change decorations keymap gutter styled? on-gutter on-selection on-scroll zoom on-zoom pages on-pages completions overlay))
   ;; on-edit is of emptying too; what an answer would have to be waited for is left out
   'grid (kind grid-view-type 'cells #f grid-own
               '(source on-clear on-row-resize on-column-move column-menu on-row-add on-scroll on-draft on-key drag-cells drop-cells))))
(define view-kinds '(row column text button field list table form editor grid))

(define (kind-of k) (hash-ref kinds k (lambda () (raise-argument-error 'view-kind (format "one of ~a" view-kinds) k))))
(define (kind-type k) (kind-type* (kind-of k)))
(define (kind-content k) (kind-content* (kind-of k)))
(define (kind-children? k) (kind-children?* (kind-of k)))

;; k's properties, by name: its own, then the type's that a description can give.
(define property-tables
  (for/hasheq ([(name k) (in-hash kinds)])
    (define omitted (append (map property-spec-name (kind-own k)) (kind-omit k) everywhere-omitted))
    (values name
            (for/hasheq ([p (in-list (append (kind-own k)
                                             (for/list ([p (in-list (type-properties (kind-type* k)))]
                                                        #:when (property-spec-comparable? p)
                                                        #:unless (memq (property-spec-name p) omitted))
                                               p)))])
              (values (property-spec-name p) p)))))
(define (kind-properties k)
  (kind-of k)
  (sort (hash-values (hash-ref property-tables k)) symbol<? #:key property-spec-name))

;; A property that holds a procedure and nothing like an arbitrary value.
(struct anything ())
;; Not one that computes part of the view (a list's #:row, which gives a row's element, and its #:drag-row, which
;; gives what a row drags): that is no event, and
;; a description, which holds no procedure and no element, has nothing to say of it.
(define view-functions '(row drag-row))
(define (callback-property? p)
  (and (property-accepts? p void) (not (property-accepts? p (anything))) (not (memq (property-spec-name p) view-functions))))
;; ---- checking ---------------------------------------------------------------------------------------

;; v, when it is a description Rally can draw; else an error that says where it is wrong. The whole of
;; it is checked before any of it is drawn, so a bad one changes nothing.
(define (check-view v) (checked-view (weigh-view v)))
(struct checked (view weight))
;; What was counted so far, and the cell styles met. A limit is for the description and not for one part of it, since a
;; description may have any number of parts.
(struct tally ([characters #:mutable] [ranges #:mutable] [cells #:mutable] [blocks #:mutable] looks))
(define (weigh-view v)
  (define counted (tally 0 0 0 0 (make-hash)))
  (check-tree v counted)
  (checked v (+ (tally-characters counted) (tally-ranges counted) (tally-cells counted))))
(define (check-tree v counted)
  (let check ([v v] [where '()])
    (unless (description? v) (wrong-at where "not a view description" v))
    (define k (description-kind v))
    (unless (memq k view-kinds) (wrong-at where "not a kind of view" k))
    (let ([where (cons (if (description-key v) (list k (description-key v)) k) where)])
      (define (wrong what given) (wrong-at where what given))
      (unless (plain-data? (description-key v)) (wrong "a key must be plain data" (description-key v)))
      (define given (description-properties v))
      (unless (and (hash? given) (immutable? given)) (wrong "the properties must be an immutable hash" given))
      (define table (hash-ref property-tables k))
      (for ([(name x) (in-hash given)])
        (define p (hash-ref table name (lambda () (wrong (format "no property ~a" name) x))))
        (unless (value-ok? p x) (wrong (format "not a value for #:~a" name) x)))
      (define children (description-children v))
      (unless (and (list? children) (or (null? children) (kind-children? k))) (wrong "it takes no such children" children))
      (for ([c (in-list children)])
        (check c where)
        (when (and (eq? k 'form) (not (eq? (description-kind c) 'field))) (wrong "a form's children are fields" c)))
      (define twice (check-duplicates (filter values (map description-key children))))
      (when twice (wrong "two children have one key" twice))
      (define item-twice (check-duplicates (item-keys (hash-ref given 'items '()))))
      (when item-twice (wrong "two items have one key" item-twice))
      (when (eq? k 'field) (check-field given wrong))
      (when (eq? k 'editor) (check-editor given wrong counted))
      (when (eq? k 'grid) (check-grid given wrong counted))
      ;; the list would refuse it when it is laid out, after the last good view is gone
      (when (and (eq? (hash-ref given 'selection 'one) 'many) (memq (hash-ref given 'role #f) one-row-roles))
        (wrong "a list with this role chooses one row, not many" (hash-ref given 'role))))))

(define (wrong-at where what given)
  (raise-arguments-error 'description what "in" (reverse where) "given" given))

(define (value-ok? p x)
  (cond
    [(callback-property? p) (or (not x) (symbol? x))]
    [(not (and (plain-data? x) (finite? p x))) #f]
    [else
     (case (property-spec-name p)
       ;; the table's hash holds actions; a description's holds their ids
       [(keys) (and (hash? x) (for/and ([(k id) (in-hash x)]) (and (key-spec? k) (symbol? id))))]
       [(items) (and (list? x) (andmap item-ok? x))]
       [(actions) (and (list? x) (andmap action-ok? x))]
       [else (property-accepts? p x)])]))
(define one-row-roles '(menu tab-list list-box))
(define key-spec? (flat-contract-predicate key-spec/c))
(define shortcut? (flat-contract-predicate shortcut/c))
;; A size that is not finite would have no box to draw: only a maximum may be infinite.
(define (finite? p x)
  (or (not (flonum? x)) (< -inf.0 x +inf.0)
      (and (eqv? x +inf.0) (memq (property-spec-name p) '(max-width max-height)) #t)))

(define (item-ok? i)
  (and (item? i) (string? (item-label i))
       (list? (item-cells i)) (andmap string? (item-cells i))
       (string-or-false? (item-detail i)) (string-or-false? (item-text i))
       (or (not (item-icon i)) (icon-name? (item-icon i))) (boolean? (item-enabled? i))
       (list? (item-children i)) (andmap item-ok? (item-children i))))
(define (action-ok? a)
  (and (action-data? a) (symbol? (action-data-id a)) (string? (action-data-title a))
       (list? (action-data-keys a)) (andmap shortcut? (action-data-keys a)) (boolean? (action-data-enabled? a))
       (let ([c (action-data-checked? a)]) (or (eq? c 'none) (boolean? c)))
       (let ([i (action-data-icon a)]) (or (not i) (icon-name? i)))))
;; Adds to one of the tally's counts, by its limit's name.
(define (count! counted what n wrong)
  (define-values (get set)
    (case what
      [(characters) (values tally-characters set-tally-characters!)]
      [(styled-ranges) (values tally-ranges set-tally-ranges!)]
      [(cells) (values tally-cells set-tally-cells!)]))
  (define all (+ n (get counted)))
  (when (> all (hash-ref description-limits what))
    (wrong (format "a description holds at most ~a ~a, all its parts together" (hash-ref description-limits what) what) all))
  (set counted all))

(define (check-editor given wrong counted)
  (define end (string-length (hash-ref given 'text "")))
  (count! counted 'characters end wrong)
  (when (and (hash-ref given 'on-change #f) (not (hash-ref given 'version #f)))
    (wrong "an editor with #:on-change, which can be typed in, needs a #:version" #f))
  (define styles (hash-ref given 'styles '()))
  (count! counted 'styled-ranges (length styles) wrong)
  (for ([s (in-list styles)])
    (unless (and (list? s) (= (length s) 3) (natural? (car s)) (natural? (cadr s)) (symbol? (caddr s)) (< (car s) (cadr s)) (<= (cadr s) end))
      (wrong "a style is (from to name), from before to and both in the text" s))))

(define (check-grid given wrong counted)
  (define rows (hash-ref given 'rows 0)) (define columns (hash-ref given 'columns 0))
  (define names (hash-ref given 'column-names '()))
  (when (> (length names) columns) (wrong "there are more column names than columns" (length names)))
  (for ([n (in-list names)]) (count! counted 'characters (string-length n) wrong))
  (for ([c (in-hash-keys (hash-ref given 'column-widths (hash)))]) (unless (< c columns) (wrong "a width for a column that there is not" c)))
  (define blocks (hash-ref given 'cells '()))
  (set-tally-blocks! counted (+ (tally-blocks counted) (length blocks)))
  (when (> (tally-blocks counted) (hash-ref description-limits 'blocks))
    (wrong (format "a description holds at most ~a blocks of cells" (hash-ref description-limits 'blocks)) (tally-blocks counted)))
  (for ([b (in-list blocks)])
    (unless (and (list? b) (= (length b) 3) (natural? (car b)) (natural? (cadr b)) (list? (caddr b)) (andmap list? (caddr b)))
      (wrong "a block of cells is (top left rows), its rows lists of cells" b))
    (define-values (top left lines) (apply values b))
    (unless (<= (+ top (length lines)) rows) (wrong "a block of cells goes past the last row" (list top left)))
    (for ([line (in-list lines)])
      (define n (length line))
      (unless (<= (+ left n) columns) (wrong "a block of cells goes past the last column" (list top left)))
      (count! counted 'cells (max n 1) wrong)       ; a row of none is work too
      (for ([c (in-list line)])
        (unless (cell-ok? c counted wrong) (wrong "not a cell" c))
        (count! counted 'characters (string-length (if (string? c) c (cell-data-text c))) wrong)))))
(define (cell-ok? c counted wrong)
  (or (string? c)
      (and (cell-data? c) (string? (cell-data-text c)) (memq (cell-data-kind c) '(plain header row-header section))
           (memq (cell-data-align c) '(start center end)) (boolean? (cell-data-editable? c))
           (or (not (cell-data-style c)) (look-ok? (cell-data-style c) counted wrong)) #t)))
;; Each style once: a table has few, whatever the number of its cells.
(define (look-ok? style counted wrong)
  (define looks (tally-looks counted))
  (hash-ref! looks style
             (lambda ()
               (when (>= (hash-count looks) (hash-ref description-limits 'cell-styles))
                 (wrong (format "a description has at most ~a different cell styles" (hash-ref description-limits 'cell-styles)) style))
               (and (data->cell-style style) #t))))

(define (item-keys items)
  (for/fold ([acc '()]) ([i (in-list items)]) (cons (item-key i) (append (item-keys (item-children i)) acc))))

(define (check-field given wrong)
  (define v (hash-ref given 'value #f))
  (define fits?
    (case (hash-ref given 'kind 'text)
      [(text) (or (not v) (string? v))]
      [(number) (or (not v) (rational? v))]
      [(check) (boolean? v)]
      [(choice) (or (not v) (assoc v (hash-ref given 'choices '())))]))
  (unless fits? (wrong "not a value for this kind of field" v)))
