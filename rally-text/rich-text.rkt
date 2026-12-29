#lang racket/base
;; Rich text (rally #363): paragraphs with attributes, and tables, in one text with its properties. This is the module a
;; program requires; what it gives is made in paragraphs.rkt, tables.rkt and table-changes.rkt, where the choices are.
;;
;;   a rich text        a text and its property set, one value; an editor state's is state-rich-text
;;   a change of it     a change set and the properties it sets and takes off: it is applied, joined and undone through
;;                      gen:change (change.rkt), and is what an editor state's own undo records
;;   reading            text-paragraphs, text-table-at
;;   changing           set-paragraph-attributes, the commands of a table, and keep-tables-whole for every other edit
;;   the clipboard      rich-text-slice, table-cells-text, text->table, fit-styled-text, styled-text->string (table-text.rkt)
;;   an editor state    rich-text-extension and rich-text-transaction, which only carry these over
;;
;; Not part of main.rkt: these names are new and may still change, and three of them are only for a view. A program has the
;; others from rally/text or rally/editor (rally-tools/surface.rktd, rally #413); Rally's own modules from base/rich-text.rkt.
(require racket/contract/base
         "rope.rkt" "changes.rkt" "markers.rkt" "properties.rkt" "document-changes.rkt" "state.rkt" "styled-text.rkt"
         "paragraphs.rkt" "tables.rkt" "table-changes.rkt" "table-look.rkt" "table-text.rkt" "lists.rkt" (only-in "breaks.rkt" paragraph-keys paragraph-attribute?))

(define place/c exact-nonnegative-integer?)
(define hash/c* (and/c hash? immutable?))
(define change/c (or/c document-change? #f))
(define selection/c (or/c selection? #f))
(define side/c (or/c 'before 'after))
(define cell/c (or/c string? styled-text?))
(define kind/c (or/c 'paragraph 'cell-paragraph 'cell 'row 'table))
(define (looks/c key) (flat-named-contract key (lambda (v) (table-look-value? key v))))
(define widths/c (listof (or/c #f (and/c rational? positive?))))

(provide
 (contract-out
  ;; the value and its changes
  [rich-text? (-> any/c boolean?)]
  [rename document rich-text (-> rope? property-set? rich-text?)]
  [rename document-text rich-text-rope (-> rich-text? rope?)]
  [rename document-properties rich-text-properties (-> rich-text? property-set?)]
  [rename document-change? rich-text-change? (-> any/c boolean?)]
  [rename make-change rich-text-change (->* (changes?) ((listof pstep?)) document-change?)]
  [rename document-change-text rich-text-change-text (-> document-change? changes?)]
  [rename document-change-properties rich-text-change-steps (-> document-change? (listof pstep?))]
  [rename pstep? property-step? (-> any/c boolean?)]
  [rename make-step property-step (->* (place/c place/c any/c any/c) (boolean?) pstep?)]
  [rename pstep-from property-step-from (-> pstep? place/c)]
  [rename pstep-to property-step-to (-> pstep? place/c)]
  [rename pstep-key property-step-key (-> pstep? any/c)]
  [rename pstep-value property-step-value (-> pstep? any/c)]
  [rename pstep-put? property-step-put? (-> pstep? boolean?)]
  ;; paragraphs
  [paragraph-keys (listof symbol?)]
  [paragraph-attribute? (-> any/c any/c boolean?)]
  [text-paragraph? (-> any/c boolean?)]
  [text-paragraph-from (-> text-paragraph? place/c)]
  [text-paragraph-to (-> text-paragraph? place/c)]
  [text-paragraph-break (-> text-paragraph? (or/c place/c #f))]
  [text-paragraph-ends (-> text-paragraph? kind/c)]
  [text-paragraph-properties (-> text-paragraph? hash/c*)]
  [text-paragraph-attributes (-> text-paragraph? hash/c*)]
  [text-paragraphs (-> rich-text? place/c place/c (listof text-paragraph?))]
  [set-paragraph-attributes (-> rich-text? place/c place/c hash? (or/c document-change? #f))]
  [text-list-marker (-> rich-text? place/c (or/c #f string?))]
  ;; tables, read
  [text-table? (-> any/c boolean?)]
  [text-table-at (-> rich-text? place/c (or/c text-table? #f))]
  [text-table-from (-> text-table? place/c)]
  [text-table-to (-> text-table? place/c)]
  [text-table-break (-> text-table? (or/c place/c #f))]
  [text-table-properties (-> text-table? hash/c*)]
  [text-table-column-count (-> text-table? exact-positive-integer?)]
  [text-table-column-widths (-> text-table? widths/c)]
  [text-table-rows (-> text-table? (listof text-table-row?))]
  [text-table-cell-at (-> text-table? place/c (or/c text-table-cell? #f))]
  [text-table-cell-ref (-> text-table? exact-nonnegative-integer? exact-nonnegative-integer? text-table-cell?)]
  [text-table-cells-between (-> text-table? text-table-cell? text-table-cell? (listof text-table-cell?))]
  [text-table-row? (-> any/c boolean?)]
  [text-table-row-index (-> text-table-row? exact-nonnegative-integer?)]
  [text-table-row-from (-> text-table-row? place/c)]
  [text-table-row-to (-> text-table-row? place/c)]
  [text-table-row-break (-> text-table-row? (or/c place/c #f))]
  [text-table-row-properties (-> text-table-row? hash/c*)]
  [text-table-row-cells (-> text-table-row? (listof text-table-cell?))]
  [text-table-cell? (-> any/c boolean?)]
  [text-table-cell-row (-> text-table-cell? exact-nonnegative-integer?)]
  [text-table-cell-column (-> text-table-cell? exact-nonnegative-integer?)]
  [text-table-cell-row-span (-> text-table-cell? exact-positive-integer?)]
  [text-table-cell-column-span (-> text-table-cell? exact-positive-integer?)]
  [text-table-cell-from (-> text-table-cell? place/c)]
  [text-table-cell-to (-> text-table-cell? place/c)]
  [text-table-cell-break (-> text-table-cell? (or/c place/c #f))]
  [text-table-cell-properties (-> text-table-cell? hash/c*)]
  ;; tables, changed
  [keep-tables-whole (->* (rich-text? document-change?) (#:merged-cells? boolean?) (values document-change? changes?))]
  [table-text (->* ((non-empty-listof (non-empty-listof cell/c))) (#:column-widths (or/c widths/c #f) #:lines (or/c #f (looks/c 'table-lines)) #:margins (or/c #f (looks/c 'cell-margins))
                                                                         #:heading-rows place/c #:row-heights (listof (or/c #f (looks/c 'row-height)))
                                                                         #:indent (or/c #f (looks/c 'table-indent)) #:align (or/c #f (looks/c 'table-align))) styled-text?)]
  [insert-table (->* (rich-text? place/c styled-text?) (#:merged-cells? boolean?) (values change/c selection/c))]
  [paste-table-cells (->* (rich-text? place/c styled-text?) (#:merged-cells? boolean?) (values change/c selection/c))]
  [insert-page-break (-> rich-text? place/c place/c (values change/c selection/c))]
  [insert-paragraph-above-table (-> rich-text? place/c (values change/c selection/c))]
  [delete-table (-> rich-text? place/c (values change/c selection/c))]
  [insert-table-row (->* (rich-text? place/c) (#:where side/c) (values change/c selection/c))]
  [insert-table-column (->* (rich-text? place/c) (#:where side/c) (values change/c selection/c))]
  [delete-table-row (-> rich-text? place/c (values change/c selection/c))]
  [delete-table-column (-> rich-text? place/c (values change/c selection/c))]
  [merge-table-cells (->* (rich-text? place/c place/c) (#:merged-cells? boolean?) (values change/c selection/c))]
  [split-table-cell (-> rich-text? place/c (values change/c selection/c))]
  ;; the clipboard
  [rich-text-slice (-> rich-text? place/c place/c styled-text?)]
  [table-cells-text (-> rich-text? place/c place/c (or/c #f styled-text?))]
  [text->table (-> (or/c string? styled-text?) exact-positive-integer? (or/c #f styled-text?))]
  [fit-styled-text (-> rich-text? place/c styled-text? styled-text?)]
  [styled-text-table? (-> styled-text? boolean?)]
  [styled-text->string (-> styled-text? string?)]
  ;; an editor state
  [rename state-document state-rich-text (-> editor-state? rich-text?)]
  [rich-text-extension (->* () (#:no-merged-cells (or/c #f string?)) list?)]
  [state-merged-cells (-> editor-state? (or/c boolean? string?))]
  [rich-text-transaction (->* (editor-state? (or/c document-change? #f))
                              ((or/c selection? #f) #:annotations (listof (cons/c annotation-type? any/c)))
                              (or/c transaction? #f))]))

(define (rich-text? v) (document? v))
(define (make-step from to key value [put? #t])
  (unless (<= from to) (raise-arguments-error 'property-step "the range is not a range" "from" from "to" to))
  (pstep from to key (and put? value) put?))
(define (make-change text [steps '()])
  (for ([s (in-list steps)])
    (unless (<= (pstep-to s) (changes-new-length text))
      (raise-arguments-error 'rich-text-change "a step is not inside the text that the change gives" "step" s "length" (changes-new-length text))))
  (document-change text steps))

;; ---- an editor state ----------------------------------------------------------------------------------------

;; On a transaction whose change keeps tables whole by itself: the filter leaves it as it is.
(define kept-whole (annotation-type 'tables-kept-whole))

;; A change of the state's rich text as a transaction, #f for none. The filter lets it through as it is.
(define (rich-text-transaction s change [selection #f] #:annotations [annotations '()])
  (and change
       (make-transaction s #:changes (document-change-text change) #:selection selection #:effects (document-change-effects change)
                         #:annotations (append annotations (list (cons kept-whole #t))))))

;; For a state whose text is a rich one: keep-tables-whole for every transaction that is none of these and no undo or redo.
;; no-merged-cells: why the document cannot have any, for the person to read, or #f when it can.
;; The field says to a view that the text is a rich one, and whether it has merged cells.
(define (rich-text-extension #:no-merged-cells [reason #f])
  (list (state-field field-name #:init (or reason #t) #:update (lambda (value _tr _s) value)) (rich-text-filter (not reason))))
(define field-name (string->uninterned-symbol "rich-text"))
;; #f for a state without the extension, #t when its tables may have merged cells, else why they may not.
(define (state-merged-cells s) (state-field-named s field-name))
(define (rich-text-filter merged-cells?)
  (transaction-filter
   'rich-text
   (lambda (s tr)
     (cond
       [(or (transaction-moves-history? tr) (transaction-annotation tr kept-whole)) tr]
       [else
        (define asked (transaction-document-change tr))
        (define-values (allowed moved) (keep-tables-whole (state-document s) asked #:merged-cells? merged-cells?))
        (cond
          [(eq? asked allowed) tr]
          [else
           (define others
             (for*/list ([e (in-list (transaction-effects tr))] #:unless (property-effect? e)
                         [e* (in-value (effect-map e moved))] #:when e*)
               e*))
           (define selection (transaction-selection tr))
           (transaction-with-changes tr (document-change-text allowed) (and selection (carry selection moved))
                                     (append (document-change-effects allowed) others))])]))))
;; A selection where breaks were left that it had none of: a caret stays before them, where the typed text ended, and a
;; range does not grow.
(define (carry selection moved)
  (make-selection
   (for/list ([r (in-list (selection-ranges selection))])
     (define (at pos side) (changes-map-pos moved pos #:side side))
     (define-values (anchor head) (values (sel-range-anchor r) (sel-range-head r)))
     (cond [(= anchor head) (caret (at head 'before))]
           [(< anchor head) (sel-range (at anchor 'after) (at head 'before))]
           [else (sel-range (at anchor 'before) (at head 'after))]))
   (selection-main-index selection)))
