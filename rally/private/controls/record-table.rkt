#lang racket/base
;; A table over records (layer 4; docs/DESIGN.md §8, rally #678): a grid-view whose rows are records of one declaration (base/record.rkt)
;; and whose columns are its parts. A heading sorts, and a cell takes what the part may be.
;;
;;   (record-table task-record tasks #:record-key task-id
;;                 #:on-change (lambda (old new) (signal-update! tasks (lambda (ts) (for/list ([t ts]) (if (eq? t old) new t))))))
;;
;; One way, as a form (record-form.rkt): it shows a list of records, which it then keeps, or a signal of one, and reports the record that an edit would make in
;; place of another. An edit reports only right values: text that is none stays in the cell's editor, with what is wrong. A choice, and
;; yes or no, is chosen from a menu.
;;
;; The order is the table's own, and the program's list stays as it is. A change of a record leaves its row where it is, so that nothing
;; moves from under the person; the rows are ordered anew by a heading, and when records come or go. The active cell stays on its record.
(require "../base/contract.rkt" "../base/record.rkt" "../base/invalid.rkt" (only-in "../base/words.rkt" word) (only-in "../base/site.rkt" placed)
         racket/list "../tree/element.rkt" "../tree/signal.rkt" "../mechanisms/grid-source.rkt" "../elements/grid-view.rkt" "../paint-kit/base.rkt"
         (only-in "number-field.rkt" number->text text->number))
(provide record-table
         (contract-out [record-table? (-> any/c boolean?)]
                       [record-table-current (-> record-table? any/c)]
                       [record-table-records (-> record-table? list?)]
                       [record-table-select! (-> record-table? any/c boolean?)]))

;; ---- a part's text -----------------------------------------------------------------------------------

(define (value->text k v)
  (cond [(number-kind? k) (number->text v (number-kind-decimals k))]
        [(boolean-kind? k) (word (if v 'yes 'no))]
        [(choice-kind? k) ((choice-kind-label k) v)]
        [else ((or (text-kind-format k) values) v)]))
;; -> a value, or an invalid
(define (text->value k t)
  (cond [(number-kind? k) (text->number t (number-kind-decimals k))]
        [(boolean-kind? k) (string=? t (word 'yes))]
        [(choice-kind? k) (or (for/first ([v (in-list (choice-kind-options k))] #:when (string=? ((choice-kind-label k) v) t)) v) (invalid (word 'choose-one)))]
        [else ((or (text-kind-parse k) values) t)]))
(define (choices-of k)
  (cond [(boolean-kind? k) (list (word 'yes) (word 'no))]
        [(choice-kind? k) (map (choice-kind-label k) (choice-kind-options k))]
        [else #f]))
;; The order of a part's values, when the table is given none for it
(define (kind-order k)
  (cond [(number-kind? k) <]
        [(boolean-kind? k) (lambda (a b) (and (not a) b))]
        [(choice-kind? k) (lambda (a b) (< (index-of (choice-kind-options k) a) (index-of (choice-kind-options k) b)))]
        [else (lambda (a b) (if (and (real? a) (real? b)) (< a b) (string-ci<? (value->text k a) (value->text k b))))]))

;; ---- the table ---------------------------------------------------------------------------------------

;; view: a signal of (vector records column direction), the records in the order they show in
(struct table (view key-of))
(define (table-of el) (hash-ref (element-data el) 'record-table #f))
(define (record-table? v) (and (element? v) (table-of v) #t))
(define (shown el) (vector-ref (signal-peek (table-view (table-of el))) 0))
(define (record-table-records el) (vector->list (vector-map-first (shown el))))
(define (record-table-current el)
  (define a (grid-view-active-cell el)) (define rows (shown el))
  (and a (< (car a) (vector-length rows)) (car (vector-ref rows (car a)))))
;; Makes the record with this key the current one, in the column that the active cell is in. -> whether there is such a record
(define (record-table-select! el key)
  (define at (for/first ([row (in-vector (shown el))] [i (in-naturals)] #:when (equal? (cdr row) key)) i))
  (when at
    (define a (grid-view-active-cell el)) (define column (if a (cdr a) 0))
    (set-property! el 'selection (cell-selection at column))
    (grid-view-scroll-to! el at column))
  (and at #t))
(define (vector-map-first v) (for/vector #:length (vector-length v) ([p (in-vector v)]) (car p)))

(define direction/c (or/c 'ascending 'descending))
(define-control record-table grid-view-type
  #:without '(source on-sort on-edit check-edit choices selection on-row-add)
  (properties [record-key #f #:contract (or/c #f (procedure-arity-includes/c 1))]
              [on-change #f #:contract (or/c #f (takes/c (-> any/c any/c any)))]
              [on-select #f #:contract (or/c #f (takes/c (-> any/c any)))]
              [sorted #f #:contract (or/c #f (cons/c symbol? direction/c))]
              [orders (hasheq) #:contract (hash/c symbol? (procedure-arity-includes/c 2) #:flat? #t)]
              [column-widths (hasheq) #:contract (hash/c symbol? (>/c 0) #:flat? #t)])
  (lambda (opts pass declared records)
    (unless (record-declaration? declared) (placed (raise-argument-error 'record-table "record-declaration?" declared)))
    (unless (or (list? records) (signal? records)) (placed (raise-argument-error 'record-table "(or/c list? signal?)" records)))
    (define parts (list->vector (record-declaration-fields declared)))
    (define make (record-declaration-make declared))
    (define (column-named key)
      (or (for/first ([p (in-vector parts)] [i (in-naturals)] #:when (eq? (record-part-key p) key)) i)
          (placed (raise-arguments-error 'record-table "the record has no such part" "part" key))))
    (define (values-of r) (rest (vector->list (struct->vector r))))
    (define (part-of r c) (vector-ref (struct->vector r) (add1 c)))
    (define (kind-of c) (record-part-kind (vector-ref parts c)))
    (define key-of (hash-ref opts '#:record-key)) (define on-change (hash-ref opts '#:on-change)) (define on-select (hash-ref opts '#:on-select))
    (define orders (for/hash ([(key less?) (in-hash (hash-ref opts '#:orders))]) (values (column-named key) less?)))
    (define given (if (signal? records) records (signal records)))

    ;; rows: a vector of (cons record key), a key being the record's place in the list where the program gives none
    (define (keyed rs) (for/list ([r (in-list rs)] [i (in-naturals)]) (cons r (if key-of (key-of r) i))))
    (define (ordered rows column direction)
      (list->vector
       (if column
           (let ([less? (hash-ref orders column (lambda () (kind-order (kind-of column))))])
             (sort rows (if (eq? direction 'ascending) less? (lambda (a b) (less? b a))) #:key (lambda (row) (part-of (car row) column))))
           rows)))
    ;; The same records, some of them others now: each stays in its row. Where records came or went the rows are ordered anew.
    (define (follow before rows column direction)
      (define now (for/hash ([row (in-list rows)]) (values (cdr row) row)))
      (if (and column (= (hash-count now) (vector-length before)) (for/and ([row (in-vector before)]) (hash-has-key? now (cdr row))))
          (for/vector #:length (vector-length before) ([row (in-vector before)]) (hash-ref now (cdr row)))
          (ordered rows column direction)))
    (define first-sort (hash-ref opts '#:sorted))
    (define view
      (let ([column (and first-sort (column-named (car first-sort)))] [direction (and first-sort (cdr first-sort))])
        (signal (vector (ordered (keyed (signal-peek given)) column direction) column direction))))
    (define (rows-now) (vector-ref (signal-ref view) 0))
    (define (record-at r) (car (vector-ref (rows-now) r)))

    (define source
      (grid-source #:rows (lambda () (vector-length (rows-now))) #:columns (lambda () (vector-length parts))
                   #:cell (lambda (r c) (value->text (kind-of c) (part-of (record-at r) c)))
                   #:column-label (lambda (c) (record-part-label (vector-ref parts c)))
                   #:align (lambda (r c) (if (number-kind? (kind-of c)) 'end 'start))
                   #:revision view))
    (define (problem r c t)
      (define v (text->value (kind-of c) t))
      (if (invalid? v) (invalid-message v) (field-problem (vector-ref parts c) v)))
    (define (edit! e)
      (define range (cell-edit-range e))
      ;; all of them before the first is told, since telling one may change the rows
      (define changes
        (for/list ([r (in-inclusive-range (grid-range-top range) (grid-range-bottom range))])
          (define old (record-at r))
          (cons old (apply make (for/list ([v (in-list (values-of old))] [c (in-naturals)])
                                  (if (<= (grid-range-left range) c (grid-range-right range)) (text->value (kind-of c) (cell-edit-text e)) v))))))
      (unless (signal? records)       ; a plain list is the table's to change, as a form's record is
        (define new (for/hasheq ([c (in-list changes)]) (values (car c) (cdr c))))
        (signal-update! given (lambda (rs) (for/list ([r (in-list rs)]) (hash-ref new r r))))
        (catch-up!))
      (for ([c (in-list changes)] #:unless (equal? (car c) (cdr c))) (on-change (car c) (cdr c))))

    ;; The active cell goes along with its record
    (define (show! rows column direction)
      (define a (grid-view-active-cell el))
      (define before (vector-ref (signal-peek view) 0))
      (define key (and a (< (car a) (vector-length before)) (cdr (vector-ref before (car a)))))
      (signal-set! view (vector rows column direction))
      (set-property! el 'sorted (and column (cons column direction)))
      (define at (and a (for/first ([row (in-vector rows)] [i (in-naturals)] #:when (equal? (cdr row) key)) i)))
      (when (and at (not (= at (car a))))
        (set-property! el 'selection (cell-selection at (cdr a)))
        (grid-view-scroll-to! el at (cdr a)))
      (tell-current!))
    (define told #f)
    (define (tell-current!)
      (define r (record-table-current el))
      (unless (eq? r told)
        (set! told r)
        (when on-select (on-select r))))

    (define el
      (pass grid-view #:source source
            #:sorted (and first-sort (cons (column-named (car first-sort)) (cdr first-sort)))
            #:column-widths (for/hash ([(key w) (in-hash (hash-ref opts '#:column-widths))]) (values (column-named key) w))
            #:choices (lambda (r c) (choices-of (kind-of c)))
            #:check-edit problem
            #:on-edit (and on-change edit!)
            #:on-select (lambda (_) (tell-current!))
            #:on-sort (lambda (column direction) (show! (ordered (keyed (signal-peek given)) column direction) column direction))))
    (hash-set! (element-data el) 'record-table (table view key-of))
    (define (catch-up!)
      (define v (signal-peek view))
      (define rows (keyed (signal-peek given)))
      (show! (follow (vector-ref v 0) rows (vector-ref v 1) (vector-ref v 2)) (vector-ref v 1) (vector-ref v 2)))
    (when (signal? records)
      (link! el 'records (lambda () (catch-up!) (signal-observe! records (lambda (_) (catch-up!))))))
    el))
