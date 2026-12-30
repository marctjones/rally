#lang rally
;; The records of a table: by categories at the left, and as a list and as a table in place of the form. Each name shown is its record, so it
;; has the record's menu.
(require rally/grid "../base/things.rkt" (except-in "model.rkt" part) "book.rkt")
(provide navigator records-list records-table)

;; ---- categories, at the left --------------------------------------------------------------------------

(struct category (name records))
(define (key-of v) (if (category? v) (list 'category (category-name v)) (thing-id v)))
(part (navigator b)
  (state s #:from (book-value b))
  (state fields #:from (book-fields b))
  (state found #:from (book-found b))
  (state by #:from (book-by b))
  (state record #:from (book-record b))
  (derived by-field (findf (lambda (f) (equal? by (field-id f))) fields))          ; a field of a what-if isn't in the file
  (derived roots (if by-field (for/list ([c (in-list (categories s found by-field))]) (category (car c) (cdr c))) found))
  (state closed (hash))
  (derived names (map (lambda (f) (cons (field-id f) (field-label f))) (filter (lambda (f) (not (equal? "long" (field-type f)))) fields)))
  (column #:grow 1 #:padding 12 #:gap 8
    (row #:gap 8 #:align 'center
      (text "By" #:style-class 'secondary)
      (choice (cons #f (map car names)) #:grow 1 #:name "Categories by" #:selected (and by-field (field-id by-field)) #:label (lambda (id) (cond [(assoc id names) => cdr] [else "Name only"]))
              #:on-change (lambda (id) (set! by id))))
    (tree roots (lambda (v) (if (category? v) (category-records v) '())) #:key 'records #:grow 1 #:name "Records" #:item-key key-of #:leaf? thing?
          #:label (lambda (v) (if (category? v) (format "~a (~a)" (category-name v) (length (category-records v))) (record-title s (thing-id v))))
          #:empty "Nothing found" #:expanded (for/hash ([r (in-list roots)] #:when (category? r)) (values (key-of r) (not (hash-ref closed (key-of r) #f))))
          #:on-expand (lambda (v open?) (set! closed (hash-set closed (key-of v) (not open?))))
          #:selected record #:on-select (lambda (v) (when (thing? v) (go-to! b (thing-id v)))))))

;; ---- the list and the table ---------------------------------------------------------------------------

(part (records-list b)
  (state s #:from (book-value b))
  (state fields #:from (book-fields b))
  (state found #:from (book-found b))
  (state record #:from (book-record b))
  (state shown-as #:from (book-shown-as b))
  (define ((row-of s fields) r selected?)
    (define-values (ink faint) (if selected? (values 'on-selection 'on-selection) (values 'text 'text-2)))
    (define-values (long short) (partition (lambda (f) (equal? "long" (field-type f))) (if (pair? fields) (cdr fields) '())))
    (define (words f) (case (field-type f) [("yes-no" "rule") (if (so? s (thing-id r) (field-id f)) (field-label f) "")] [else (record-text s r f)]))
    (define (line fs) (string-join (filter (lambda (t) (not (string=? t ""))) (map words fs)) "  ·  "))
    (column #:gap 2 #:padding 6
      (row #:gap 12 #:align 'center (text (record-title s (thing-id r)) #:font 'body-strong #:foreground ink) (text (line short) #:grow 1 #:foreground faint))
      (text (line long) #:font 'caption #:foreground faint)))
  (list-view #:name "List" #:grow 1 #:row-height 54 #:empty "Nothing found"
             #:source (list-source found #:key thing-id #:label (lambda (r) (record-title s (thing-id r))))
             #:selected record #:on-select (lambda (r) (set! record (thing-id r)))
             #:on-activate (lambda (r) (set! shown-as 'form))
             #:row (row-of s fields)))

(part (records-table b)
  (state s #:from (book-value b))
  (state fields #:from (book-fields b))
  (state found #:from (book-found b))
  (state record #:from (book-record b))
  (state sorted #f)         ; #f, or a field's id and a direction
  (derived rows
    (let ([f (and sorted (findf (lambda (f) (equal? (car sorted) (field-id f))) fields))])
      (list->vector (cond [(not f) found] [(eq? 'ascending (cdr sorted)) (sort-records s found f)] [else (reverse (sort-records s found f))]))))
  (derived editable? (book-live? b))
  (define (record-at r) (vector-ref rows r))
  (define (field-at c) (list-ref fields c))
  ;; the record that a cell leads to, or the one that it is in
  (define (presents r c)
    (define f (field-at c))
    (or (and (equal? "link" (field-type f)) (store-thing s (thing-field (record-at r) (field-key f)))) (record-at r)))
  (define (choices r c)
    (define f (field-at c))
    (case (field-type f)
      [("yes-no") '("Yes" "No")]
      [("choice") (field-choices f)]
      [("link") (sort (map (lambda (x) (record-title s (thing-id x))) (table-records s (field-to f))) string-ci<?)]
      [else #f]))
  (define (edit-cells! range t)
    (define ids (for/list ([r (in-inclusive-range (grid-range-top range) (min (grid-range-bottom range) (sub1 (vector-length rows))))]) (thing-id (record-at r))))
    (define fs (for/list ([c (in-inclusive-range (grid-range-left range) (grid-range-right range))] #:unless (worked-out? (field-at c))) (field-at c)))
    (change! b (if (= 1 (length fs)) (format "Edit ~a" (field-label (first fs))) "Edit Cells")
             (lambda (s) (for*/fold ([s s]) ([id (in-list ids)] [f (in-list fs)]) (set-field s id (field-key f) (text->value s f t))))))
  (grid-view #:name "Table" #:grow 1
             #:column-widths (snapshot (for/hash ([f (in-list fields)] [i (in-naturals)]) (values i (case (field-type f) [("yes-no") 110] [("long") 320] [else 130]))))
             #:source (grid-source #:rows (lambda () (vector-length rows)) #:columns (lambda () (length fields)) #:cell (lambda (r c) (record-text s (record-at r) (field-at c)))
                                   #:column-label (lambda (c) (field-label (field-at c)))
                                   #:align (lambda (r c) (if (member (field-type (field-at c)) '("number" "formula")) 'end 'start))
                                   #:presents presents #:revision (signal-of (list rows fields s)))
             #:choices (and editable? choices) #:check-edit (lambda (r c t) (if (worked-out? (field-at c)) "This is worked out from other fields" (text-problem (field-at c) t)))
             #:on-edit (and editable? (lambda (e) (edit-cells! (cell-edit-range e) (cell-edit-text e))))
             #:on-clear (and editable? (lambda (selection) (edit-cells! (grid-selection-range selection) "")))
             #:sorted (let ([at (and sorted (index-where fields (lambda (f) (equal? (car sorted) (field-id f)))))]) (and at (cons at (cdr sorted))))
             #:on-sort (lambda (c direction) (set! sorted (cons (field-id (field-at c)) direction)))
             #:on-select (lambda (selection) (define r (grid-selection-row selection)) (when (< r (vector-length rows)) (set! record (thing-id (record-at r)))))))
