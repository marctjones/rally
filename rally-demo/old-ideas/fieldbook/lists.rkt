#lang racket/base
;; The records of a table: by categories at the left, and as a list and as a table in place of the form. Each name shown is its record, so it
;; has the record's menu.
(require racket/contract/base racket/list racket/string (except-in "../../../rally/main.rkt" step-number) "../../../rally/grid.rkt" "../base/things.rkt" "model.rkt" "book.rkt")
(provide (contract-out [navigator (-> book? element?)] [records-list (-> book? element?)] [records-table (-> book? element?)]))

;; ---- categories, at the left --------------------------------------------------------------------------

(struct category (name records))
(define (navigator b)
  (define by-field (signal-map (lambda (fs id) (findf (lambda (f) (equal? id (field-id f))) fs)) (book-fields b) (book-by b)))
  (define by-shown (signal-map (lambda (f) (and f (field-id f))) by-field))          ; a field of a what-if isn't in the file
  (define roots
    (computed (lambda ()
                (define s (signal-ref (book-value b))) (define f (signal-ref by-field)) (define rs (signal-ref (book-found b)))
                (if f (for/list ([c (in-list (categories s rs f))]) (category (car c) (cdr c))) rs))))
  (define closed (signal (hash)))
  (define expanded (signal-map (lambda (roots closed) (for/hash ([r (in-list roots)] #:when (category? r)) (values (key-of r) (not (hash-ref closed (key-of r) #f))))) roots closed))
  (define (key-of v) (if (category? v) (list 'category (category-name v)) (thing-id v)))
  (column #:grow 1 #:padding 12 #:gap 8 #:align 'stretch
          (row #:gap 8 #:align 'center
               (text "By" #:style-class 'secondary)
               (signal-view (signal-map (lambda (fs) (map (lambda (f) (cons (field-id f) (field-label f))) (filter (lambda (f) (not (equal? "long" (field-type f)))) fs))) (book-fields b)) #:grow 1
                            (lambda (fs)
                              (choice (cons #f (map car fs)) #:name "Categories by" #:selected by-shown #:label (lambda (id) (cond [(assoc id fs) => cdr] [else "Name only"]))
                                      #:on-change (lambda (id) (signal-set! (book-by b) id))))))
          (tree roots (lambda (v) (if (category? v) (category-records v) '())) #:key 'records #:grow 1 #:name "Records" #:item-key key-of #:leaf? thing?
                #:label (lambda (v) (if (category? v) (format "~a (~a)" (category-name v) (length (category-records v))) (record-title (now b) (thing-id v))))
                #:empty "Nothing found" #:expanded expanded #:on-expand (lambda (v open?) (signal-update! closed (lambda (h) (hash-set h (key-of v) (not open?)))))
                #:selected (book-record b) #:on-select (lambda (v) (when (thing? v) (go-to! b (thing-id v)))))))

;; ---- the list and the table ---------------------------------------------------------------------------

(define (records-list b)
  (list-view #:name "List" #:grow 1 #:row-height 54 #:empty "Nothing found"
             #:source (signal-map (lambda (rs) (list-source rs #:key thing-id #:label (lambda (r) (record-title (now b) (thing-id r))))) (book-found b))
             #:selected (book-record b) #:on-select (lambda (r) (signal-set! (book-record b) (thing-id r)))
             #:on-activate (lambda (r) (signal-set! (book-shown-as b) 'form))
             #:row (signal-map
                    (lambda (s fields)
                      (lambda (r selected?)
                        (define rest-of (if (pair? fields) (cdr fields) '()))
                        (define-values (ink faint) (if selected? (values 'on-selection 'on-selection) (values 'text 'text-2)))
                        (define-values (long short) (partition (lambda (f) (equal? "long" (field-type f))) rest-of))
                        (define (words f) (case (field-type f) [("yes-no" "rule") (if (so? s (thing-id r) (field-id f)) (field-label f) "")] [else (record-text s r f)]))
                        (define (line fs) (string-join (filter (lambda (t) (not (string=? t ""))) (map words fs)) "  ·  "))
                        (column #:gap 2 #:padding 6 #:align 'stretch
                                (row #:gap 12 #:align 'center (text (record-title s (thing-id r)) #:font 'body-strong #:foreground ink) (text (line short) #:grow 1 #:foreground faint))
                                (text (line long) #:font 'caption #:foreground faint))))
                    (book-value b) (book-fields b))))

(define (records-table b)
  (define editable? (book-live? b))
  (define sorted (signal #f))         ; #f, or a field's id and a direction
  (define rows
    (computed (lambda ()
                (define s (signal-ref (book-value b))) (define rs (signal-ref (book-found b))) (define by (signal-ref sorted))
                (define f (and by (findf (lambda (f) (equal? (car by) (field-id f))) (signal-ref (book-fields b)))))
                (list->vector (cond [(not f) rs] [(eq? 'ascending (cdr by)) (sort-records s rs f)] [else (reverse (sort-records s rs f))])))))
  (define (record-at r) (vector-ref (signal-peek rows) r))
  (define (field-at c) (list-ref (signal-peek (book-fields b)) c))
  (define (cell r c) (record-text (now b) (record-at r) (field-at c)))
  ;; the record that a cell leads to, or the one that it is in
  (define (presents r c)
    (define f (field-at c))
    (define to (and (equal? "link" (field-type f)) (store-thing (now b) (thing-field (record-at r) (field-key f)))))
    (or to (record-at r)))
  (define (choices r c)
    (define f (field-at c))
    (case (field-type f)
      [("yes-no") '("Yes" "No")]
      [("choice") (field-choices f)]
      [("link") (sort (map (lambda (x) (record-title (now b) (thing-id x))) (table-records (now b) (field-to f))) string-ci<?)]
      [else #f]))
  (define (edit-cells! range t)
    (define ids (for/list ([r (in-inclusive-range (grid-range-top range) (min (grid-range-bottom range) (sub1 (vector-length (signal-peek rows)))))]) (thing-id (record-at r))))
    (define fs (for/list ([c (in-inclusive-range (grid-range-left range) (grid-range-right range))] #:unless (worked-out? (field-at c))) (field-at c)))
    (change! b (if (= 1 (length fs)) (format "Edit ~a" (field-label (first fs))) "Edit Cells")
             (lambda (s) (for*/fold ([s s]) ([id (in-list ids)] [f (in-list fs)]) (set-field s id (field-key f) (text->value s f t))))))
  (grid-view #:name "Table" #:grow 1
             #:column-widths (for/hash ([f (in-list (signal-peek (book-fields b)))] [i (in-naturals)]) (values i (case (field-type f) [("yes-no") 110] [("long") 320] [else 130])))
             #:source (grid-source #:rows (lambda () (vector-length (signal-ref rows))) #:columns (lambda () (length (signal-ref (book-fields b)))) #:cell cell
                                   #:column-label (lambda (c) (field-label (field-at c)))
                                   #:align (lambda (r c) (if (member (field-type (field-at c)) '("number" "formula")) 'end 'start))
                                   #:presents presents #:revision (signal-map list rows (book-fields b) (book-value b)))
             #:choices (and editable? choices) #:check-edit (lambda (r c t) (if (worked-out? (field-at c)) "This is worked out from other fields" (text-problem (field-at c) t)))
             #:on-edit (and editable? (lambda (e) (edit-cells! (cell-edit-range e) (cell-edit-text e))))
             #:on-clear (and editable? (lambda (selection) (edit-cells! (grid-selection-range selection) "")))
             #:sorted (signal-map (lambda (by fs) (define at (and by (index-where fs (lambda (f) (equal? (car by) (field-id f)))))) (and at (cons at (cdr by)))) sorted (book-fields b))
             #:on-sort (lambda (c direction) (signal-set! sorted (cons (field-id (field-at c)) direction)))
             #:on-select (lambda (selection)
                           (define r (grid-selection-row selection))
                           (when (< r (vector-length (signal-peek rows))) (signal-set! (book-record b) (thing-id (record-at r)))))))
