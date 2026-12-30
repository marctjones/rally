#lang racket/base
;; A window on records: categories beside a form, a list or a table, over one desk (desk.rkt). A demo adds a panel at the side, buttons
;; and menus of its own.
(require racket/contract/base racket/list racket/string
         "../../../rally/main.rkt" "../../../rally/element.rkt" "../../../rally/grid.rkt" "../../../rally-kit/segmented.rkt" "../../../rally-kit/info-bar.rkt"
         (only-in "../base/store.rkt" set-field store-thing thing-field thing-id thing?) "model.rkt" "desk.rkt" "form.rkt")
(provide records-list records-table navigator
         (contract-out
          [desk-view (->* (desk?) (#:aside (or/c #f element?) #:more (listof action?)) element?)]
          [desk-actions (-> desk? (hash/c symbol? action?))]
          [desk-menus (-> desk? (hash/c symbol? action?) list?)]
          [clock-text (-> exact-integer? string?)]))

(define (desk-actions d)
  (define browse? (signal-map (lambda (m) (eq? m 'browse)) (desk-mode d)))
  (define (can ask) (signal-map (lambda (s) (and (ask s (desk-author d)) #t)) (desk-store d)))
  (define chosen? (signal-map (lambda (r m) (cond [(not (eq? m 'browse)) #f] [r #t] [else (off-because "No record is chosen")])) (desk-current d) (desk-mode d)))
  (for/hash ([a (in-list
                 (list (action 'new "&New Record" #:icon 'add #:keys '((meta #\n)) #:enabled? browse? #:run (lambda () (new-record! d)))
                       (action 'delete "&Delete Record" #:icon 'delete #:enabled? chosen? #:run (lambda () (delete-record! d)))
                       (action 'find "&Find…" #:icon 'search #:keys '((meta #\f)) #:run (lambda () (begin-find! d)))
                       (action 'all "Show &All" #:icon 'apps-list #:enabled? (computed (lambda () (if (finding? d) #t (off-because "All records are shown")))) #:run (lambda () (show-all! d)))
                       (action 'form "Change the &Form" #:icon 'edit #:checked? (signal-map (lambda (m) (eq? m 'change)) (desk-mode d))
                               #:run (lambda () (if (eq? 'change (signal-peek (desk-mode d))) (leave-mode! d) (change-form! d))))
                       (action 'undo "&Undo" #:icon 'arrow-undo #:edit 'undo #:keys '((meta #\z)) #:enabled? (can own-undo) #:run (lambda () (undo! d)))
                       (action 'redo "&Redo" #:icon 'arrow-redo #:edit 'redo #:keys '((meta shift #\z)) #:enabled? (can own-redo) #:run (lambda () (redo! d)))))])
    (values (action-id a) a)))
(define (desk-menus d as)
  (define (a id) (hash-ref as id))
  (list (bar-menu "&Edit" (a 'undo) (a 'redo) menu-separator (edit-menu #:commands '(cut copy paste select-all)))
        (bar-menu "&Record" (a 'new) (a 'delete) menu-separator (a 'find) (a 'all) menu-separator (a 'form))))

;; ---- categories, at the left --------------------------------------------------------------------------

(struct category (name records))
(define (navigator d)
  (define by-field (signal-map (lambda (fs id) (findf (lambda (f) (equal? id (field-id f))) fs)) (desk-fields d) (desk-by d)))
  (define roots
    (computed (lambda ()
                (define s (signal-ref (desk-store d))) (define f (signal-ref by-field)) (define rs (signal-ref (desk-found d)))
                (if f (for/list ([c (in-list (categories s rs f))]) (category (car c) (cdr c))) rs))))
  (define closed (signal (hash)))
  (define expanded (signal-map (lambda (roots closed) (for/hash ([r (in-list roots)] #:when (category? r)) (values (key-of r) (not (hash-ref closed (key-of r) #f))))) roots closed))
  (define (key-of v) (if (category? v) (list 'category (category-name v)) (thing-id v)))
  (column #:grow 1 #:padding 12 #:gap 8 #:align 'stretch
          (row #:gap 8 #:align 'center
               (text "By" #:style-class 'secondary)
               (signal-view (signal-map (lambda (fs) (map (lambda (f) (cons (field-id f) (field-label f))) (filter (lambda (f) (not (equal? "long" (field-type f)))) fs))) (desk-fields d)) #:grow 1
                            (lambda (fs)
                              (choice (cons #f (map car fs)) #:name "Categories by" #:selected (desk-by d) #:label (lambda (id) (cond [(assoc id fs) => cdr] [else "Name only"]))
                                      #:on-change (lambda (id) (signal-set! (desk-by d) id))))))
          (tree roots (lambda (v) (if (category? v) (category-records v) '())) #:key 'records #:grow 1 #:name "Records" #:item-key key-of #:leaf? thing?
                #:label (lambda (v) (if (category? v) (format "~a (~a)" (category-name v) (length (category-records v))) (record-title (desk-now d) (thing-id v))))
                #:empty "Nothing found" #:expanded expanded #:on-expand (lambda (v open?) (signal-update! closed (lambda (h) (hash-set h (key-of v) (not open?)))))
                #:selected (desk-record d) #:on-select (lambda (v) (when (thing? v) (go-to! d (thing-id v)))))))

;; ---- the list and the table ---------------------------------------------------------------------------

(define (records-list d)
  (list-view #:name "List" #:grow 1 #:row-height 54 #:empty "Nothing found"
             #:source (signal-map (lambda (rs) (list-source rs #:key thing-id #:label (lambda (r) (record-title (desk-now d) (thing-id r))))) (desk-found d))
             #:selected (desk-record d) #:on-select (lambda (r) (signal-set! (desk-record d) (thing-id r)))
             #:on-activate (lambda (r) (signal-set! (desk-shown-as d) 'form))
             #:row (signal-map
                    (lambda (s fields)
                      (lambda (r selected?)
                        (define rest-of (if (pair? fields) (cdr fields) '()))
                        (define-values (ink faint) (if selected? (values 'on-selection 'on-selection) (values 'text 'text-2)))
                        (define-values (long short) (partition (lambda (f) (equal? "long" (field-type f))) rest-of))
                        (define (words f) (if (equal? "yes-no" (field-type f)) (if (eq? #t (thing-field r (field-key f))) (field-label f) "") (record-text s r f)))
                        (define (line fs) (string-join (filter (lambda (t) (not (string=? t ""))) (map words fs)) "  ·  "))
                        (column #:gap 2 #:padding 6 #:align 'stretch
                                (row #:gap 12 #:align 'center (text (record-title s (thing-id r)) #:font 'body-strong #:foreground ink) (text (line short) #:grow 1 #:foreground faint))
                                (text (line long) #:font 'caption #:foreground faint))))
                    (desk-store d) (desk-fields d))))

(define (records-table d #:editable? [editable? #t])
  (define sorted (signal #f))         ; #f, or a field's id and a direction
  (define rows
    (computed (lambda ()
                (define s (signal-ref (desk-store d))) (define rs (signal-ref (desk-found d))) (define by (signal-ref sorted))
                (define f (and by (findf (lambda (f) (equal? (car by) (field-id f))) (signal-ref (desk-fields d)))))
                (list->vector (cond [(not f) rs] [(eq? 'ascending (cdr by)) (sort-records s rs f)] [else (reverse (sort-records s rs f))])))))
  (define (record-at r) (vector-ref (signal-peek rows) r))
  (define (field-at c) (list-ref (signal-peek (desk-fields d)) c))
  (define (cell r c) (record-text (desk-now d) (record-at r) (field-at c)))
  (define (choices r c)
    (define f (field-at c))
    (case (field-type f)
      [("yes-no") '("Yes" "No")]
      [("choice") (field-choices f)]
      [("link") (sort (map (lambda (x) (record-title (desk-now d) (thing-id x))) (table-records (desk-now d) (field-to f))) string-ci<?)]
      [else #f]))
  (define (edit-cells! range t)
    (define ids (for/list ([r (in-inclusive-range (grid-range-top range) (min (grid-range-bottom range) (sub1 (vector-length (signal-peek rows)))))]) (thing-id (record-at r))))
    (define fs (for/list ([c (in-inclusive-range (grid-range-left range) (grid-range-right range))] #:unless (equal? "formula" (field-type (field-at c)))) (field-at c)))
    (change! d (if (= 1 (length fs)) (format "Edit ~a" (field-label (first fs))) "Edit Cells")
             (lambda (s) (for*/fold ([s s]) ([id (in-list ids)] [f (in-list fs)]) (set-field s id (field-key f) (text->value s f t))))))
  (grid-view #:name "Table" #:grow 1
             #:column-widths (for/hash ([f (in-list (signal-peek (desk-fields d)))] [i (in-naturals)]) (values i (case (field-type f) [("yes-no") 110] [("long") 320] [else 130])))
             #:source (grid-source #:rows (lambda () (vector-length (signal-ref rows))) #:columns (lambda () (length (signal-ref (desk-fields d)))) #:cell cell
                                   #:column-label (lambda (c) (field-label (field-at c)))
                                   #:align (lambda (r c) (if (member (field-type (field-at c)) '("number" "formula")) 'end 'start))
                                   #:revision (signal-map list rows (desk-fields d) (desk-store d)))
             #:choices (and editable? choices) #:check-edit (lambda (r c t) (if (equal? "formula" (field-type (field-at c))) "This is worked out from other fields" (text-problem (field-at c) t)))
             #:on-edit (and editable? (lambda (e) (edit-cells! (cell-edit-range e) (cell-edit-text e))))
             #:on-clear (and editable? (lambda (selection) (edit-cells! (grid-selection-range selection) "")))
             #:sorted (signal-map (lambda (by fs) (define at (and by (index-where fs (lambda (f) (equal? (car by) (field-id f)))))) (and at (cons at (cdr by)))) sorted (desk-fields d))
             #:on-sort (lambda (c direction) (signal-set! sorted (cons (field-id (field-at c)) direction)))
             #:on-select (lambda (selection)
                           (define r (grid-selection-row selection))
                           (when (< r (vector-length (signal-peek rows))) (signal-set! (desk-record d) (thing-id (record-at r)))))))

;; ---- all of it ----------------------------------------------------------------------------------------

(define (desk-view d #:aside [aside #f] #:more [more '()])
  (define as (desk-actions d))
  (define (a id) (hash-ref as id))
  (define mode (desk-mode d))
  (define (mode? m) (signal-map (lambda (now) (eq? now m)) mode))
  (define tables-now (signal-map (lambda (s) (map (lambda (t) (cons (thing-id t) (thing-field t 'name))) (tables s))) (desk-store d)))
  (define count-text
    (computed (lambda () (define all (length (signal-ref (desk-records d)))) (define some (length (signal-ref (desk-found d)))) (if (finding? d) (format "~a found of ~a" some all) (format "~a records" all)))))
  (define pages
    (signal-view (desk-shown-as d) #:grow 1 #:align-self 'stretch
                 (lambda (v)
                   (case v
                     [(list) (records-list d)]
                     [(table) (signal-view (desk-table d) #:grow 1 #:align-self 'stretch (lambda (_) (records-table d)))]
                     [else (scroll-area #:grow 1 (column #:padding 16 #:gap 20 #:align 'stretch
                                                         (signal-view (computed (lambda () (or (and (signal-ref (desk-current d)) #t) (not (eq? 'browse (signal-ref mode)))))) #:align-self 'stretch
                                                                      (lambda (any?) (if any? (form-view d) (text "No record. Make a new one, or show all." #:style-class 'secondary))))
                                                         (links-here d)))]))))
  (column #:grow 1 #:align 'stretch
   (toolbar #:name "Records" (a 'new) (a 'delete) menu-separator (a 'find) (a 'all) menu-separator (a 'form) menu-separator (a 'undo) (a 'redo) (if (pair? more) menu-separator '()) more)
   (row #:padding 8 #:gap 16 #:align 'center
        (signal-view tables-now
                     (lambda (ts)
                       (segmented (map car ts) #:name "Table" #:label (lambda (id) (cdr (assoc id ts))) #:selected (desk-table d)
                                  #:on-change (lambda (id) (define r (let ([rs (table-records (desk-now d) id)]) (and (pair? rs) (first (sort rs string-ci<? #:key (lambda (r) (record-title (desk-now d) (thing-id r))))))))
                                                (if r (go-to! d (thing-id r)) (with-transaction (signal-set! (desk-table d) id) (signal-set! (desk-record d) #f)))))))
        (row #:grow 1)
        (text count-text #:style-class 'secondary)
        (segmented '(form list table) #:name "Show as" #:label (lambda (v) (case v [(form) "Form"] [(list) "List"] [else "Table"])) #:selected (desk-shown-as d)
                   #:enabled? (mode? 'browse) #:on-change (lambda (v) (signal-set! (desk-shown-as d) v))))
   (column #:padding 8 #:align 'stretch #:visible? (signal-map (lambda (m) (not (eq? m 'browse))) mode)
           (info-bar "Fill in what to look for, in as many boxes as you like. Also: = for empty, * for anything, <5, >5, 2..5"
                     #:visible? (mode? 'find) #:action (action 'found "Find" #:run (lambda () (leave-mode! d))) #:on-dismiss (lambda () (show-all! d)))
           (info-bar "Drag the boxes, or move them with the arrow keys and size them with Shift and the arrows. A new box makes a new field."
                     #:visible? (mode? 'change) #:action (action 'done "Done" #:run (lambda () (leave-mode! d)))))
   (split-pane #:grow 1 #:position 230 #:min 170 #:max 380
               (navigator d)
               (row #:align 'stretch
                    pages
                    (signal-view (signal-map (lambda (m) (cond [(eq? m 'change) 'settings] [(and aside (eq? m 'browse)) 'aside] [else #f])) mode) #:keep? #t
                                 #:align-self 'stretch
                                 (lambda (which)
                                   (case which
                                     [(settings) (scroll-area #:width 280 (column #:padding 16 #:align 'stretch (box-settings d)))]
                                     [(aside) aside]
                                     [else (row)])))))
   (toolbar #:name "Status" #:style-class 'status (text (format "~a's copy" (desk-author d))))))

(define (clock-text seconds)
  (define t (seconds->date seconds #f))
  (define (two n) (if (< n 10) (format "0~a" n) n))
  (format "~a ~a, ~a:~a" (date-day t) (vector-ref #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec") (sub1 (date-month t))) (two (date-hour t)) (two (date-minute t))))
