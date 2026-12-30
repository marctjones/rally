#lang racket/base
;; What a fieldbook's window knows, without the window: a work (rally/work) with the file's value and steps, what is looked at in it, and
;; every change a person can make. The commands (commands.rkt) and the pages call these procedures.
;;
;; There is a book for the file, one for the file as it was while a person looks at the past, and one for a moment whenever something that
;; is proposed is tried. Since the file is a value, each is made of it and of nothing else.
(require racket/contract/base racket/list racket/match racket/string (except-in "../../../rally/main.rkt" step-number) "../../../rally/work.rkt"
         "../base/things.rkt" "../base/formula.rkt" "../base/past.rkt" "../base/copies.rkt" "model.rkt" "making.rkt" "importing.rkt")
(provide
 (contract-out
  [struct book ([author string?] [live? boolean?] [state signal?] [value signal?] [table signal?] [record signal?] [shown-as signal?] [mode signal?] [wanted signal?] [by signal?] [part signal?]
                [fields signal?] [records signal?] [found signal?] [current signal?] [parts signal?]
                [then signal?] [plan signal?] [proposed signal?] [panel signal?] [news signal?])]
  [struct proposal ([title string?] [why string?] [author any/c] [change (-> things? (or/c things? string?))])]
  [make-book (->* (work? #:author string?) (#:by (or/c #f string?) #:live? boolean?) book?)]
  [now (-> book? things?)]
  [show-work! (-> book? work? any)]
  [change! (->* (book? string? (-> things? things?)) (#:group any/c #:author any/c) any)]
  [say! (-> book? (or/c #f string?) any)]
  [open-to-change (-> book? signal?)]                      ; #t, or why nothing can be changed now
  ;; ---- records
  [go-to! (-> book? any/c any)]
  [edit! (->* (book? string? field? any/c) (#:whole? any/c) any)]
  [write! (-> book? string? field? string? any)]
  [new-record! (->* (book? string?) (string?) any)]
  [delete-record! (-> book? string? any)]
  [lead-to! (-> book? string? field? string? any)]
  [add-related! (-> book? string? field? string? any)]
  [move! (-> book? (-> work? work?) any)]
  [begin-find! (-> book? any)] [show-all! (-> book? any)] [leave-mode! (-> book? any)] [finding? (-> book? boolean?)]
  ;; ---- making: each gives an off-because when it can't be done
  [make-table! (-> book? string? any)]
  [make-field! (->* (book? string? string?) (string? #:choices (listof string?) #:to (or/c #f string?)) any)]
  [drop-field! (-> book? field? any)]
  [set-kind! (->* (book? field? string?) ((or/c #f string?)) any)]
  [table-of-field! (->* (book? field?) (string?) any)]
  [write-formula! (-> book? field? string? any)]
  [set-field-part! (-> book? field? symbol? any/c string? any)]
  [move-box! (-> book? string? integer? integer? any)] [size-box! (-> book? string? integer? integer? any)]
  [choose-field! (-> book? (or/c #f string?) any)]
  [chosen-field (-> book? signal?)]
  ;; ---- the past
  [take-back! (-> book? moment? any)]
  [look-back! (-> book? moment? any)]
  [back-to-now! (-> book? any)]
  [bring-record-back! (-> book? any)]
  ;; ---- from elsewhere
  [take-in-rows! (-> book? string? string? any)]
  [set-incoming-kind! (-> book? exact-nonnegative-integer? string? any)]
  [finish-import! (-> book? any)]
  [bring-in-copy! (-> book? work? string? any)]
  [propose! (-> book? proposal? (or/c #f string?))]        ; why it isn't shown, or #f
  [answer! (-> book? proposal? boolean? any)]))

;; shown-as: 'form, 'list or 'table. mode: 'browse or 'find. wanted: what is looked for, by a field's id. by: the field whose contents are the
;; categories. part: the box that is chosen. then: #f, or (cons moment book), the file as it was. plan: #f, or rows to take in.
;; panel: 'field, 'history or 'proposed, at the right. news: a line to read, or #f
(struct book (author live? state value table record shown-as mode wanted by part fields records found current parts then plan proposed panel news))
;; change: what it would do, as a function of the file's value, or why it can't be done any more
(struct proposal (title why author change))

;; It opens at the record that was changed last
(define (make-book start #:author author #:by [by #f] #:live? [live? #t])
  (define state (signal start))
  (define value (signal-map work-value state))
  (define table (signal (thing-id (first (tables (work-value start))))))
  (define wanted (signal (hash)))
  (define fields (computed (lambda () (table-fields (signal-ref value) (signal-ref table)))))
  (define records (computed (lambda () (table-records (signal-ref value) (signal-ref table)))))
  (define found
    (computed (lambda () (define v (signal-ref value)) (define fs (signal-ref fields))
                (define rs (find-records v (signal-ref records) (signal-ref wanted)))
                (if (pair? fs) (sort-records v rs (first fs)) rs))))
  (define record (signal (let ([rs (signal-peek found)]) (and (pair? rs) (thing-id (first rs))))))
  (define by-field (signal (let ([f (findf (lambda (f) (equal? by (field-label f))) (signal-peek fields))]) (and f (field-id f)))))
  (define b
    (book author live? state value table record (signal 'form) (signal 'browse) wanted by-field (signal #f) fields records found
          (computed (lambda () (define id (signal-ref record)) (findf (lambda (r) (equal? id (thing-id r))) (signal-ref records))))
          (computed (lambda () (define v (signal-ref value)) (layout-parts v (table-layout v (signal-ref table)))))
          (signal #f) (signal #f) (signal '()) (signal 'history) (signal #f)))
  (go-to! b (ormap moment-about (work-past start)))
  b)

(define (now b) (signal-peek (book-value b)))
(define (say! b words) (signal-set! (book-news b) words))
(define (open-to-change b)
  (if (book-live? b)
      (signal-map (lambda (t p) (cond [t (off-because "This is the past: go back to now first")] [p (off-because "Say first what becomes of the rows")] [else #t])) (book-then b) (book-plan b))
      (signal (off-because "This is the past: go back to now first"))))
(define (change! b label f #:group [group #f] #:author [author (book-author b)])
  (signal-update! (book-state b) (lambda (w) (work-change w label f #:author author #:group group))))

;; Another file in place of this one. Its fields are others, so the categories go by the one of the same name.
(define (show-work! b w)
  (define (named get v fs) (findf (lambda (f) (equal? v (get f))) fs))
  (define by (named field-id (signal-peek (book-by b)) (signal-peek (book-fields b))))
  (define v (work-value w))
  (with-transaction
    (for ([s (list (book-then b) (book-plan b) (book-news b))]) (signal-set! s #f))
    (signal-set! (book-proposed b) '())
    (signal-set! (book-state b) w)
    (unless (store-thing v (signal-peek (book-table b)))
      (signal-set! (book-table b) (thing-id (first (tables v))))
      (signal-set! (book-by b) (let ([f (and by (named field-label (field-label by) (signal-peek (book-fields b))))]) (and f (field-id f))))
      (signal-set! (book-wanted b) (hash)))
    (keep-place! b)))
(define (keep-place! b)
  (unless (store-thing (now b) (signal-peek (book-table b))) (signal-set! (book-table b) (thing-id (first (tables (now b))))))
  (unless (signal-peek (book-current b)) (signal-set! (book-record b) (let ([rs (signal-peek (book-found b))]) (and (pair? rs) (thing-id (first rs)))))))

;; ---- records ----------------------------------------------------------------------------------------

;; Shows a record in whatever table it is, or a table's first
(define (go-to! b id)
  (define t (and id (store-thing (now b) id)))
  (define table (and t (if (eq? 'table (thing-kind t)) id (record-table-id (now b) id))))
  (when table
    (with-transaction
      (unless (equal? table (signal-peek (book-table b)))
        (signal-set! (book-table b) table) (signal-set! (book-wanted b) (hash)) (signal-set! (book-by b) #f) (signal-set! (book-part b) #f))
      (signal-update! (book-state b) work-pause)
      (signal-set! (book-mode b) 'browse)
      (signal-set! (book-record b) (if (eq? 'table (thing-kind t)) #f id))
      (unless (memf (lambda (r) (equal? id (thing-id r))) (signal-peek (book-found b))) (signal-set! (book-wanted b) (hash)))
      (keep-place! b))))
;; whole?: chosen and not typed, so it is a step of its own
(define (edit! b id f v #:whole? [whole? #f])
  (change! b (format "Edit ~a" (field-label f)) (lambda (s) (if (store-thing s id) (set-field s id (field-key f) v) s)) #:group (and (not whole?) (list 'edit id (field-id f)))))
;; What is given in words, as a person would type it
(define (write! b id f words)
  (define wrong (text-problem f words))
  (cond [(equal? "formula" (field-type f)) (off-because (format "~a is worked out, so it can't be set." (field-label f)))]
        [(not (equal? (store-value (now b) (field-id f) 'table) (record-table-id (now b) id))) (off-because (format "~a has no field ~a." (record-title (now b) id) (field-label f)))]
        [wrong (off-because (format "~a can't be ~s. It needs: ~a." (field-label f) words wrong))]
        [else (change! b (format "Edit ~a" (field-label f)) (lambda (s) (put-text s id f words)))]))
(define (new-record! b table [name ""])
  (define new #f)
  (with-transaction
    (change! b "New Record" (lambda (s) (define-values (t id) (add-record s table)) (set! new id) (put-text t id (title-field t table) name)))
    (signal-set! (book-wanted b) (hash))
    (signal-set! (book-shown-as b) 'form)
    (go-to! b new)))
(define (delete-record! b id)
  (define ids (map thing-id (signal-peek (book-found b))))
  (define at (index-of ids id))
  (define left (remove id ids))
  (with-transaction
    (change! b (format "Delete ~a" (record-title (now b) id)) (lambda (s) (remove-thing s id)))
    (when (equal? id (signal-peek (book-record b))) (signal-set! (book-record b) (and at (pair? left) (list-ref left (min at (sub1 (length left)))))))))
;; A name in a field that leads to another table. One that is new there becomes a record.
(define (lead-to! b record f name)
  (define s (now b))
  (when (store-thing s record)
    (define new? (and (not (string=? "" (string-trim name))) (field-to f) (not (record-called s (field-to f) name))))
    (change! b (format "Edit ~a" (field-label f)) (lambda (s) (put-text s record f name)))
    (when new? (say! b (format "~a is new in ~a." (string-trim name) (table-name s (field-to f)))))))
;; A new record that leads here, by the field that does it
(define (add-related! b record f name)
  (unless (string=? "" (string-trim name))
    (define table (store-value (now b) (field-id f) 'table))
    (change! b (format "New ~a" (string-trim name))
             (lambda (s) (define-values (s1 id) (add-record s table)) (put-text (set-field s1 id (field-key f) record) id (title-field s1 table) name)))))

;; Undo and Redo, which go to the record that they changed
(define (move! b f)
  (define old (now b))
  (with-transaction
    (signal-update! (book-state b) f)
    (define ids (remove-duplicates (for/list ([d (in-list (work-differences old (now b)))]) (first (second d)))))
    (go-to! b (and (= 1 (length ids)) (record-table-id (now b) (first ids)) (first ids)))
    (keep-place! b)))
(define (take-back! b m)
  (define r (work-take-back (signal-peek (book-state b)) (moment-id m)))
  (cond [(off-because? r) r] [else (back-to-now! b) (move! b (lambda (_) r))]))

(define (begin-find! b) (with-transaction (signal-set! (book-wanted b) (hash)) (signal-set! (book-shown-as b) 'form) (signal-set! (book-mode b) 'find)))
(define (finding? b) (for/or ([t (in-hash-values (signal-ref (book-wanted b)))]) (not (string=? t ""))))
(define (show-all! b) (with-transaction (signal-set! (book-wanted b) (hash)) (leave-mode! b)))
(define (leave-mode! b)
  (with-transaction
    (signal-set! (book-mode b) 'browse)
    (define rs (signal-peek (book-found b)))
    (unless (or (null? rs) (memf (lambda (r) (equal? (thing-id r) (signal-peek (book-record b)))) rs)) (signal-set! (book-record b) (thing-id (first rs))))))

;; ---- making -----------------------------------------------------------------------------------------

(define (chosen-field b) (signal-map (lambda (id ps) (let ([p (findf (lambda (p) (equal? id (part-id p))) ps)]) (and p (part-field p)))) (book-part b) (book-parts b)))
(define (choose-field! b part) (with-transaction (signal-set! (book-part b) part) (when part (signal-set! (book-panel b) 'field))))
(define (make-table! b words)
  (define name (string-trim words))
  (cond [(string=? name "") (off-because "A table needs a name.")]
        [(table-called (now b) name) (off-because (format "There is a table called ~a already." name))]
        [else
         (define made #f)
         (with-transaction
           (change! b (format "New Table ~a" name) (lambda (s) (define-values (s1 id) (new-table s name)) (set! made id) s1))
           (go-to! b made))]))
;; words: a name, or a name = a formula
(define (make-field! b table words [kind "text"] #:choices [choices '()] #:to [to #f])
  (define-values (name formula) (read-new-field words))
  (define read (and formula (parse-formula formula)))
  (define type (if formula "formula" kind))
  (cond [(string=? name "") (off-because "A field needs a name.")]
        [(field-called (now b) table name) (off-because (format "~a has a field called ~a already." (table-name (now b) table) name))]
        [(wrong? read) (off-because (wrong-words read))]
        [(and (equal? type "formula") (not formula)) (off-because (format "Say how it is worked out: ~a = a formula." name))]
        [(and (equal? type "link") (not to)) (off-because "Say to which table it leads.")]
        [else
         (define made #f)
         (with-transaction
           (change! b (format "New Field ~a" name)
                    (lambda (s) (define-values (s1 id) (new-field s table name type #:formula (or formula "") #:choices choices #:to to #:width (cond [formula 4] [(equal? type "long") 12] [else 6]))) (set! made id) s1))
           (define p (findf (lambda (p) (equal? made (field-id (part-field p)))) (signal-peek (book-parts b))))
           (when p (choose-field! b (part-id p))))]))
(define (drop-field! b f)
  (with-transaction (change! b (format "Remove Field ~a" (field-label f)) (lambda (s) (remove-field s (field-id f)))) (choose-field! b #f)))
(define (set-kind! b f kind [to #f]) (change! b (format "Change What ~a Holds" (field-label f)) (lambda (s) (set-field-kind s (field-id f) kind to))))
(define (table-of-field! b f [wanted ""])
  (define base (let ([l (field-label f)]) (cond [(not (string=? "" (string-trim wanted))) (string-trim wanted)] [(string-suffix? l "s") l] [else (string-append l "s")])))
  (define name (if (table-called (now b) base) (for/first ([i (in-naturals 2)] #:unless (table-called (now b) (format "~a ~a" base i))) (format "~a ~a" base i)) base))
  (cond
    [(member (field-type f) '("formula" "link")) (off-because (format "~a holds no names of its own." (field-label f)))]
    [else
     (change! b (format "Make ~a a Table" name) (lambda (s) (define-values (s1 _) (table-from-field s (field-id f) name)) s1))
     (define n (length (table-records (now b) (table-called (now b) name))))
     (say! b (format "~a is a table now, with ~a record~a. ~a leads to them." name n (if (= n 1) "" "s") (field-label f)))]))
(define (write-formula! b f text) (change! b (format "Edit Formula of ~a" (field-label f)) (lambda (s) (set-formula s (field-id f) text)) #:group (list 'formula (field-id f))))
(define (set-field-part! b f key v label) (change! b label (lambda (s) (set-field s (field-id f) key v)) #:group (list key (field-id f))))
(define (move-box! b id row column) (change! b "Move a Box" (lambda (s) (place-part s id row column)) #:group (list 'move id)))
(define (size-box! b id width lines) (change! b "Size a Box" (lambda (s) (size-part s id width lines)) #:group (list 'size id)))

;; ---- the past ---------------------------------------------------------------------------------------

(define (look-back! b m)
  (define v (moment-value m))
  (cond
    [(null? (tables v)) (off-because "Nothing was there yet.")]
    [else
     (define there (make-book (work v) #:author (book-author b) #:live? #f))
     (go-to! there (signal-peek (book-record b)))
     (go-to! there (moment-about m))
     (signal-set! (book-then b) (cons m there))]))
(define (back-to-now! b) (signal-set! (book-then b) #f))
;; The record that is looked at becomes what it was, whether it was changed or deleted since. That is a step like others.
(define (bring-record-back! b)
  (define old (cdr (signal-peek (book-then b))))
  (define id (signal-peek (book-record old)))
  (when id
    (with-transaction
      (change! b (format "Bring Back ~a" (record-title (now old) id)) (lambda (s) (if (store-thing s (record-table-id (now old) id)) (hash-set s id (hash-ref (now old) id)) s)))
      (back-to-now! b)
      (if (store-thing (now b) id) (go-to! b id) (say! b "Its table is gone. Bring that back first.")))))

;; ---- from elsewhere ---------------------------------------------------------------------------------

(define (take-in-rows! b name text)
  (define p (plan-import (now b) name (text->rows text)))
  (if (string? p) (say! b p) (with-transaction (say! b #f) (back-to-now! b) (signal-set! (book-plan b) p))))
(define (set-incoming-kind! b i kind)
  (signal-update! (book-plan b)
    (lambda (p) (struct-copy plan p [columns (for/list ([c (in-list (plan-columns p))] [j (in-naturals)]) (if (= i j) (struct-copy incoming c [kind kind] [to (if (equal? kind "link") (or (incoming-to c) (thing-id (first (tables (now b))))) #f)]) c))]))))
(define (finish-import! b)
  (define p (signal-peek (book-plan b)))
  (with-transaction
    (change! b (format "Take In ~a Rows" (length (plan-rows p))) (lambda (s) (run-import s p)))
    (signal-set! (book-plan b) #f)
    (define table (or (plan-table p) (table-called (now b) (plan-name p))))
    (define rs (if table (table-records (now b) table) '()))
    (when (pair? rs) (go-to! b (thing-id (last rs)))))
  (say! b (format "~a rows were taken in. Undo takes all of it back." (length (plan-rows p)))))

;; What both copies changed is proposed: this copy keeps its own until the person takes the other's
(define (bring-in-copy! b theirs name)
  (define-values (v n clashes) (bring-together (signal-peek (book-state b)) theirs))
  (define who (let ([ss (work-steps theirs)]) (if (pair? ss) (work-step-author (first ss)) name)))
  (define-values (s t) (values (now b) (work-value theirs)))
  ;; as when one copy took a table away and the other added to it
  (define wrong (problem-in v))
  (if wrong (say! b (format "The two don't go together. ~a." wrong)) (take-over! b v n clashes who name s t)))
(define (take-over! b v n clashes who name s t)
  (with-transaction
    (change! b (format "Bring In ~a" name) (lambda (_) v) #:author who)
    (for ([c (in-list clashes)]) (propose! b (clash->proposal c s t name)))
    (when (pair? clashes) (signal-set! (book-panel b) 'proposed))
    (keep-place! b))
  (define apart (length clashes))
  (say! b (format "~a step~a came from ~a.~a" n (if (= n 1) "" "s") name (cond [(= apart 0) " The copies agree."] [(= apart 1) " One thing was changed in both: choose at the right."] [else (format " ~a things were changed in both: choose at the right." apart)]))))
(define (clash->proposal c ours theirs name)
  (match-define (clash id field mine other who) c)
  (define (called v) (define t (store-thing v id)) (cond [(not t) #f] [(eq? 'record (thing-kind t)) (record-title v id)] [else (let ([l (store-value v id (if (eq? 'field (thing-kind t)) 'label 'name))]) (if (string? l) l "The form"))]))
  (define f (let ([table (store-value ours id 'table)]) (and field (string? table) (findf (lambda (f) (eq? field (field-key f))) (table-fields ours table)))))
  (define (said v x) (let ([t (if f (value-text v f x) (format "~a" x))]) (if (string=? t "") "empty" t)))
  (define title (or (called ours) (called theirs) "Something"))
  (cond
    [field (proposal (format "~a, ~a: take ~a" title (if f (field-label f) field) (said theirs other)) (format "Both copies changed it. Here it is ~a, and ~a has ~a." (said ours mine) name (said theirs other)) who
                     (lambda (v) (if (store-thing v id) (if (eq? other 'absent) (hash-update v id (lambda (e) (hash-remove e field))) (set-field v id field other)) "It was deleted since.")))]
    [(eq? other 'absent) (proposal (format "Delete ~a" title) (format "It was deleted in ~a, and changed here." name) who (lambda (v) (remove-thing v id)))]
    [else (proposal (format "Bring back ~a" title) (format "It was deleted here, and changed in ~a." name) who (lambda (v) (hash-set v id other)))]))

(define (propose! b x)
  (define after ((proposal-change x) (now b)))
  (cond [(string? after) after]
        [(equal? after (now b)) "That would change nothing."]
        [(findf (lambda (y) (equal? (proposal-title x) (proposal-title y))) (signal-peek (book-proposed b))) "That is proposed already."]
        [else (signal-update! (book-proposed b) (lambda (xs) (append xs (list x)))) #f]))
;; A yes makes one step, in the name of who proposed it, and its label says who said yes
(define (answer! b x yes?)
  (define after (and yes? ((proposal-change x) (now b))))
  (cond [(string? after) (off-because after)]
        [else
         (with-transaction
           (signal-update! (book-proposed b) (lambda (xs) (remq x xs)))
           (when after
             (back-to-now! b)
             (change! b (format "~a (~a said yes)" (proposal-title x) (book-author b)) (lambda (_) after) #:author (proposal-author x))
             (keep-place! b)))]))
