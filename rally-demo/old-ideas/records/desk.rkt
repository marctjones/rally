#lang racket/base
;; What a window on records knows, without the window: which store, table, record and view, what is being looked for, and every change a
;; person can make. The views (form.rkt, window.rkt) show its signals and call its procedures.
(require racket/contract/base racket/list (except-in "../../../rally/main.rkt" step-number) "../base/store.rkt" "../base/merge.rkt" "model.rkt")
(provide
 (contract-out
  [struct desk ([author string?] [store signal?] [table signal?] [record signal?] [shown-as signal?] [mode signal?] [wanted signal?] [by signal?] [part signal?]
                [fields signal?] [records signal?] [found signal?] [current signal?] [parts signal?] [conflicts signal?] [round signal?])]
  [make-desk (->* (store? #:author string?) (#:by (or/c #f string?)) desk?)]
  [desk-now (-> desk? store?)]
  [show-store! (-> desk? store? any)]
  [change! (->* (desk? string? (-> store? store?)) (#:group any/c) any)]
  [go-to! (-> desk? string? any)]
  [edit! (->* (desk? string? field? any/c) (#:whole? any/c) any)]
  [new-record! (-> desk? any)]
  [delete-record! (-> desk? any)]
  [undo! (-> desk? any)] [redo! (-> desk? any)] [take-back! (-> desk? step? (or/c #f string?))]
  [begin-find! (-> desk? any)] [show-all! (-> desk? any)] [leave-mode! (-> desk? any)] [change-form! (-> desk? any)]
  [finding? (-> desk? boolean?)]
  [new-box! (-> desk? any)] [put-back! (-> desk? field? any)] [take-off! (-> desk? string? any)]
  [move-box! (-> desk? string? integer? integer? any)] [size-box! (-> desk? string? integer? integer? any)]
  [set-field-part! (-> desk? field? symbol? any/c string? any)]
  [settle! (-> desk? conflict? version? any)]
  [conflict-title (-> store? conflict? string?)]
  [conflict-table (-> store? conflict? (or/c #f string?))]
  [version-words (-> store? conflict? version? string?)]))

;; shown-as: 'form, 'list or 'table. mode: 'browse, 'find or 'change. wanted: what is looked for, by a field's id. by: the field whose
;; contents are the categories. part: the box that is chosen while the form is changed. round: typing in a field is one step until it changes
(struct desk (author store table record shown-as mode wanted by part fields records found current parts conflicts round))

(define (make-desk start #:author author #:by [by #f])
  (define store (signal start))
  (define table (signal (thing-id (first (tables start)))))
  (define wanted (signal (hash)))
  (define fields (computed (lambda () (table-fields (signal-ref store) (signal-ref table)))))
  (define records (computed (lambda () (table-records (signal-ref store) (signal-ref table)))))
  (define found
    (computed (lambda () (define s (signal-ref store)) (define fs (signal-ref fields))
                (define rs (find-records s (signal-ref records) (signal-ref wanted)))
                (if (pair? fs) (sort-records s rs (first fs)) rs))))
  (define record (signal (let ([rs (signal-peek found)]) (and (pair? rs) (thing-id (first rs))))))
  (define by-field (signal (let ([f (findf (lambda (f) (equal? by (field-label f))) (signal-peek fields))]) (and f (field-id f)))))
  (desk author store table record (signal 'form) (signal 'browse) wanted by-field (signal #f) fields records found
        (computed (lambda () (define id (signal-ref record)) (findf (lambda (r) (equal? id (thing-id r))) (signal-ref records))))
        (computed (lambda () (define s (signal-ref store)) (layout-parts s (table-layout s (signal-ref table)))))
        (computed (lambda () (store-conflicts (signal-ref store))))
        (signal 0)))

(define (desk-now d) (signal-peek (desk-store d)))
(define (new-round! d) (signal-update! (desk-round d) add1))
;; Another store in place of this one, as after a meeting: what the person looks at stays where that is still there. Another
;; file has fields of its own, so the categories go by the one of the same name.
(define (show-store! d s)
  (define (named get v) (findf (lambda (f) (equal? v (get f))) (signal-peek (desk-fields d))))
  (define by (named field-id (signal-peek (desk-by d))))
  (with-transaction
    (signal-set! (desk-store d) s)
    (new-round! d)
    (unless (store-thing s (signal-peek (desk-table d)))
      (signal-set! (desk-table d) (thing-id (first (tables s))))
      (signal-set! (desk-by d) (let ([f (and by (named field-label (field-label by)))]) (and f (field-id f))))
      (signal-set! (desk-wanted d) (hash)))
    (keep-place! d)))
(define (keep-place! d)
  (unless (signal-peek (desk-current d)) (signal-set! (desk-record d) (let ([rs (signal-peek (desk-found d))]) (and (pair? rs) (thing-id (first rs)))))))
(define (change! d label proc #:group [group #f])
  (signal-update! (desk-store d) (lambda (s) (store-change s label proc #:author (desk-author d) #:group (and group (cons (signal-peek (desk-round d)) group))))))

;; ---- records ----------------------------------------------------------------------------------------

;; Shows a record, in whatever table it is
(define (go-to! d id)
  (define table (record-table-id (desk-now d) id))
  (when table
    (with-transaction
      (unless (equal? table (signal-peek (desk-table d)))
        (signal-set! (desk-table d) table) (signal-set! (desk-wanted d) (hash)) (signal-set! (desk-by d) #f))
      (new-round! d)
      (signal-set! (desk-mode d) 'browse)
      (signal-set! (desk-record d) id)
      (unless (memf (lambda (r) (equal? id (thing-id r))) (signal-peek (desk-found d))) (signal-set! (desk-wanted d) (hash))))))
;; whole?: chosen and not typed, so it is a step of its own
(define (edit! d id f v #:whole? [whole? #f])
  (change! d (format "Edit ~a" (field-label f)) (lambda (s) (if (store-thing s id) (set-field s id (field-key f) v) s))
           #:group (and (not whole?) (list 'edit id (field-id f)))))
(define (new-record! d)
  (define new #f)
  (with-transaction
    (change! d "New Record" (lambda (s) (define-values (t id) (add-record s (signal-peek (desk-table d)))) (set! new id) t))
    (signal-set! (desk-wanted d) (hash))
    (signal-set! (desk-shown-as d) 'form)
    (go-to! d new)))
(define (delete-record! d)
  (define r (signal-peek (desk-current d)))
  (when r
    (define ids (map thing-id (signal-peek (desk-found d))))
    (define at (or (index-of ids (thing-id r)) 0))
    (define left (remove (thing-id r) ids))
    (with-transaction
      (change! d (format "Delete ~a" (record-title (desk-now d) (thing-id r))) (lambda (s) (remove-entry s (thing-id r))))
      (signal-set! (desk-record d) (and (pair? left) (list-ref left (min at (sub1 (length left)))))))))

;; A step that is taken back shows the record that it was about
(define (go-back! d x)
  (define after (if x (store-take-back (desk-now d) (step-id x) #:author (desk-author d)) "There is nothing to take back."))
  (cond
    [(string? after) after]
    [else
     (with-transaction
       (signal-set! (desk-store d) after)
       (new-round! d)
       (define about (findf (lambda (id) (record-table-id after id)) (map change-id (step-changes x))))
       (if about (when (eq? 'browse (signal-peek (desk-mode d))) (go-to! d about)) (keep-place! d)))
     #f]))
(define (undo! d) (void (go-back! d (own-undo (desk-now d) (desk-author d)))))
(define (redo! d) (void (go-back! d (own-redo (desk-now d) (desk-author d)))))
(define (take-back! d x) (go-back! d x))

;; ---- finding ----------------------------------------------------------------------------------------

(define (begin-find! d) (with-transaction (signal-set! (desk-wanted d) (hash)) (signal-set! (desk-shown-as d) 'form) (signal-set! (desk-mode d) 'find)))
(define (finding? d) (for/or ([t (in-hash-values (signal-ref (desk-wanted d)))]) (not (string=? t ""))))
(define (show-all! d) (with-transaction (signal-set! (desk-wanted d) (hash)) (leave-mode! d)))
(define (leave-mode! d)
  (with-transaction
    (signal-set! (desk-mode d) 'browse)
    (define rs (signal-peek (desk-found d)))
    (unless (or (null? rs) (memf (lambda (r) (equal? (thing-id r) (signal-peek (desk-record d)))) rs)) (signal-set! (desk-record d) (thing-id (first rs))))))

;; ---- the form ---------------------------------------------------------------------------------------

(define (change-form! d) (with-transaction (signal-set! (desk-shown-as d) 'form) (signal-set! (desk-part d) #f) (signal-set! (desk-mode d) 'change)))
(define (layout-now d) (table-layout (desk-now d) (signal-peek (desk-table d))))
;; A box for something new: the field comes to be with it, for every record
(define (new-box! d)
  (define box #f)
  (with-transaction
    (change! d "New Box"
             (lambda (s)
               (define-values (s1 f) (add-field s (signal-peek (desk-table d)) "New field" "text"))
               (define-values (s2 p) (add-part s1 (layout-now d) f (free-row s (layout-now d)) 0 #:width 6))
               (set! box p)
               s2))
    (signal-set! (desk-part d) box)))
(define (put-back! d f)
  (define box #f)
  (with-transaction
    (change! d (format "Put Back ~a" (field-label f))
             (lambda (s) (define-values (t p) (add-part s (layout-now d) (field-id f) (free-row s (layout-now d)) 0 #:width 6)) (set! box p) t))
    (signal-set! (desk-part d) box)))
(define (take-off! d id)
  (with-transaction
    (change! d "Take a Box Off" (lambda (s) (remove-entry s id)))
    (signal-set! (desk-part d) #f)))
(define (move-box! d id row column) (change! d "Move a Box" (lambda (s) (place-part s id row column)) #:group (list 'move id)))
(define (size-box! d id width lines) (change! d "Size a Box" (lambda (s) (size-part s id width lines)) #:group (list 'size id)))
(define (set-field-part! d f key v label) (change! d label (lambda (s) (set-field s (field-id f) key v)) #:group (and (memq key '(label choices)) (list key (field-id f)))))

;; ---- what two copies disagree on --------------------------------------------------------------------

(define (settle! d c v)
  (with-transaction
    (define s (desk-now d))
    (signal-set! (desk-store d) (choose-version s c v (format "Choose for ~a" (conflict-title s c)) #:author (desk-author d)))
    (new-round! d)
    (keep-place! d)))
(define (conflict-field-of s c)
  (define table (store-value s (conflict-id c) 'table))
  (and (string? table) (findf (lambda (f) (eq? (field-key f) (conflict-field c))) (table-fields s table))))
;; The table that the record is in, for one that is removed too
(define (conflict-table s c) (define t (store-value s (conflict-id c) 'table)) (and (eq? 'record (store-value s (conflict-id c) 'kind)) (string? t) t))
(define (conflict-title s c)
  (define id (conflict-id c))
  (define table (conflict-table s c))
  (cond [table
         (define f (first (table-fields s table)))
         (define name (value-text s f (store-value s id (field-key f))))
         (define field (conflict-field-of s c))
         (if field (format "~a: ~a" name (field-label field)) name)]
        [else
         (define label (store-value s id (if (eq? 'field (store-value s id 'kind)) 'label 'name)))
         (format "The form~a: ~a" (if (string? label) (format ", ~a" label) "") (conflict-field c))]))
(define (version-words s c v)
  (define f (conflict-field-of s c))
  (define value (version-value v))
  (cond [(eq? 'removed (conflict-field c)) (if (eq? #t value) "Removed" "Changed, so still needed")]
        [f (let ([t (value-text s f value)]) (if (string=? t "") "(empty)" t))]
        [(list? value) (apply string-append (add-between (map (lambda (x) (format "~a" x)) value) ", "))]
        [else (format "~a" value)]))
