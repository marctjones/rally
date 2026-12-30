#lang racket/base
;; What a fieldbook's window knows, without the window: the desk of the records demos (../records/desk.rkt), and beside it which moment of
;; the past is looked at, what is taken in from elsewhere, and what was proposed.
(require racket/contract/base racket/list racket/string (except-in "../../../rally/main.rkt" step-number)
         "../base/store.rkt" "../base/formula.rkt" "../base/merge.rkt" "../records/model.rkt" "../records/desk.rkt" "making.rkt" "changes.rkt" "importing.rkt")
(provide
 (contract-out
  [struct book ([desk desk?] [then signal?] [plan signal?] [proposed signal?] [panel signal?] [news signal?])]
  [make-book (->* (store? #:author string?) (#:by (or/c #f string?)) book?)]
  [choose-field! (-> book? (or/c #f string?) any)]
  [chosen-field (-> book? signal?)]
  [say! (-> book? (or/c #f string?) any)]
  ;; ---- making
  [make-table! (-> book? string? (or/c #f string?))]
  [make-field! (-> book? string? (or/c #f string?))]                  ; both: what is wrong, or #f
  [drop-field! (-> book? field? any)]
  [set-kind! (->* (book? field? string?) ((or/c #f string?)) any)]
  [table-of-field! (-> book? field? any)]
  [write-formula! (-> book? field? string? any)]
  [lead-to! (-> book? string? field? string? any)]
  [add-related! (-> book? string? field? string? any)]
  ;; ---- the past
  [look-back! (-> book? step? any)]
  [back-to-now! (-> book? any)]
  [bring-record-back! (-> book? any)]
  ;; ---- from elsewhere
  [take-in-rows! (-> book? string? string? any)]
  [set-incoming-kind! (-> book? exact-nonnegative-integer? string? any)]
  [finish-import! (-> book? any)]
  [bring-in-copy! (-> book? store? string? any)]
  [propose! (-> book? any/c any/c any/c string? string?)]
  [answer! (-> book? suggestion? boolean? any)]))

;; then: #f, or (cons step desk), a desk on the file as it was after that step. plan: #f or a plan of rows to take in.
;; panel: 'field, 'history or 'proposed, at the right. news: a line to read, or #f
(struct book (desk then plan proposed panel news))
;; It opens at the record that was changed last
(define (make-book start #:author author #:by [by #f])
  (define d (make-desk start #:author author #:by by))
  (define newest (for*/first ([x (in-list (store-steps start))] [id (in-value (step-about start x))] #:when id) id))
  (when newest (go-to! d newest))
  (book d (signal #f) (signal #f) (signal '()) (signal 'history) (signal #f)))

(define (now b) (desk-now (book-desk b)))
(define (table-now b) (signal-peek (desk-table (book-desk b))))
(define (say! b words) (signal-set! (book-news b) words))
(define (chosen-field b)
  (define d (book-desk b))
  (signal-map (lambda (id ps) (let ([p (findf (lambda (p) (equal? id (part-id p))) ps)]) (and p (part-field p)))) (desk-part d) (desk-parts d)))
(define (choose-field! b part) (with-transaction (signal-set! (desk-part (book-desk b)) part) (when part (signal-set! (book-panel b) 'field))))
(define (choose-field-of! b field-id)
  (define p (findf (lambda (p) (equal? field-id (field-id* p))) (signal-peek (desk-parts (book-desk b)))))
  (when p (choose-field! b (part-id p))))
(define (field-id* p) (field-id (part-field p)))

;; ---- making -----------------------------------------------------------------------------------------

(define (make-table! b words)
  (define name (string-trim words))
  (define d (book-desk b))
  (cond [(string=? name "") #f]
        [(table-called (now b) name) "There is a table of that name."]
        [else
         (define made #f)
         (with-transaction
           (change! d (format "New Table ~a" name) (lambda (s) (define-values (s1 id) (new-table s name)) (set! made id) s1))
           (signal-set! (desk-table d) made) (signal-set! (desk-by d) #f) (signal-set! (desk-record d) #f) (signal-set! (desk-part d) #f)
           (new-record! d))
         #f]))
(define (make-field! b words)
  (define-values (name formula) (read-new-field words))
  (define read (and formula (parse-formula formula)))
  (cond [(string=? name "") #f]
        [(field-called (now b) (table-now b) name) "There is a field of that name."]
        [(wrong? read) (wrong-words read)]
        [else
         (define made #f)
         (with-transaction
           (change! (book-desk b) (format "New Field ~a" name)
                    (lambda (s) (define-values (s1 id) (new-field s (table-now b) name (if formula "formula" "text") #:formula (or formula "") #:width (if formula 4 6))) (set! made id) s1))
           (choose-field-of! b made))
         #f]))
(define (drop-field! b f)
  (with-transaction (change! (book-desk b) (format "Remove Field ~a" (field-label f)) (lambda (s) (remove-field s (field-id f)))) (choose-field! b #f)))
(define (set-kind! b f kind [to #f]) (change! (book-desk b) (format "Change What ~a Holds" (field-label f)) (lambda (s) (set-field-kind s (field-id f) kind to))))
(define (table-of-field! b f)
  (define base (let ([l (field-label f)]) (if (string-suffix? l "s") l (string-append l "s"))))
  (define name (if (table-called (now b) base) (for/first ([i (in-naturals 2)] #:unless (table-called (now b) (format "~a ~a" base i))) (format "~a ~a" base i)) base))
  (change! (book-desk b) (format "Make ~a a Table" name) (lambda (s) (define-values (s1 _) (table-from-field s (field-id f) name)) s1))
  (define n (length (table-records (now b) (table-called (now b) name))))
  (say! b (format "~a is a table now, with ~a record~a. ~a leads to them." name n (if (= n 1) "" "s") (field-label f))))
(define (write-formula! b f text) (change! (book-desk b) (format "Edit Formula of ~a" (field-label f)) (lambda (s) (set-formula s (field-id f) text)) #:group (list 'formula (field-id f))))
;; A name in a field that leads to another table. One that is new there becomes a record.
(define (lead-to! b record f name)
  (define s (now b))
  (when (store-thing s record)
    (define new? (and (not (string=? "" (string-trim name))) (field-to f) (not (record-called s (field-to f) name))))
    (change! (book-desk b) (format "Edit ~a" (field-label f)) (lambda (s) (put-text s record f name)))
    (when new? (say! b (format "~a is new in ~a." (string-trim name) (table-name s (field-to f)))))))
;; A new record that leads here, by the field that does it
(define (add-related! b record f name)
  (unless (string=? "" (string-trim name))
    (define table (store-value (now b) (field-id f) 'table))
    (change! (book-desk b) (format "New ~a" (string-trim name))
             (lambda (s) (define-values (s1 id) (add-record s table)) (put-text (set-field s1 id (field-key f) record) id (title-field s1 table) name)))))

;; ---- the past ---------------------------------------------------------------------------------------

(define (look-back! b x)
  (define d (book-desk b))
  (define s (store-after (now b) x))
  (define there (and (pair? (tables s)) (make-desk s #:author (desk-author d))))
  (cond
    [(not there) (say! b "Nothing was there yet.")]
    [else
     (define (look! id) (when (and id (record-table-id s id)) (go-to! there id)))
     (look! (signal-peek (desk-record d)))
     (look! (step-about s x))
     (signal-set! (book-then b) (cons x there))]))
(define (back-to-now! b) (signal-set! (book-then b) #f))
;; The record that is looked at gets all its fields as they were. It is a step like others, so it can be taken back too.
(define (bring-record-back! b)
  (define t (signal-peek (book-then b)))
  (define old (and t (signal-peek (desk-current (cdr t)))))
  (when old
    (define d (book-desk b))
    (define id (thing-id old))
    (define title (record-title (desk-now (cdr t)) id))
    (cond
      [(store-thing (now b) id)
       (with-transaction
         (change! d (format "Bring Back ~a" title)
                  (lambda (s) (for/fold ([s s]) ([f (in-list (table-fields s (thing-field old 'table)))] #:unless (equal? "formula" (field-type f)))
                                (define v (thing-field old (field-key f)))
                                (if (equal? v (thing-field (store-thing s id) (field-key f))) s (set-field s id (field-key f) v)))))
         (back-to-now! b) (go-to! d id))]
      [else
       (define gone (findf (lambda (x) (and (step-standing? (now b) x) (ormap (lambda (c) (and (equal? id (change-id c)) (eq? 'removed (change-field c)) (eq? #t (change-after c)))) (step-changes x)))) (store-steps (now b))))
       (define wrong (if gone (take-back! d gone) "It can't be brought back."))
       (back-to-now! b)
       (say! b wrong)])))

;; ---- from elsewhere ---------------------------------------------------------------------------------

(define (take-in-rows! b name text)
  (define p (plan-import (now b) name (text->rows text)))
  (if (string? p) (say! b p) (with-transaction (say! b #f) (back-to-now! b) (signal-set! (book-plan b) p))))
(define (set-incoming-kind! b i kind)
  (signal-update! (book-plan b)
    (lambda (p) (struct-copy plan p [columns (for/list ([c (in-list (plan-columns p))] [j (in-naturals)]) (if (= i j) (struct-copy incoming c [kind kind] [to (if (equal? kind "link") (or (incoming-to c) (thing-id (first (tables (now b))))) #f)]) c))]))))
(define (finish-import! b)
  (define p (signal-peek (book-plan b)))
  (define d (book-desk b))
  (with-transaction
    (change! d (format "Take In ~a Rows" (length (plan-rows p))) (lambda (s) (run-import s p)))
    (signal-set! (book-plan b) #f)
    (define table (or (plan-table p) (table-called (now b) (plan-name p))))
    (define new (and table (pair? (table-records (now b) table)) (last (table-records (now b) table))))
    (when new (go-to! d (thing-id new))))
  (say! b (format "~a rows were taken in. Undo takes all of it back." (length (plan-rows p)))))
(define (bring-in-copy! b s name)
  (define d (book-desk b))
  (define n (new-steps (now b) s))
  (show-store! d (merge-stores (now b) s))
  (define apart (length (signal-peek (desk-conflicts d))))
  (signal-set! (book-panel b) 'history)
  (say! b (format "~a step~a came from ~a.~a" n (if (= n 1) "" "s") name (cond [(= apart 0) " The copies agree."] [(= apart 1) " One thing was changed in both: choose at the right."] [else (format " ~a things were changed in both: choose at the right." apart)]))))

;; From outside: it is tried on a copy at once, so that what can't be done is never shown. -> what the assistant hears
(define (propose! b title why changes who)
  (cond
    [(not (and (string? title) (string? why) (<= 1 (string-length title) 120) (<= 1 (string-length why) 400))) "A title and a reason are needed."]
    [else
     (define after (apply-changes (now b) changes))
     (define x (and (store? after) (suggestion title why who changes)))
     (cond [(string? after) after]
           [(member changes (map suggestion-changes (signal-peek (book-proposed b)))) "That is proposed already."]
           [(null? (effects (now b) after)) "That would change nothing."]
           [else (signal-update! (book-proposed b) (lambda (xs) (append xs (list x)))) "The person will be asked."])]))
(define (answer! b x yes?)
  (define d (book-desk b))
  (define after (and yes? (apply-changes (now b) (suggestion-changes x))))
  (cond [(string? after) (say! b after)]
        [else
         (with-transaction
           (when yes? (back-to-now! b))
           (signal-update! (book-proposed b) (lambda (xs) (remq x xs)))
           ;; the person did it, and the list says who had the idea
           (when after (change! d (format "~a (proposed by ~a)" (suggestion-title x) (string-downcase* (suggestion-author x))) (lambda (_) after))))]))
(define (string-downcase* t) (if (string-prefix? t "The ") (string-append "the " (substring t 4)) t))
