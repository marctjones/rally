#lang racket/base
;; Lists of a rich text (rally #435). An item is a paragraph with 'list-level; no list is kept as a thing of its own. What an item is
;; numbered follows from the paragraphs before it, and is never in the text.
;;
;;   'list-level     an integer from 1, the outermost
;;   'list-marker    'bullet, which is meant without it; a way to count: 'decimal, 'lower-letter, 'upper-letter, 'lower-roman, 'upper-roman; or
;;                   'none, for one more paragraph of the item before it, which shows no marker and is not counted
;;   'list-format    a string, what is shown: "(%2)" and "%1.%2" have the numbers of the first and the second level in them. Without it,
;;                   the item's own number and a period. Of a bullet, what is shown for it
;;   'list-start     the item's number, an integer from 0; or 'continue: it goes on from the last number of its level, whatever was between
;;
;;   (list-items d)              the items of all of d, a hasheqv from where the line break of each is to a list-item
;;   (text-list-item d pos)      the list-item of the paragraph that pos is in, or #f when it is none or shows no marker
;;   (text-list-marker d pos)    what the paragraph that pos is in shows before it, or #f when it is no item or shows nothing
;;   (list-item-differences old new c)    where items that c, a change set, left in place show something else, as (cons at at)
;;   (list-items-moved? old new c)        whether the items of new are those of old at the places that c moves them to, and none shows something else. What is
;;                               known of old is taken along: items are counted again only from the edit to where the counts are as they were before it,
;;                               and list-items of new then counts nothing
;;   (without-needless-starts st)    a styled text without the numbers of items that counting gives them anyway
;;
;; Choices:
;; - A paragraph that is no item ends all lists: the next item starts at 1. So does a cell's end. The first item of a list then needs no
;;   mark, which would be lost when that item is deleted. What goes on after other text says 'continue, and still counts by itself when
;;   items before it come and go.
;; - An item ends the counting of the levels inside it, and a bullet that of its own level too.
;; - Counting is by level only. Another marker or format does not start a list, so changing how one item looks renumbers nothing.
;; - A level that nothing was counted on shows as its first number.
(require racket/list racket/string "rope.rkt" "properties.rkt" "document-changes.rkt" "breaks.rkt" "changes.rkt" "styled-text.rkt" "number-words.rkt")
(provide (struct-out list-item) list-items text-list-item text-list-marker list-item-differences list-items-moved? without-needless-starts)

;; number: #f for a bullet. label: the string shown, "" for none
(struct list-item (level marker number label) #:transparent)

;; ---- counting -----------------------------------------------------------------------------------------

;; numbers: level -> (cons number its-text) for those counted so far. ended?: there was a paragraph since that is no item.
(struct counts (numbers ended?) #:transparent)
(define no-counts (counts (hasheqv) #f))
(define (end-lists c) (if (counts-ended? c) c (counts (counts-numbers c) #t)))
(define (numbers-below numbers level) (for/hasheqv ([(l n) (in-hash numbers)] #:when (< l level)) (values l n)))

;; -> the item with these attributes, and the counts after it
(define (count-item c attributes)
  (define level (hash-ref attributes 'list-level))
  (define marker (hash-ref attributes 'list-marker 'bullet))
  (define format (hash-ref attributes 'list-format #f))
  (define start (hash-ref attributes 'list-start #f))
  (define numbers (if (and (counts-ended? c) (not start)) (hasheqv) (counts-numbers c)))
  (define outer (numbers-below numbers level))
  (case marker
    [(none) (values (list-item level marker #f "") c)]
    [(bullet) (values (list-item level marker #f (or format "\u2022")) (counts outer #f))]
    [else
     (define number
       (cond [(exact-integer? start) start]
             [(hash-ref numbers level #f) => (lambda (n) (add1 (car n)))]
             [else 1]))
     (define now (hash-set outer level (cons number (number->marker number marker))))
     (values (list-item level marker number (label-of (or format (string-append "%" (number->string level) ".")) now level)) (counts now #f))]))
(define (label-of format numbers level)
  (regexp-replace* #px"%([1-9])" format
                   (lambda (_all digit)
                     (define l (string->number digit))
                     (cond [(hash-ref numbers l #f) => cdr] [(< l level) "1"] [else ""]))))

;; ---- the items of a text ------------------------------------------------------------------------------

(define item-keys '(list-level list-marker list-format list-start ends))
;; Where the items' breaks are from a up to b, first to last, each as (cons at attributes). Only what the properties say is looked at,
;; for a long text is mostly no list.
(define (item-breaks d a b)
  (define text (document-text d))
  (define ranges (if (< a b) (filter (lambda (r) (memq (third r) item-keys)) (property-set-in (document-properties d) a b)) '()))
  (cond
    [(not (for/or ([r (in-list ranges)]) (eq? (third r) 'list-level))) '()]
    [else
     (define said (make-hasheqv))      ; at -> attributes, for every break that one of the ranges has
     (for ([r (in-list ranges)])
       (define-values (from to key value) (apply values r))
       (when (or (eq? key 'ends) (paragraph-attribute? key value))
         (for ([at (in-list (breaks-of text (max a from) (min b to)))]) (hash-update! said at (lambda (h) (hash-set h key value)) (hasheq)))))
     (sort (for/list ([(at attributes) (in-hash said)] #:when (hash-ref attributes 'list-level #f)) (cons at attributes)) < #:key car)]))
(define (breaks-of text from to)
  (if (= to (add1 from))
      (if (char=? (rope-char-ref text from) #\newline) (list from) '())
      (for/list ([ch (in-string (rope-ref-string text from to))] [at (in-naturals from)] #:when (char=? ch #\newline)) at)))

;; One of those breaks, counted. joined?: the line before it is one of them too. before: the counts it was given. item: #f for the end of a row
;; or a table. Where it is stands beside it, as (cons at counted), so that an edit before it leaves it as it is.
(struct counted (attributes joined? before item))
;; -> the break counted after one that left the counts c, and the counts after it
(define (count-break attributes joined? c)
  (define before (if joined? c (end-lists c)))
  (define kind (hash-ref attributes 'ends #f))
  (cond
    [(memq kind '(row table)) (values (counted attributes joined? before #f) (end-lists before))]
    [else
     (define-values (item after) (count-item before attributes))
     (values (counted attributes joined? before item) (if (eq? kind 'cell) (end-lists after) after))]))
(define (counts-after k) (let-values ([(_again after) (count-break (counted-attributes k) (counted-joined? k) (counted-before k))]) after))

;; breaks counted after one on the line last, #f for none, that left the counts c. -> them last to first, before those of done; and last and c after them
(define (count-breaks text breaks last c done)
  (for/fold ([done done] [last last] [c c]) ([b (in-list breaks)])
    (define line (rope-offset->line text (car b)))
    (define-values (k after) (count-break (cdr b) (and last (= line (add1 last))) c))
    (values (cons (cons (car b) k) done) line after)))
(define (count-all d)
  (define text (document-text d))
  (define-values (done _last _c) (count-breaks text (item-breaks d 0 (rope-length text)) #f no-counts '()))
  (reverse done))
(define (items-of breaks) (for/fold ([h (hasheqv)]) ([b (in-list breaks)]) (define item (counted-item (cdr b))) (if item (hash-set h (car b) item) h)))

;; A view asks for each part of a text it shows, and a flow before and after an edit: those of the last texts are kept.
;; moved: what list-items-moved? answered when these were taken along, as (vector known-of-old c answer), the first two held weakly
(struct known (properties breaks items moved))
(define all-known (make-weak-hasheq))      ; a text -> the last two known of it, for an edit of properties alone has one text before and after
(define (known-of d)
  (for/first ([k (in-list (hash-ref all-known (document-text d) '()))] #:when (eq? (known-properties k) (document-properties d))) k))
(define (know! d k)
  (define others (filter (lambda (o) (not (eq? (known-properties o) (known-properties k)))) (hash-ref all-known (document-text d) '())))
  (hash-set! all-known (document-text d) (cons k (if (pair? others) (list (first others)) '()))))
(define (list-items d)
  (known-items
   (or (known-of d)
       (let* ([breaks (count-all d)] [k (known (document-properties d) breaks (items-of breaks) #f)])
         (know! d k)
         k))))

;; What an item shows goes by the breaks of all lines and what the properties say of them, item-keys (rally #710, #728).
(define (list-items-moved? old new c)
  (define was (known-of old))
  (define had (and was (known-of new)))
  (define told (and had (known-moved had)))
  (cond
    [(not was) #f]
    [(eq? was had) (changes-empty? c)]
    [(and told (eq? (weak-box-value (vector-ref told 0)) was) (eq? (weak-box-value (vector-ref told 1)) c)) (vector-ref told 2)]
    [else
     (define-values (breaks answer) (breaks-after was old new c))
     (know! new (known (document-properties new) breaks (if (eq? breaks (known-breaks was)) (known-items was) (items-of breaks))
                       (vector (make-weak-box was) (make-weak-box c) answer)))
     answer]))

;; -> the breaks of new, and whether they are those of old, moved, and count as they did
(define (breaks-after was old new c)
  (define text (document-text new))
  (define ranges (changes-ranges c))
  (define moved-by (- (rope-length text) (rope-length (document-text old))))
  (define differences
    (property-set-differences (property-set-map (document-properties old) c) (document-properties new) (lambda (kv) (and (memq (car kv) item-keys) kv))))
  (cond
    [(and (null? ranges) (null? differences)) (values (known-breaks was) #t)]
    [else
     ;; the edit goes from a up to b in new, and what is at old-end or after it in old was moved
     (define old-end (if (null? ranges) 0 (second (last ranges))))
     (define a (apply min (append (if (null? ranges) '() (list (first (first ranges)))) (map car differences))))
     (define b (apply max (+ old-end moved-by) (map cdr differences)))
     (define-values (before from-edit) (splitf-at (known-breaks was) (lambda (k) (< (car k) a))))
     (define-values (gone after) (splitf-at from-edit (lambda (k) (or (< (car k) old-end) (< (+ (car k) moved-by) b)))))
     (define inside (item-breaks new a b))
     (cond
       [(and (null? gone) (null? inside) (null? after)) (values (known-breaks was) #t)]
       [else
        (define at-edit (and (pair? before) (last before)))
        (define-values (done last-line counts-there)
          (count-breaks text inside (and at-edit (rope-offset->line text (car at-edit))) (if at-edit (counts-after (cdr at-edit)) no-counts) (reverse before)))
        (define (moved ks) (if (eqv? moved-by 0) ks (for/list ([k (in-list ks)]) (cons (+ (car k) moved-by) (cdr k)))))
        ;; those after the edit, until one is given the counts it had: from there on all is as it was
        (let count ([after (moved after)] [c counts-there] [joined? (and last-line (pair? after) (= (rope-offset->line text (+ (car (first after)) moved-by)) (add1 last-line)))]
                                          [done done] [same? (and (null? gone) (null? inside))])
          (cond
            [(null? after) (values (reverse done) same?)]
            [else
             (define-values (at k) (values (car (first after)) (cdr (first after))))
             (define-values (now c-after) (count-break (counted-attributes k) joined? c))
             (define done* (cons (cons at now) done))
             (cond
               [(equal? (counted-before now) (counted-before k)) (values (append (reverse done*) (rest after)) same?)]
               [else
                (count (rest after) c-after (and (pair? (rest after)) (counted-joined? (cdr (second after)))) done*
                       (and same? (equal? (counted-item now) (counted-item k))))])]))])]))

(define (text-list-item d pos)
  (define b (break-after d pos))
  (define item (and b (hash-ref (list-items d) (line-break-pos b) #f)))
  (and item (non-empty-string? (list-item-label item)) item))
(define (text-list-marker d pos) (let ([item (text-list-item d pos)]) (and item (list-item-label item))))

(define (list-item-differences old new c)
  (cond
    [(or (eq? old new) (hash-empty? old) (hash-empty? new)) '()]
    [else
     (define len (changes-new-length c))
     (for*/list ([(at item) (in-hash old)]
                 [now (in-value (changes-map-pos c at #:side 'after))]
                 [new-item (in-value (and (<= now len) (hash-ref new now #f)))]
                 #:when (and new-item (not (equal? (list-item-label item) (list-item-label new-item)))))
       (cons now now))]))

;; A reader gives every item the number that the other program showed. Those that follow by themselves go, so that the list counts on.
(define (without-needless-starts st)
  (define properties (styled-text-properties st))
  (cond
    [(not (for/or ([r (in-list properties)]) (eq? (third r) 'list-start))) st]
    [else
     (define needed      ; as (cons at start), first to last
       (for*/list ([b (in-list (count-all (document (string->rope (styled-text-string st)) (property-set-paste empty-property-set 0 properties))))]
                   [k (in-value (cdr b))]
                   [start (in-value (hash-ref (counted-attributes k) 'list-start #f))]
                   #:when (and start (counted-item k))
                   #:unless (let-values ([(alone _after) (count-item (counted-before k) (hash-remove (counted-attributes k) 'list-start))])
                              (equal? (list-item-number (counted-item k)) (list-item-number alone))))
         (cons (car b) start)))
     (styled-text (styled-text-string st)
                  (append (filter (lambda (r) (not (eq? (third r) 'list-start))) properties)
                          (for/list ([n (in-list needed)]) (list (car n) (add1 (car n)) 'list-start (cdr n)))))]))
