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
;;   (list-items-moved? old new c)        whether the items of new are those of old at the places that c moves them to, and none shows something else. It looks
;;                               only at what changed, and list-items of new then counts nothing: so a letter typed into a long text costs what a letter does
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
(struct counts (numbers ended?))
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
;; Where the items' breaks are, first to last, each as (cons at attributes). Only what the properties say is looked at, for a long text
;; is mostly no list.
(define (item-breaks d)
  (define text (document-text d))
  (define ranges (filter (lambda (r) (memq (third r) item-keys)) (property-set->list (document-properties d))))
  (cond
    [(not (for/or ([r (in-list ranges)]) (eq? (third r) 'list-level))) '()]
    [else
     (define said (make-hasheqv))      ; at -> attributes, for every break that one of the ranges has
     (for ([r (in-list ranges)])
       (define-values (from to key value) (apply values r))
       (when (or (eq? key 'ends) (paragraph-attribute? key value))
         (for ([at (in-list (breaks-of text from to))]) (hash-update! said at (lambda (h) (hash-set h key value)) (hasheq)))))
     (sort (for/list ([(at attributes) (in-hash said)] #:when (hash-ref attributes 'list-level #f)) (cons at attributes)) < #:key car)]))
(define (breaks-of text from to)
  (if (= to (add1 from))
      (if (char=? (rope-char-ref text from) #\newline) (list from) '())
      (for/list ([ch (in-string (rope-ref-string text from to))] [at (in-naturals from)] #:when (char=? ch #\newline)) at)))

;; proc is called for each item with the counts before it, and gives a value for it and the counts after it: -> at -> value
(define (fold-items d proc)
  (define text (document-text d))
  (for/fold ([found (hasheqv)] [c no-counts] [line -1] #:result found) ([at+attributes (in-list (item-breaks d))])
    (define-values (at attributes) (values (car at+attributes) (cdr at+attributes)))
    (define here (rope-offset->line text at))
    (define kind (hash-ref attributes 'ends #f))
    (cond
      [(memq kind '(row table)) (values found (end-lists c) here)]
      [else
       (define-values (value after) (proc (if (= here (add1 line)) c (end-lists c)) attributes))
       (values (hash-set found at value) (if (eq? kind 'cell) (end-lists after) after) here)])))

;; A view asks for each part of a text it shows, and a flow before and after an edit: those of the last texts are kept.
(define known (make-weak-hasheq))      ; a text -> (cons properties items)
(define (list-items d)
  (define-values (text properties) (values (document-text d) (document-properties d)))
  (define last (hash-ref known text #f))
  (cond
    [(and last (eq? (car last) properties)) (cdr last)]
    [else
     (define items (fold-items d count-item))
     (hash-set! known text (cons properties items))
     items]))

;; What an item shows goes by the breaks of all lines and what the properties say of them, item-keys. An edit that takes or brings no break, and after
;; which the properties say the same there, leaves every item as it was (rally #710).
(define (list-items-moved? old new c)
  (define last (hash-ref known (document-text old) #f))
  (define-values (text properties) (values (document-text new) (document-properties new)))
  (define (break-in? text from to) (and (< from to) (for/or ([ch (in-string (rope-ref-string text from to))]) (char=? ch #\newline))))
  (define same?
    (and last (eq? (car last) (document-properties old))
         (not (for/or ([r (in-list (changes-ranges c))])
                (define-values (from to size) (apply values r))
                (define at (changes-map-pos c from))
                (or (break-in? (document-text old) from to) (break-in? text at (+ at size)))))
         (null? (property-set-differences (property-set-map (document-properties old) c) properties (lambda (kv) (and (memq (car kv) item-keys) kv))))))
  (define had (hash-ref known text #f))
  (when (and same? (not (and had (eq? (car had) properties))))
    (hash-set! known text (cons properties (if (changes-empty? c) (cdr last) (for/hasheqv ([(at item) (in-hash (cdr last))]) (values (changes-map-pos c at #:side 'after) item))))))
  same?)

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
     (define starts
       (fold-items (document (string->rope (styled-text-string st)) (property-set-paste empty-property-set 0 properties))
                   (lambda (c attributes)
                     (define-values (item after) (count-item c attributes))
                     (define-values (alone _after) (count-item c (hash-remove attributes 'list-start)))
                     (values (and (not (equal? (list-item-number item) (list-item-number alone))) (hash-ref attributes 'list-start #f)) after))))
     (styled-text (styled-text-string st)
                  (append (filter (lambda (r) (not (eq? (third r) 'list-start))) properties)
                          (for/list ([at (in-list (sort (hash-keys starts) <))] #:when (hash-ref starts at)) (list at (add1 at) 'list-start (hash-ref starts at)))))]))
