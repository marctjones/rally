#lang racket/base
;; What the parts of a page are (layer 0; docs/DESIGN.md §9 "Printing", rally #766): a heading, a paragraph, a table's cell. A PDF says it to
;; screen readers, in the order it is read. A surface with a marking (gfx.rkt) keeps with what is drawn which part it belongs to; any
;; other has none, and pays nothing.
;;
;;   (part kind over alt columns rows scope leaf? empty?)   one part, the same value on each page that has some of it. kind: the type that PDF has for it,
;;                                 as a symbol: 'H1 to 'H6, 'P, 'L, 'LI, 'Lbl, 'LBody, 'Table, 'TR, 'TH, 'TD, 'Figure, 'Link, 'Note and so on. over: the
;;                                 part it is in, or #f. alt: what stands for it where it is not text, or #f. columns, rows: how many a cell goes
;;                                 over. scope: 'column or 'row for a head of one, or #f. leaf?: nothing in it is a part of its own. empty?: nothing
;;                                 has been drawn in it yet, as in a table's cell without a text, which is there all the same
;;   (make-marking)                what is drawn with it is marked. One marking for all the pages of a document
;;   (marking-part! m key kind ...)    the part that has this key in the one that is drawn now: made the first time, and then the same one
;;   (call-in-part m part thunk)   part is the one drawn now, while thunk runs
;;   (marking-now m)               it, or #f
;;   (marking-notes m)             a table in which a painter keeps what it needs to know from one page to the next
;;   (parts-numbered parts)        -> the parts and what they are in, in the order they are read, each once: (cons part depth), 0 the outermost.
;;                                 A part comes where it, or something in it, is met first
;;   (document-info title author subject language created modified)    what a PDF says about itself: strings, "" for what is not said, and dates or #f
(require "../base/contract.rkt" racket/list)
(define count/c exact-positive-integer?)
(provide
 (contract-out
  [struct part ([kind symbol?] [over (or/c #f part?)] [alt (or/c #f string?)] [columns count/c] [rows count/c] [scope (or/c #f 'column 'row)] [leaf? boolean?] [empty? boolean?])]
  [marking? (-> any/c boolean?)]
  [make-marking (-> marking?)]
  [marking-now (-> marking? (or/c #f part?))]
  [marking-notes (-> marking? hash?)]
  [marking-part! (->* (marking? any/c symbol?) (#:alt (or/c #f string?) #:columns count/c #:rows count/c #:scope (or/c #f 'column 'row) #:leaf? boolean?) part?)]
  [call-in-part (-> marking? part? (-> any) any)]
  [parts-numbered (-> (listof part?) (listof (cons/c part? exact-nonnegative-integer?)))]
  [struct document-info ([title string?] [author string?] [subject string?] [language string?] [created (or/c #f date?)] [modified (or/c #f date?)])]
  [titled (-> string? document-info?)]))

(struct part (kind over alt columns rows scope leaf? [empty? #:mutable]))
;; table: (cons over key) -> part
(struct marking (table [now #:mutable] notes))
(define (make-marking) (marking (make-hash) #f (make-hash)))
(define (marking-part! m key kind #:alt [alt #f] #:columns [columns 1] #:rows [rows 1] #:scope [scope #f] #:leaf? [leaf? #f])
  (define over (marking-now m))
  (hash-ref! (marking-table m) (cons over key) (lambda () (part kind over alt columns rows scope leaf? #t))))
(define (call-in-part m p thunk)
  (define before (marking-now m))
  (dynamic-wind (lambda () (set-marking-now! m p)) thunk (lambda () (set-marking-now! m before))))

(define (parts-numbered parts)
  (define inside (make-hasheq))     ; a part, or #f for the document -> what is in it, the last first
  (define seen (make-hasheq))
  (define (note! p)
    (unless (hash-ref seen p #f)
      (hash-set! seen p #t)
      (define over (part-over p))
      (when over (note! over))
      (hash-update! inside over (lambda (l) (cons p l)) '())))
  (for-each note! parts)
  (let walk ([over #f] [depth 0])
    (append* (for/list ([p (in-list (reverse (hash-ref inside over '())))]) (cons (cons p depth) (walk p (add1 depth)))))))

(struct document-info (title author subject language created modified))
(define (titled title) (document-info title "" "" "" #f #f))
