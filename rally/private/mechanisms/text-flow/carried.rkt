#lang racket/base
;; The pieces that a flow takes over from the one before it (rally #735). An edit, or decorations that a program gives anew, make another flow of all of the text,
;; though nearly every line in view is what it was. What is shaped was kept already (flow-cache); this keeps the pieces themselves, so that nothing is asked of a line again.
;;
;;   (carry-after old c)      for a flow that comes after old, c being the change set from old's text to its own: what its carry is to be
;;   (carried-piece f start)  the piece that starts there, or #f when it has to be made
;;
;; A piece goes by its own lines, and by the line before and the one after them: whether they are in one box, or a table, and the space between two paragraphs. So what
;; differs between the two flows is told as ranges of the new text, each made a line longer at both ends, and a piece that meets none of them holds. Only a piece that
;; is all of a line is taken over, or of the lines that a fold joins; not one with an element in it, whose size may be another now, nor any where something stands beside the text.
;; Nor one that a fold goes out of: folds that meet are one, so what is shown there may go by a fold many lines away.
;;
;; What differs is read off the pieces that there are, the lines in view, and never off all of the text: but the properties and the text itself, whose trees share what
;; an edit left alone.
(require racket/list "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../tree/text-decoration.rkt" "flow.rkt")
(provide carry-after carried-piece)

(define none (hasheqv))
;; Old's own is let go of when nobody asked it for a piece, or each flow would keep the one before it.
(define (carry-after old c)
  (when (and (text-flow-carry old) (pair? (unbox (text-flow-carry old)))) (set-box! (text-flow-carry old) none))
  (box (cons old c)))

(define (carried-piece f start)
  (define b (text-flow-carry f))
  (define held (if b (unbox b) none))
  (define those
    (cond [(pair? held) (set-box! b none)
                        (let ([found (pieces-that-hold (car held) f (cdr held))]) (set-box! b found) found)]
          [else held]))
  (define p+by (hash-ref those start #f))
  (and p+by (piece-moved (car p+by) (cdr p+by))))

;; -> start -> (cons piece of old, how far it is moved)
(define (pieces-that-hold old f c)
  (define-values (t0 t) (values (text-flow-text old) (text-flow-text f)))
  (define candidates
    (if (alike? old f c)
        (without-torn old (sort (for/list ([p (in-hash-values (text-flow-pieces old))] #:when (and (piece? p) (whole-line? p))) p) < #:key block-start))
        '()))
  (define ranges (and (pair? candidates) (differences old f c candidates)))
  (cond
    [(not ranges) none]
    [else
     (define spans (for/list ([r (in-list ranges)]) (a-line-longer t (car r) (cdr r))))
     (for*/hasheqv ([p (in-list candidates)]
                    [from (in-value (changes-map-pos c (block-start p) #:side 'after))]
                    [by (in-value (- from (block-start p)))]
                    [to (in-value (+ (block-end p) by))]
                    #:when (= to (changes-map-pos c (block-end p) #:side 'before))
                    #:unless (for/or ([s (in-list spans)]) (and (<= (car s) to) (>= (cdr s) from))))
       (values from (cons p by)))]))
(define (whole-line? p)
  (and (piece-first? p) (not (block-joined? p)) (null? (piece-reached p)) (null? (piece-taken p)) (null? (piece-leaves p))
       (not (for/or ([s (in-list (piece-spots p))]) (inline-view? (spot-content s))))))
(define (without-torn old pieces)
  (define t (text-flow-text old))
  (define folds
    (if (null? pieces)
        '()
        (for*/list ([s (in-list (stretches-of pieces t (changes-empty (rope-length t))))] [set (in-list (sets-of old))]
                    [d (in-list (decorations-in set (car s) (cdr s)))]
                    #:when (and (eq? (decoration-kind d) 'replace) (not (= (rope-offset->line t (decoration-from d)) (rope-offset->line t (decoration-to d))))))
          d)))
  (define (torn? p) (for/or ([d (in-list folds)]) (or (< (decoration-from d) (block-start p) (add1 (decoration-to d))) (< (sub1 (decoration-from d)) (block-end p) (decoration-to d)))))
  (if (null? folds) pieces (filter (lambda (p) (not (torn? p))) pieces)))
(define (a-line-longer t from to)
  (define end (rope-length t))
  (define first-line (max 1 (sub1 (rope-offset->line t (min from end)))))
  (define last-line (min (rope-line-count t) (add1 (rope-offset->line t (min to end)))))
  (cons (rope-line->offset t first-line) (rope-line-end t last-line)))

;; Whether both lay out in one way a line of which the same is said. What procedures say can't be compared, only what they are.
(define (alike? old f c)
  (and (not (text-flow-floats old)) (not (text-flow-floats f)) (not (text-flow-range f))
       (eq? (text-flow-theme old) (text-flow-theme f)) (equal? (text-flow-font old) (text-flow-font f)) (equal? (text-flow-ink old) (text-flow-ink f))
       (= (text-flow-spacing old) (text-flow-spacing f)) (= (text-flow-zoom old) (text-flow-zoom f))
       (eq? (text-flow-larger-space? old) (text-flow-larger-space? f)) (eq? (text-flow-line-after-table? old) (text-flow-line-after-table? f))
       (equal? (widths-after (text-flow-width old) c) (text-flow-width f))
       (let ([a (filter procedure? (text-flow-sources old))] [b (filter procedure? (text-flow-sources f))])
         (and (= (length a) (length b))
              (for/and ([x (in-list a)] [y (in-list b)]) (say-the-same? (decoration-source-key x) (decoration-source-key y) old f c))))))
(define (widths-after w c)
  (if (vector? w) (for/vector #:length (vector-length w) ([s (in-vector w)]) (cons (if (= (car s) 0) 0 (changes-map-pos c (car s) #:side 'after)) (cdr s))) w))
;; The properties are compared by themselves. What goes by the text alone says the same of the same text; of another only the numbers of the lines are known to hold, where no line came or went.
(define (say-the-same? x y old f c)
  (cond
    [(not (and x y (eq? (car x) (car y)))) #f]
    [(eq? (car x) 'properties) (and (eq? (cdr x) (text-flow-properties old)) (eq? (cdr y) (text-flow-properties f)))]
    [(changes-empty? c) (equal? (cdr x) (cdr y))]
    [else (and (equal? (cdr x) '(#f . #f)) (equal? (cdr y) '(#f . #f)) (not (lines-changed? (text-flow-text old) (text-flow-text f) c)))]))
(define (lines-changed? t0 t c)
  (for/or ([r (in-list (changes-ranges c))])
    (define from (changes-map-pos c (first r) #:side 'before))
    (not (and (= (rope-offset->line t0 (first r)) (rope-offset->line t0 (second r))) (= (rope-offset->line t from) (rope-offset->line t (+ from (third r))))))))

;; Where the two say something else, as (cons from to) in the text of f, among the candidates and a line around them; or #f where it is too much to go through.
(define most-ranges 100)
(define (differences old f c candidates)
  (define-values (before after) (values (text-flow-properties old) (text-flow-properties f)))
  (define of-text (for/list ([r (in-list (changes-ranges c))]) (let ([from (changes-map-pos c (first r) #:side 'before)]) (cons from (+ from (third r))))))
  (define of-properties (if (eq? before after) '() (property-set-differences (property-set-map before c) after values)))
  (define of-items
    (cond [(= 0 (property-set-count after)) '()]
          [else (define-values (a b) (values (rich-text (text-flow-text old) before) (rich-text (text-flow-text f) after)))
                (if (list-items-moved? a b c) '() (list-item-differences (list-items a) (list-items b) c))]))
  (define-values (a b) (values (sets-of old) (sets-of f)))
  (define n (max (length a) (length b)))
  (define (filled l) (append l (make-list (- n (length l)) empty-decoration-set)))
  (define stretches (stretches-of candidates (text-flow-text f) c))
  (define of-sets
    (for*/list ([x+y (in-list (map cons (filled a) (filled b)))]
                [x (in-value (decoration-set-map (car x+y) c))] #:unless (eq? x (cdr x+y))
                [s (in-list stretches)]
                [d (in-list (different-decorations (decorations-in x (car s) (cdr s)) (decorations-in (cdr x+y) (car s) (cdr s)) s))])
      d))
  (define all (append of-text of-properties of-items of-sets))
  (and (<= (length all) most-ranges) all))
(define (sets-of f) (filter decoration-set? (text-flow-sources f)))
;; Where the pieces that follow one another are in the new text, with a line around them
(define (stretches-of pieces t c)
  (define (stretch from to) (a-line-longer t (changes-map-pos c from #:side 'before) (changes-map-pos c to #:side 'after)))
  (let loop ([ps (cdr pieces)] [from (block-start (car pieces))] [last (car pieces)])
    (cond [(null? ps) (list (stretch from (block-end last)))]
          [(eqv? (block-next last) (block-start (car ps))) (loop (cdr ps) from (car ps))]
          [else (cons (stretch from (block-end last)) (loop (cdr ps) (block-start (car ps)) (car ps)))])))
;; Those that only one has. Of two that say as much of one letter the later one wins, so those that both have must come in one order.
(define (different-decorations as bs whole)
  (cond
    [(equal? as bs) '()]
    [else
     (define (those l) (for/hash ([d (in-list l)]) (values d #t)))
     (define-values (in-a in-b) (values (those as) (those bs)))
     (define-values (both-a only-a) (partition (lambda (d) (hash-ref in-b d #f)) as))
     (define-values (both-b only-b) (partition (lambda (d) (hash-ref in-a d #f)) bs))
     (if (equal? both-a both-b)
         (for/list ([d (in-list (append only-a only-b))]) (cons (decoration-from d) (decoration-to d)))
         (list whole))]))

;; p, `by` characters further on. Its places in the string shown stay what they are.
(define (piece-moved p by)
  (cond
    [(= by 0) p]
    [else
     (define (moved at) (+ at by))
     (define rows (make-vector (vector-length (block-rows p)) #f))
     (define q
       (struct-copy piece p
                    [start #:parent block (moved (block-start p))] [end #:parent block (moved (block-end p))]
                    [next #:parent block (and (block-next p) (moved (block-next p)))] [rows #:parent block rows]
                    [segs (for/list ([s (in-list (piece-segs p))]) (struct-copy seg s [from (moved (seg-from s))] [to (moved (seg-to s))]))]
                    [spots (for/list ([s (in-list (piece-spots p))]) (struct-copy spot s [from (moved (spot-from s))] [to (moved (spot-to s))]))]))
     (for ([r (in-vector (block-rows p))] [i (in-naturals)])
       (vector-set! rows i (struct-copy text-row r [piece #:parent flow-row q] [start #:parent flow-row (moved (flow-row-start r))] [end #:parent flow-row (moved (flow-row-end r))])))
     q]))
