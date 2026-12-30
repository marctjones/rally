#lang racket/base
;; The text of a node as AccessKit takes it (layer 3; accesskit.rkt sends it): child nodes of the role textRun, each with its
;; characters' lengths in UTF-8 bytes and where its words start, and where it is known its box and where each character is in it.
;;
;; An element gives the runs that are in view (semantics.rkt), and its whole text when asked. AccessKit's text is its runs one
;; after another, and a place in it is counted from the first, so while somebody listens the text between and around the runs in
;; view is sent too, a paragraph a line, without boxes: a screen reader then reads on past what is on screen, and places in the
;; text stay the same when it scrolls. That and the characters' places cost time at every key, so nobody listening gets neither.
;;
;; A piece is one such node, of at most 200 characters, since AccessKit counts in a byte. It keeps its id while it stays between
;; the same neighbours, so an edit or a scroll sends the pieces that changed and not the text.
;;
;;   (make-texts)                                what was sent of every text: one for each adapter
;;   (take-text! texts node live whole?)         the text of a node of an update; live: the node as it was built, or #f
;;                                               -> its pieces, and those of them to send
;;   (forget-text! texts id)
;;   (piece->json piece)                         (list id node), as accesskit.rkt sends any
;;   (selection->json pieces anchor caret)
;;   (place-of texts at)                         an AccessKit position as a place in the element's text, or #f
(require racket/contract/base racket/list racket/match json "../../base/geom.rkt" "../../tree/semantics.rkt" "../../mechanisms/accessibility.rkt")
(provide
 (contract-out
  [make-texts (-> texts?)]
  [texts? (-> any/c boolean?)]
  [take-text! (-> texts? accessibility-node? (or/c #f accessibility-node?) any/c (values (listof piece?) (listof piece?)))]
  [forget-text! (-> texts? exact-integer? void?)]
  [piece? (-> any/c boolean?)]
  [piece-id (-> piece? exact-positive-integer?)]
  [piece->json (-> piece? jsexpr?)]
  [first-piece-id exact-positive-integer?]
  [selection->json (-> (listof piece?) exact-nonnegative-integer? exact-nonnegative-integer? jsexpr?)]
  [place-of (-> texts? jsexpr? (or/c #f exact-nonnegative-integer?))]))

(define piece-length 200)
(define first-piece-id (expt 2 40))      ; an element's id is far below, and the ids fit a JSON number
(define whole-limit 200000)              ; a longer text, whose every key would take over 10 ms, is told as far as it is in view

;; sent: a node's id -> its pieces, as they were last sent. parts: (list text width) of a run in view -> its parts.
(struct texts ([sent #:mutable] [next #:mutable] [parts #:mutable]))
(define (make-texts) (texts (hasheqv) first-piece-id (hash)))
(define (forget-text! ts id) (set-texts-sent! ts (hash-remove (texts-sent ts) id)))

;; before, after: the ids of the pieces beside it on the same line, or #f. bounds: a rect or #f. places: or #f.
(struct piece (id start text bounds places before after) #:transparent)
;; Where the characters of a piece are: how far each is from the edge that its text starts at, and how wide.
(struct places (direction at widths) #:transparent)
;; A run, or a stretch of text out of view. parts: what it is made of, or #f where that is not known.
(struct line (start text bounds parts) #:transparent)
;; Characters that follow one another in one direction: how many, from where to where across the run, and their places.
(struct part (count left right places) #:transparent)

(define (take-text! ts n live whole?)
  (define id (accessibility-node-id n))
  (define raw (append-map cut (lines-of ts n (and whole? live))))
  (define old (hash-ref (texts-sent ts) id '()))
  (define made-before (texts-next ts))
  (define now (link raw (numbers ts old raw)))
  (set-texts-sent! ts (hash-set (texts-sent ts) id now))
  (values now (changed old now made-before)))

;; Those of now that are new, or say something else than the old one with their id. Ids that were kept are in the order they were in, and new
;; ones start at made-before. A long text has thousands of pieces at every key, so they are gone through side by side.
(define (changed old now made-before)
  (cond
    [(null? now) '()]
    [(>= (piece-id (car now)) made-before) (cons (car now) (changed old (cdr now) made-before))]
    [(not (= (piece-id (car old)) (piece-id (car now)))) (changed (cdr old) now made-before)]
    [(sent-alike? (car old) (car now)) (changed (cdr old) (cdr now) made-before)]
    [else (cons (car now) (changed (cdr old) (cdr now) made-before))]))
;; where it starts is not sent
(define (sent-alike? a b)
  (and (equal? (piece-text a) (piece-text b)) (eqv? (piece-before a) (piece-before b)) (eqv? (piece-after a) (piece-after b))
       (equal? (piece-bounds a) (piece-bounds b)) (equal? (piece-places a) (piece-places b))))

;; ---- the lines ------------------------------------------------------------------------------

(define (lines-of ts n live)
  (define c (accessibility-node-content n))
  (define own (accessibility-node-bounds n))      ; a run's box is told from its corner
  (define runs
    (for/list ([r (in-list (sort (text-content-runs c) < #:key text-run-start))])
      (define b (text-run-bounds r))
      (if b (struct-copy text-run r [bounds (rect-translate b (rect-x own) (rect-y own))]) r)))
  (define f (and live (accessibility-node-text-bounds live)))
  (define (key r) (let ([b (text-run-bounds r)]) (list (text-run-text r) (and b (rect-w b)))))
  (define parts
    (if f
        (for/hash ([r (in-list runs)] #:when (text-run-bounds r))
          (values (key r) (hash-ref (texts-parts ts) (key r) (lambda () (parts-of r f)))))
        (hash)))
  (when live (set-texts-parts! ts parts))
  (define shown
    (for/list ([r (in-list runs)])
      (line (text-run-start r) (text-run-text r) (text-run-bounds r) (hash-ref parts (key r) #f))))
  (define whole
    (and live (<= (text-content-length c) whole-limit)
         (let ([s (accessibility-node-read-text live)]) (and s (= (string-length s) (text-content-length c)) s))))
  (define all (if whole (around shown whole) shown))
  ;; an empty field has a place for its caret
  (if (null? all) (list (line 0 "" (accessibility-node-bounds n) #f)) all))

;; The lines in view with the paragraphs between and around them.
(define (around shown s)
  (define n (string-length s))
  (let loop ([at 0] [shown shown])
    (cond
      [(null? shown) (paragraphs s at n)]
      [(< (line-start (car shown)) at) (loop at (cdr shown))]
      [else
       (define l (car shown))
       (append (paragraphs s at (line-start l)) (cons l (loop (+ (line-start l) (string-length (line-text l))) (cdr shown))))])))
(define (paragraphs s from to)
  (let loop ([at from])
    (cond
      [(>= at to) '()]
      [else
       (define end (or (for/first ([i (in-range at to)] #:when (eqv? (string-ref s i) #\newline)) (add1 i)) to))
       (cons (line at (substring s at end) #f #f) (loop end))])))

;; Where a run's characters are, as f, the node's text-bounds, says. AccessKit has one direction for a piece, so a line of two
;; directions is several parts.
(define (parts-of r f)
  (define b (text-run-bounds r)) (define from (text-run-start r))
  (define boxes      ; (cons left right) of each character, or #f for one that is not drawn, as a line's end
    (for/list ([i (in-range (string-length (text-run-text r)))])
      (define q (for/first ([q (in-list (f (+ from i) (+ from i 1)))] #:when (and (< (rect-y q) (rect-bottom b)) (positive? (rect-w q)))) q))
      (and q (cons (- (rect-x q) (rect-x b)) (- (rect-right q) (rect-x b))))))
  (define (near? a b) (< (abs (- a b)) 1))
  (define (follows a b) (cond [(near? (cdr a) (car b)) 'right] [(near? (car a) (cdr b)) 'left] [else #f]))
  (define (made taken way)
    (define in-order (reverse taken))
    (define drawn (filter values in-order))
    (define left (if (null? drawn) 0 (apply min (map car drawn)))) (define right (if (null? drawn) 0 (apply max (map cdr drawn))))
    (define left? (eq? way 'left))
    (define-values (at widths _end)
      (for/lists (at widths ends) ([q (in-list in-order)] #:do [(define before (if (null? ends) 0.0 (car ends)))])
        (define a (cond [(not q) before] [left? (exact->inexact (- right (cdr q)))] [else (exact->inexact (- (car q) left))]))
        (define w (if q (exact->inexact (- (cdr q) (car q))) 0.0))
        (values a w (+ a w))))
    (part (length in-order) left right (places (if left? "rightToLeft" "leftToRight") at widths)))
  ;; taken: the part's characters so far, the last first; last: the last that is drawn; way: which way they go, once two are
  (let loop ([boxes boxes] [taken '()] [last #f] [way #f])
    (cond
      [(null? boxes) (if (null? taken) '() (list (made taken way)))]
      [else
       (define q (car boxes)) (define next (and q last (follows last q)))
       (cond
         [(not (and q last)) (loop (cdr boxes) (cons q taken) (or q last) way)]
         [(and next (or (not way) (eq? way next))) (loop (cdr boxes) (cons q taken) q next)]
         [else (cons (made taken way) (loop (cdr boxes) (list q) q #f))])])))

;; ---- the pieces -----------------------------------------------------------------------------

;; A line in pieces, which have no ids yet. before and after say whether there is one beside it.
(define (cut l)
  (match-define (line start text bounds parts) l)
  (define n (string-length text))
  (define pieces
    (let loop ([at 0] [parts (if (pair? parts) parts (list (part n #f #f #f)))])
      (cond
        [(null? parts) '()]
        [else
         (match-define (part count left right where) (car parts))
         (define box (if where (rect (+ (rect-x bounds) left) (rect-y bounds) (- right left) (rect-h bounds)) bounds))
         (append (for/list ([k (in-range 0 (max 1 count) piece-length)])
                   (define end (min count (+ k piece-length)))
                   (define (some vs) (take (drop vs k) (- end k)))
                   (piece #f (+ start at k) (substring text (+ at k) (+ at end)) box
                          (and where (places (places-direction where) (some (places-at where)) (some (places-widths where)))) #f #f))
                 (loop (+ at count) (cdr parts)))])))
  (define last-one (sub1 (length pieces)))
  (if (zero? last-one)
      pieces
      (for/list ([p (in-list pieces)] [i (in-naturals)]) (struct-copy piece p [before (positive? i)] [after (< i last-one)]))))

;; The ids of the new pieces, those of the old ones they are, or stand for: those alike at the start and at the end keep theirs, and
;; those between take over the rest as far as they go.
(define (numbers ts old new)
  (define (alike as bs) (for/sum ([a (in-list as)] [b (in-list bs)] #:break (not (equal? (piece-text a) (piece-text b)))) 1))
  (define from (alike old new))
  (define to (alike (reverse (drop old from)) (reverse (drop new from))))
  (define ids (map piece-id old))
  (define-values (first-ids rest) (split-at ids from))
  (define-values (middle last-ids) (split-at-right rest to))
  (define wanted (- (length new) from to))
  (define more (max 0 (- wanted (length middle))))
  (define next (texts-next ts))
  (set-texts-next! ts (+ next more))
  (append first-ids (take (append middle (range next (+ next more))) wanted) last-ids))

;; The pieces with their ids, and those of the ones beside them
(define (link ps ids)
  (let loop ([ps ps] [ids ids] [before #f])
    (cond
      [(null? ps) '()]
      [else
       (define p (car ps)) (define id (car ids))
       (cons (struct-copy piece p [id id] [before (and (piece-before p) before)] [after (and (piece-after p) (cadr ids))])
             (loop (cdr ps) (cdr ids) id))])))

;; ---- as JSON --------------------------------------------------------------------------------

(define (piece->json p)
  (match-define (piece id _ text bounds where before after) p)
  (define more
    (list (cons 'bounds (and bounds (not (rect-empty? bounds)) (rect->json bounds)))
          (cons 'textDirection (and where (places-direction where)))
          (cons 'characterPositions (and where (places-at where)))
          (cons 'characterWidths (and where (places-widths where)))
          (cons 'previousOnLine before)
          (cons 'nextOnLine after)))
  (list id (hasheq 'role "textRun" 'actions 0 'childActions 0 'flags 0
                   'properties
                   (for/fold ([h (hasheq 'value text
                                         'characterLengths (for/list ([c (in-string text)]) (char-utf-8-length c))
                                         'wordStarts (word-starts text))])
                             ([m (in-list more)] #:when (cdr m))
                     (hash-set h (car m) (cdr m))))))
(define (rect->json b)
  (hasheq 'x0 (exact->inexact (rect-x b)) 'y0 (exact->inexact (rect-y b)) 'x1 (exact->inexact (rect-right b)) 'y1 (exact->inexact (rect-bottom b))))
(define (word-starts text)
  (for/list ([i (in-range (string-length text))]
             #:when (and (not (char-whitespace? (string-ref text i)))
                         (or (zero? i) (char-whitespace? (string-ref text (sub1 i))))))
    i))

(define (selection->json ps anchor caret) (hasheq 'anchor (position->json ps anchor) 'focus (position->json ps caret)))
;; A place in the element's text as AccessKit's: the piece that holds it (the later one, between two).
(define (position->json ps at)
  (define p (or (for/last ([p (in-list ps)] #:when (<= (piece-start p) at)) p) (car ps)))
  (hasheq 'node (piece-id p) 'characterIndex (min (- at (min at (piece-start p))) (string-length (piece-text p)))))
(define (place-of ts at)
  (define id (hash-ref at 'node))
  (for*/first ([ps (in-hash-values (texts-sent ts))] [p (in-list ps)] #:when (eqv? (piece-id p) id))
    (+ (piece-start p) (hash-ref at 'characterIndex))))
