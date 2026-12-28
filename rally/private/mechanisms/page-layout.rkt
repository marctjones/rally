#lang racket/base
;; A long text on pages of paper (layer 2; docs/DESIGN.md section 11, C2, "Documents in pages"; rally #436): how large the paper is, and where
;; in the text each page starts. Pages are a layout of a flow (text-flow.rkt) and no part of the text.
;;
;;   (page-setup #:paper 'default #:margins 72 #:scale 1 #:header #f #:footer #f)     in points, 72 to the inch
;;       #:paper      'default, the size the print system starts with; 'a4, 'letter and so on; or (cons width height)
;;       #:margins    one number, or (list top right bottom left)
;;       #:scale      how many pixels of a view a point is: 4/3 for a text whose sizes are 96 to the inch, as in a word processor (rally #524)
;;       #:header, #:footer   (n count -> what stands in the upper or the lower margin of page n, from 1, of count): a string, which is centred,
;;                    a rich text, an editor state with the decorations of its own, such as pictures, a page-line, or #f. While the pages are still being worked out count is an estimate
;;   (page-line #:left #f #:middle #f #:right #f)     what stands at the left, in the middle and at the right of a margin, each as above (rally #521)
;;   (sheet-width s)  (sheet-height s)  (sheet-margins s)     its paper and margins in the pixels that a text is laid out in
;;   (page-setup-as-sheet s)    the same for a surface of one sheet, as printing takes it: no room between the pages and no desk under them
;;
;;   (make-paged h room)        the pages of a text whose heights are h (flow-heights.rkt), with so much room between the margins
;;   (paged-next p h room)      those after p's text or its look has changed, with what of them still holds. Called before h is asked anything
;;   (paged-page! p f n)        whether there is a page n, counted from 0; it works out those up to it. f: the flow, or one like it (flow-afresh)
;;   (paged-measure! p f enough?)    works out pages until enough? says yes; -> whether all are known
;;   (paged-reached p)          -> how many are known, and the position up to which the text is on them, or #f when all of it is
;;   (paged-known? p)  (paged-count p)     whether all are, and how many there are: an estimate until then
;;   (paged-mark p n)           where page n, one that is known, starts: a position, how far below the top of the row that starts there, and how far below
;;                              that again the page before went on
;;   (paged-page-of! p f pos off)    the page that shows what is off below the top of the row that starts at pos
;;   (paged-rows p f n)         what page n shows, from the top down, as placed rows (placed-text.rkt) from the left upper corner of the room
;;
;; A page that starts inside a table, below the rows that head it, shows those rows again at its top (repeated-row, placed-text.rkt), and has so much
;; less room. That goes by where it starts alone, and so does not stand in its mark.
;;
;; A page is its mark and the next one's: it shows the rows from the one to the other. A mark below a paragraph's space leaves that space out, and one
;; inside a table's row cuts the row. The lines of two cells do not end at one height: so the page before may have gone on for a stretch below the mark (skip),
;; of which the one shows the lines that end in it and the other those that go on. Where a page ends goes by its mark and by the text from there on to a place that is kept with it (seen);
;; so after an edit a page holds that starts where one did and has nothing of what changed up to that place.
(require "../base/contract.rkt" racket/list "text-flow.rkt" "flow-heights.rkt" "placed-text.rkt" "../base/text-lib.rkt" "../base/rich-text.rkt"
         (only-in "../base/platform-lib.rkt" default-paper-size paper-size-by-name paper-size-width paper-size-height))
(define points/c (and/c rational? positive?))
(define margin/c (and/c rational? (>=/c 0)))
(struct page-line (left middle right) #:transparent)
(define said/c (or/c #f string? rich-text? editor-state?))
(define edge/c (or/c #f (-> exact-positive-integer? exact-positive-integer? (or/c said/c page-line?))))
(define place/c exact-nonnegative-integer?)
(provide
 (contract-out
  [page-setup? (-> any/c boolean?)]
  [rename setup page-setup (->* () (#:paper (or/c 'default 'a4 'a3 'a5 'letter 'legal (cons/c points/c points/c))
                                    #:margins (or/c margin/c (list/c margin/c margin/c margin/c margin/c)) #:scale points/c #:header edge/c #:footer edge/c)
                                page-setup?)]
  [page-line? (-> any/c boolean?)]
  [rename new-page-line page-line (->* () (#:left said/c #:middle said/c #:right said/c) page-line?)]
  [page-line-left (-> page-line? said/c)]
  [page-line-middle (-> page-line? said/c)]
  [page-line-right (-> page-line? said/c)]
  [page-setup-width (-> page-setup? points/c)]
  [page-setup-height (-> page-setup? points/c)]
  [page-setup-margins (-> page-setup? (list/c margin/c margin/c margin/c margin/c))]
  [page-setup-scale (-> page-setup? points/c)]
  [sheet-width (-> page-setup? points/c)]
  [sheet-height (-> page-setup? points/c)]
  [sheet-margins (-> page-setup? (list/c margin/c margin/c margin/c margin/c))]
  [page-setup-header (-> page-setup? edge/c)]
  [page-setup-footer (-> page-setup? edge/c)]
  [page-setup-sheet? (-> page-setup? boolean?)]
  [page-setup-as-sheet (-> page-setup? page-setup?)]
  [paged? (-> any/c boolean?)]
  [paged-heights (-> paged? flow-heights?)]
  [paged-room (-> paged? points/c)]
  [make-paged (-> flow-heights? points/c paged?)]
  [paged-next (-> paged? flow-heights? points/c paged?)]
  [paged-page! (-> paged? text-flow? place/c boolean?)]
  [paged-measure! (-> paged? text-flow? (-> any/c) boolean?)]
  [paged-reached (-> paged? (values place/c (or/c #f place/c)))]
  [paged-known? (-> paged? boolean?)]
  [paged-count (-> paged? exact-positive-integer?)]
  [paged-mark (-> paged? place/c (values place/c (>=/c 0) (or/c #f (>=/c 0))))]
  [paged-page-of! (-> paged? text-flow? place/c real? place/c)]
  [paged-rows (-> paged? text-flow? place/c (listof placed-row?))]))

;; ---- paper ----------------------------------------------------------------------------------------

(struct page-setup (width height margins scale header footer sheet?) #:transparent)
(define (new-page-line #:left [left #f] #:middle [middle #f] #:right [right #f]) (page-line left middle right))
(define (setup #:paper [paper 'default] #:margins [margins 72] #:scale [scale 1] #:header [header #f] #:footer [footer #f])
  (define-values (w h)
    (cond [(pair? paper) (values (car paper) (cdr paper))]
          [else (define size (if (eq? paper 'default) (default-paper-size) (paper-size-by-name paper)))
                (values (paper-size-width size) (paper-size-height size))]))
  (define all (if (list? margins) margins (make-list 4 margins)))
  ;; less than this holds no word and no line, and would make a page of each letter
  (unless (and (>= (- w (second all) (fourth all)) 36) (>= (- h (first all) (third all)) 36))
    (raise-arguments-error 'page-setup "the margins leave no room on the paper" "margins" margins "width" w "height" h))
  (page-setup w h all scale header footer #f))
(define (page-setup-as-sheet s) (struct-copy page-setup s [sheet? #t]))
(define (sheet-width s) (* (page-setup-scale s) (page-setup-width s)))
(define (sheet-height s) (* (page-setup-scale s) (page-setup-height s)))
(define (sheet-margins s) (for/list ([m (in-list (page-setup-margins s))]) (* (page-setup-scale s) m)))

;; ---- the pages that are known ---------------------------------------------------------------------

;; It starts at mark, and the next one at next, or #f for the last page. A mark is (list pos off skip). skip #f: a line is cut there, one higher than a page. seen:
;; the place up to which the text was looked at to say so.
(struct page (mark next seen))
(define (page-pos pg) (first (page-mark pg)))
(define (page-off pg) (second (page-mark pg)))
;; found: the pages known from the first on, n of them, in a vector with room for more. held: others that hold for this text, by their marks, which are
;; pages of it when the one before ends there. kept: what paged-rows gave.
(struct paged (heights room [found #:mutable] [n #:mutable] held kept))
(define (page-ref p n) (vector-ref (paged-found p) n))
(define (last-page p) (page-ref p (sub1 (paged-n p))))
(define (places-in h) (add1 (rope-length (text-flow-text (flow-heights-flow h)))))   ; the text's end is one, as in flow-heights.rkt

(define (add-page! p pg)
  (define n (paged-n p))
  (when (= n (vector-length (paged-found p)))
    (define more (make-vector (* 2 n) #f))
    (vector-copy! more 0 (paged-found p))
    (set-paged-found! p more))
  (vector-set! (paged-found p) n pg)
  (set-paged-n! p (add1 n)))
(define (next-mark p) (if (= 0 (paged-n p)) '(0 0 0) (page-next (last-page p))))
;; Goes on over the pages that hold already.
(define (follow! p)
  (define pg (let ([m (next-mark p)]) (and m (hash-ref (paged-held p) m #f))))
  (when pg (add-page! p pg) (follow! p)))

(define (make-paged h room) (paged h room (make-vector 16 #f) 0 (hash) (make-hasheqv)))
(define (paged-next old h room)
  (define c (flow-heights-change h))
  (define (moved pos) (if c (changes-map-pos c pos #:side 'after) pos))
  (define len (if c (changes-length c) +inf.0))
  (define (still pg)
    (define-values (pos next seen)
      (values (moved (page-pos pg)) (and (page-next pg) (cons (moved (first (page-next pg))) (rest (page-next pg))))
              (if (> (page-seen pg) len) (places-in h) (moved (page-seen pg)))))
    (and (heights-known-in? h pos seen) (page (cons pos (rest (page-mark pg))) next seen)))
  (define same? (and (= room (paged-room old)) (or c (eq? h (paged-heights old)))))
  ;; those that were found, and from the last of them on, where they were not all found yet, those that held
  (define reached (if (> (paged-n old) 0) (page-pos (last-page old)) 0))
  (define candidates
    (if same?
        (append (for/list ([i (in-range (paged-n old))]) (page-ref old i))
                (if (paged-known? old) '() (for/list ([pg (in-hash-values (paged-held old))] #:when (> (page-pos pg) reached)) pg)))
        '()))
  (define held (for*/hash ([pg (in-list candidates)] [now (in-value (still pg))] #:when now) (values (page-mark now) now)))
  (define p (paged h room (make-vector 16 #f) 0 held (make-hasheqv)))
  (follow! p)
  p)

(define (paged-reached p) (values (paged-n p) (let ([m (next-mark p)]) (and m (first m)))))
(define (paged-known? p) (not (next-mark p)))
(define (find-next! p f)
  (define m (next-mark p))
  (add-page! p (page-from (paged-heights p) f (paged-room p) m))
  (follow! p))
(define (paged-page! p f n)
  (cond [(< n (paged-n p)) #t]
        [(paged-known? p) #f]
        [else (find-next! p f) (paged-page! p f n)]))
(define (paged-measure! p f enough?)
  (cond [(paged-known? p) #t]
        [(enough?) #f]
        [else (find-next! p f) (paged-measure! p f enough?)]))
(define (paged-count p)
  (define n (paged-n p))
  (cond [(paged-known? p) n]
        [else
         (define left (- 1 (/ (car (next-mark p)) (places-in (paged-heights p)))))
         (+ n (max 1 (inexact->exact (ceiling (/ (* left (heights-total (paged-heights p))) (paged-room p))))))]))
(define (paged-mark p n) (apply values (page-mark (page-ref p n))))
(define (paged-page-of! p f pos off)
  ;; whether page n starts after the place
  (define (past? n) (define pg (page-ref p n)) (or (> (page-pos pg) pos) (and (= (page-pos pg) pos) (> (page-off pg) off))))
  (let loop () (define n (paged-n p)) (when (and (or (= n 0) (not (past? (sub1 n)))) (not (paged-known? p))) (find-next! p f) (loop)))
  (let find ([lo 0] [hi (sub1 (paged-n p))])   ; the last one that does not
    (cond [(>= lo hi) lo]
          [else (define mid (quotient (+ lo hi 1) 2)) (if (past? mid) (find lo (sub1 mid)) (find mid hi))])))

;; ---- where a page ends ------------------------------------------------------------------------------

;; How far below the top of the first row that starts where r does r is.
(define (below-first f r)
  (define b (flow-row-before f r))
  (if (and b (= (flow-row-start b) (flow-row-start r))) (+ (below-first f b) (flow-row-height b)) 0))
(define (paragraph-start t pos) (rope-line->offset t (rope-offset->line t pos)))
;; The break that ends the paragraph pos is in, or #f.
(define (paragraph-break t pos)
  (define line (rope-offset->line t pos))
  (and (< line (rope-line-count t)) (sub1 (rope-line->offset t (add1 line)))))
(define (said f pos key)
  (define at (paragraph-break (text-flow-text f) pos))
  (and at (eq? #t (hash-ref (property-set-at (text-flow-properties f) at) key #f))))
;; Whether the paragraph with pos in it stays with the next one: when it says so, and when it is a heading.
(define (stays-with-next? f pos)
  (define t (text-flow-text f))
  (define start (paragraph-start t pos))
  (or (said f pos 'keep-with-next)
      (and (< start (rope-line-end t (rope-offset->line t pos))) (hash-ref (property-set-at (text-flow-properties f) start) 'heading #f) #t)))
;; The rows that head a table and stand again on a page that starts with row r, and how high they are. None when they take half a page: hardly any
;; of the table would get on.
(define (rows-again f room r)
  (define t (flow-row-table r))
  (define n (if t (text-table-heading-rows t) 0))
  (define rows
    (if (and (> n 0) (>= (flow-row-index r) n) (< n (text-table-row-count t)))
        (let loop ([q (flow-top-row f (text-table-from t))] [i 0]) (if (and q (< i n)) (cons q (loop (flow-row-after f q) (add1 i))) '()))
        '()))
  (define high (for/sum ([q (in-list rows)]) (flow-row-height q)))
  (if (< high (/ room 2)) (values rows high) (values '() 0)))
;; The first paragraph after from, and starting no later than to, that a person wants on a new page: where it starts, or #f. One in a table starts a page
;; with its row, when it is the first in it.
(define (set-break f from to)
  (define t (text-flow-text f))
  (define end (or (paragraph-break t to) (rope-length t)))
  (define starts
    (for*/list ([r (in-list (property-set-in (text-flow-properties f) from (min (rope-length t) (add1 end))))]
                #:when (and (eq? (third r) 'page-break-before) (eq? (fourth r) #t))
                ;; a range may have several breaks in it, one after another
                [line (in-range (rope-offset->line t (max from (first r))) (add1 (rope-offset->line t (sub1 (second r)))))]
                [start (in-value (rope-line->offset t line))]
                [at (in-value (paragraph-break t start))]
                #:when (and at (<= (first r) at) (< at (second r)) (< from start) (<= start to)
                            (not (memq (hash-ref (property-set-at (text-flow-properties f) at) 'ends #f) '(row table))))
                ;; a fold may have hidden the line break before it, and another cell than a row's first starts none: then it starts no page
                #:when (= start (flow-row-start (flow-row-at f start))))
      start))
  ;; and behind a character that is a page break: in its paragraph, or with the next one when it is the paragraph's last (rally #611)
  (define inside
    (for*/list ([r (in-list (property-set-in (text-flow-properties f) from (min (rope-length t) (add1 to))))]
                #:when (and (eq? (third r) 'page-break) (eq? (fourth r) #t))
                [p (in-range (max from (first r)) (min (second r) (add1 to)))]
                [line (in-value (rope-offset->line t p))]
                [start (in-value (if (and (= (add1 p) (rope-line-end t line)) (< line (rope-line-count t))) (rope-line->offset t (add1 line)) (add1 p)))]
                #:when (and (< from start) (<= start to) (= start (flow-row-start (flow-row-at f start))) (not (flow-row-table (flow-row-at f p)))))
      start))
  (define all (append starts inside))
  (and (pair? all) (apply min all)))

;; The page that starts at a mark.
(define (page-from h f whole-room from)
  (define-values (pos off skip) (apply values from))
  (define t (text-flow-text f))
  (define first-row (flow-top-row f pos))
  (define room (let-values ([(_rows high) (rows-again f whole-room first-row)]) (- whole-room high)))
  (define-values (block y) (flow-row-in-block f first-row))
  (define (line-top p) (+ (flow-place-y p) (flow-row-space-before (flow-place-line p))))
  (define (line-bottom p) (+ (line-top p) (flow-row-line-height (flow-place-line p)) (flow-row-box-below (flow-place-line p))))
  ;; the row that has the end of the room, d below its top; and the first row whose lines do not all fit, whatever is below them
  (define-values (at-end d) (heights-down! h f block (+ y off room)))
  (define over
    (cond [(not at-end) #f]
          [(for/and ([p (in-list (flow-row-places f at-end))]) (<= (line-bottom p) d)) (flow-row-after f at-end)]
          [else at-end]))
  (define set (set-break f pos (if over (flow-row-start over) (rope-length t))))
  (define seen
    (cond [set (add1 (or (paragraph-break t set) (rope-length t)))]
          [(not over) (add1 (rope-length t))]
          [else (max (flow-block-end (flow-block-at f (flow-row-start over)))
                     (if (flow-line? over) (let ([at (paragraph-break t (flow-row-start over))]) (if at (add1 at) (add1 (rope-length t)))) 0))]))
  (heights-know! h f block seen)
  (define (mark r y [skip 0]) (list (flow-row-start r) (+ (below-first f r) y) skip))
  (define (after? m) (or (> (first m) pos) (and (= (first m) pos) (> (second m) off))))
  ;; a page that starts with r leaves out the space above it
  (define (top-mark r) (if (flow-line? r) (mark r (flow-row-room-above r)) (between-lines r 0)))
  ;; the next page's mark when this one ends y below the top of a table's row r: at the top of the lines that go on below there
  (define (between-lines r y)
    (define top (for/fold ([top y]) ([p (in-list (flow-row-places f r))] #:when (< (line-top p) y (line-bottom p))) (min top (line-top p))))
    ;; that of a merged cell may be in a row above
    (let above ([r r] [at top])
      (define b (and (< at 0) (flow-row-before f r)))
      (if (and b (not (flow-line? b))) (above b (+ at (flow-row-height b))) (mark r (max 0 at) (- y top)))))
  ;; Up from r to a row that a page may start with. together?: whether paragraphs may ask to stay whole and with the next
  (define (up r together?)
    (define b (flow-row-before f r))
    (cond
      [(or (not b) (not (after? (mark r 0)))) r]
      [(or (not (flow-line? r)) (flow-row-first? r))
       (if (and together? (flow-line? b) (stays-with-next? f (flow-row-start b))) (up b together?) r)]
      [(and together? (said f (flow-row-start r) 'keep-together)) (up b together?)]
      [(or (flow-row-first? b) (flow-row-last? r)) (up b together?)]
      [else r]))
  ;; whether r is below the row that the page starts with, and so some of the text is on it when it ends there
  (define (below? r) (after? (mark r (if (flow-line? r) (flow-row-room-above r) 0))))
  ;; A mark must be below this page's, or the pages would not get on: a line of a merged cell that is higher than the page would call for one above it
  (define (further m) (and (after? m) m))
  (define done (and over (+ (- d room) (or skip 0))))   ; from the top of over: the lines that end above there were on the page before
  (define next
    (cond
      [set (list set 0 0)]
      [(not over) #f]
      [(for/or ([together? '(#t #f)]) (let ([r (up over together?)]) (and (below? r) (further (top-mark r)))))]
      [(and (below? over) (further (top-mark over)))]
      ;; one row is higher than the page: a table's is cut below the lines that fit
      [(and (not (flow-line? over))
            (for/or ([p (in-list (flow-row-places f over))]) (< done (line-bottom p) (+ d 1/1000)))
            (let ([m (between-lines over d)]) (and (or (after? m) (and (equal? (take m 2) (take from 2)) (> (third m) (or skip 0)))) m)))]
      [else (mark over d #f)]))
  (page from next seen))

;; ---- what a page shows --------------------------------------------------------------------------------

(define (paged-rows p f n)
  (hash-ref! (paged-kept p) n
             (lambda ()
               (define pg (page-ref p n))
               (define-values (pos off skip) (apply values (page-mark pg)))
               (define first-row (flow-top-row f pos))
               (define-values (again high) (rows-again f (paged-room p) first-row))
               (define-values (next-pos next-off next-skip) (if (page-next pg) (apply values (page-next pg)) (values +inf.0 0 0)))
               ;; below: how far r is below the first row that starts where it does. end: how far down the page ends, once the next one's mark was passed
               (define (rows)
                 (let loop ([r first-row] [y (- off)] [below 0] [end #f])
                   (define (marked? at) (and r (= (flow-row-start r) next-pos) (<= next-off at)))
                   (cond
                     [(or (not r) (if end (>= y end) (or (> (flow-row-start r) next-pos) (and (eqv? next-skip 0) (marked? (+ below (if (flow-line? r) (flow-row-room-above r) 0)))))))
                      '()]
                     [else
                      (define h (flow-row-height r))
                      (define after (flow-row-after f r))
                      (define ends (or end (and (marked? (+ below h)) (+ y (- next-off below) (or next-skip 0)))))
                      (define rest (lambda () (loop after (+ y h) (if (and after (= (flow-row-start after) (flow-row-start r))) (+ below h) 0) ends)))
                      (define bottom (if (and ends (< ends (+ y h))) ends +inf.0))
                      (cond
                        [(<= (+ y h) 0) (rest)]
                        [(flow-line? r) (cons (placed-row r 0 y (if (< y 0) 0 -inf.0) bottom) (rest))]
                        ;; a merged cell's lines on the page before are among those of the rows here too, so each row is cut at the page's top
                        [else
                         (define below (rest))
                         (cons (cut-row r 0 y 0 bottom (if (and skip (or (> skip 0) (< y 0))) (- skip y) -inf.0) (if (and ends next-skip) (- ends y) +inf.0)
                                        (and (<= y 0) (or (< y 0) (> (flow-row-index r) 0)))
                                        (and (null? below) (or (< bottom +inf.0) (< (add1 (flow-row-index r)) (text-table-row-count (flow-row-table r))))))
                               below)])])))
               (if (null? again)
                   (rows)
                   (append (for/fold ([out '()] [y 0] #:result (reverse out)) ([r (in-list again)])
                             (define end (+ y (flow-row-height r)))
                             (values (cons (repeated-row r 0 y y end) out) end))
                           (for/list ([r (in-list (rows))]) (placed-row-moved r 0 high high +inf.0)))))))
