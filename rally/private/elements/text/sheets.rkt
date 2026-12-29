#lang racket/base
;; The text view's text on sheets of paper (docs/DESIGN.md section 11, C2, "Documents in pages"; rally #436). The sheets lie below one another on a
;; desk, and the view shows a part of it: page-layout.rkt says what is on each, and here is where each is. Y is a place on the desk, from its top; y one
;; in the view.
;;
;; The view's state keeps its scroll as it does without pages, a position and how far below the top of its row the view starts, so an edit further up
;; moves nothing. That is below 0 where the view starts in the margin above the row; and 0 for the row that a page starts with is the
;; page's upper edge, with the desk above it.
;;
;; The sheets of one document may be of several kinds (rally #621). Which page a place on the desk is on follows from the pages before it.
(require racket/list racket/math "../../base/text-lib.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/flow-heights.rkt"
         "../../mechanisms/placed-text.rkt" "../../mechanisms/page-layout.rkt" "../../mechanisms/page-foot.rkt" "../../mechanisms/text-view-state.rkt" "../../tree/element.rkt" "../../runtime/element-services.rkt" "state.rkt" "document.rkt" "column.rkt" "edge-lines.rkt")
(provide heights-of pages-of page-there? sheet-top desk-top desk-height state-at-desk state-at-page page-of sheets-in-view rows-of-sheet rows-on-sheets rows-again-on-sheets sheet-near sheet-setup-at line-on-desk revealed-on-sheet)

;; How high all of the text of f is (flow-heights.rkt). They go from flow to flow with what an edit left alone, so they are known soon
;; after a text opens, and stay so.
(define (heights-of el f)
  (define held (text-state-heights (state el)))
  (cond
    [(and held (eq? (flow-heights-flow (heights-of-flow held)) f)) (heights-of-flow held)]
    [else
     (define t (editor-state-text (text-view-document el)))
     (define here? (eq? t (text-flow-text f)))   ; not so while an input method composes
     (define h (cond [(not held) (make-flow-heights f)]
                     [(and here? (heights-edits held)) => (lambda (c) (flow-heights-next (heights-of-flow held) f c))]
                     [else (flow-heights-next (heights-of-flow held) f)]))
     (set-text-state-heights! (state el) (heights h (and here? (changes-empty (rope-length t)))))
     ;; the pages go along from step to step too, before anything is asked of the new heights
     (when (paper el) (set-text-state-pages! (state el) (pages-by h (text-state-pages (state el)) (plan-of el f))))
     h]))

(define (pages-by h old plan) (if old (paged-next old h plan) (make-paged h plan)))
;; What the pages of f's text go by (page-plan): its sections, and where a header or a footer has a distance from the paper's edge how high it is. That goes by how the
;; view shows a text too, so all it goes by is the plan's key.
(define (plan-of el f)
  (define on (paper el))
  (define sections (sections-of el (text-flow-text f) (text-flow-properties f)))
  (define high? (for/or ([s (in-vector sections)]) (define on (section-setup s)) (or (page-setup-header-distance on) (page-setup-footer-distance on))))
  (define key (and high? (list on (font el) (element-theme el) (property el 'line-spacing) (property el 'paragraph-space) (property el 'floating))))
  (define foot (foot-plan-of el))
  (define held (text-state-plan (state el)))
  (cond
    [(and held (eq? (page-plan-sections held) sections) (equal? (page-plan-key held) key) (eq? (page-plan-foot held) foot)) held]
    [else
     (define (high side setup number count info)
       (define-values (_x width) (sheet-column el setup))
       (parts-height (edge-parts el (page-says (if (eq? side 'header) (page-setup-header setup) (page-setup-footer setup)) number count info) width setup)))
     (define plan (page-plan sections (and high? high) key foot))
     (set-text-state-plan! (state el) plan)
     plan]))
;; What stands at the foot of the pages (page-foot.rkt), or #f. While it is the same plan nothing at the foot is another. Each text is measured once, for as long as the
;; program gives the same for its name, so that a note that changes among a thousand is the only one laid out.
(define (foot-plan-of el)
  (define on (paper el))
  (define said (page-setup-foot on))
  (define held (text-state-foot (state el)))
  (define key (list on (font el) (element-theme el) (property el 'line-spacing) (property el 'paragraph-space) (property el 'floating)))
  (cond
    [(not said) #f]
    [(and held (equal? (car held) key)) (cadr held)]
    [else
     (define measured (if (and held (equal? (cdr key) (cdar held))) (cddr held) (make-hash)))     ; name -> #(said width foot-text)
     (define (measure name setup)
       (define v (said name))
       (define shown (if (margin-text? v) (cons (margin-text-document v) (margin-text-decorations v)) v))
       (define-values (_x width) (sheet-column el setup))
       (define was (hash-ref measured name #f))
       (cond
         [(not v) (hash-remove! measured name) #f]
         [(and was (= (vector-ref was 1) width) (equal? (vector-ref was 0) shown)) (vector-ref was 2)]
         [else
          (define rows (foot-rows el v width setup))
          (define-values (bottoms _all) (for/fold ([out '()] [y 0]) ([r (in-list rows)]) (define end (+ y (flow-row-height r))) (values (cons end out) end)))
          (define t (foot-text (for/vector ([r (in-list rows)]) (flow-row-start r)) (list->vector (reverse bottoms))))
          (hash-set! measured name (vector shown width t))
          t]))
     (define (lead goes-on? setup)
       (define between (page-setup-foot-separator on))
       (define v (and between (between goes-on?)))
       (define-values (_x width) (sheet-column el setup))
       (if v (for/sum ([r (in-list (foot-rows el v width setup))]) (flow-row-height r)) 0))
     (define plan (foot-plan measure lead))
     (set-text-state-foot! (state el) (cons key (cons plan measured)))
     plan]))
;; The pages of the text of f.
(define (pages-of el f)
  (define h (heights-of el f))
  (define held (text-state-pages (state el)))
  (define plan (plan-of el f))
  (cond [(and held (eq? (paged-heights held) h) (eq? (paged-plan held) plan)) held]
        [else (define p (pages-by h held plan)) (set-text-state-pages! (state el) p) p]))

;; Many pages are worked out by a flow of its own, so that the rows of those that nobody looks at are not kept.
(define many 8)
(define (page-there? p f n)
  (define-values (known _pos) (paged-reached p))
  (paged-page! p (if (> (- n known) many) (flow-afresh f) f) n))
(define (page-with p f pos off)
  (define-values (_n reached) (paged-reached p))
  (when (and reached (> (- pos reached) 20000))
    (paged-measure! p (flow-afresh f) (lambda () (let-values ([(_n at) (paged-reached p)]) (or (not at) (> at (- pos 5000)))))))
  (paged-page-of! p f pos (+ off 1e-6)))   ; places are sums, and may be off by as much

;; ---- the desk ---------------------------------------------------------------------------------------------

;; Where sheet n starts, from 0, one that is known, and the room between its margins
(define (sheet-top el p n) (+ (paged-above p n) (* (add1 n) (sheet-gap el))))
(define (room-top el p n) (+ (sheet-top el p n) (paged-top p n)))
;; The sheet at Y, to which the desk above it counts, or the last one. It works out the pages up to there.
(define (sheet-at el p f Y)
  (define (end)     ; of those that are known
    (define-values (n _pos) (paged-reached p))
    (if (= n 0) 0 (+ (paged-above p (sub1 n)) (sheet-height (paged-page-setup p (sub1 n))) (* n (sheet-gap el)))))
  (define (there?) (> (end) Y))
  (page-there? p f 0)
  (unless (there?)
    (paged-measure! p (if (> (- Y (end)) (* many (sheet-height (paged-page-setup p 0)))) (flow-afresh f) f) there?))
  (define-values (n _pos) (paged-reached p))
  (let find ([lo 0] [hi (sub1 n)])      ; the last one that starts no later
    (cond [(= lo hi) lo]
          [else (define mid (quotient (+ lo hi 1) 2)) (if (<= (page-start el p mid) Y) (find mid hi) (find lo (sub1 mid)))])))
(define (desk-height el p) (+ (paged-high p) (* (add1 (paged-count p)) (sheet-gap el))))

;; How far r is below the first row that starts where it does, from which the state's offset counts.
(define (below-top f r)
  (let loop ([q (flow-top-row f (flow-row-start r))]) (if (or (not q) (eq? q r)) 0 (+ (flow-row-height q) (loop (flow-row-after f q))))))
(define (lead r) (if (flow-line? r) (flow-row-room-above r) 0))
;; The rows of page n that are the text's own there, and where they begin: below those of a table's head that stand there again
(define (own-rows p f n) (filter-not repeated-row? (paged-rows p f n)))
(define (own-top p f n) (for/fold ([y 0]) ([r (in-list (paged-rows p f n))] #:when (repeated-row? r)) (placed-row-bottom r)))
(define (starts-page? row rows top) (and (eq? row (car rows)) (>= (+ (placed-row-y row) (lead (placed-row-row row))) (- top 0.01))))
(define (row-base f row) (- (placed-row-y row) (below-top f (placed-row-row row))))

;; Where on the desk the view starts in state s. What state-at-desk was asked for is kept, for the few places that a position and an offset
;; cannot tell apart, such as the margins between two pages that one row of a table goes over.
(define (desk-top el [s (view el)])
  (define f (flow-of el)) (define p (pages-of el f))
  (define-values (top off) (values (text-view-state-top s) (text-view-state-offset s)))
  (define at (text-state-desk (state el)))
  (cond
    [(and at (eq? p (vector-ref at 0)) (= top (vector-ref at 1)) (= off (vector-ref at 2))) (vector-ref at 3)]
    [else
     (define r (flow-top-row f (min top (rope-length (text-flow-text f)))))
     (define start (flow-row-start r))
     (define n (page-with p f start (max off (lead r))))
     (define rows (own-rows p f n))
     (cond
       [(null? rows) (max 0 (+ (room-top el p n) (- off (below-end p n))))]
       [else
        (define row (or (findf (lambda (q) (= (flow-row-start (placed-row-row q)) start)) rows) (car rows)))
        (if (and (= off 0) (starts-page? row rows (own-top p f n))) (page-start el p n) (max 0 (+ (room-top el p n) (row-base f row) off)))])]))
;; A page after the text's end, with the rest of what stands at the foot, has none of the text's rows. Places on it are told by how far below the last row they are:
;; so far is the top of its room.
(define (below-end p n) (let-values ([(_pos off _skip) (paged-mark p n)]) off))
(define (page-start el p n) (- (sheet-top el p n) (sheet-gap el)))

;; s with the view starting at Y, or as near that as there are sheets.
(define (state-at-desk el s Y0)
  (define f (flow-of el)) (define p (pages-of el f))
  (define high (full-height el))
  (void (sheet-at el p f (+ (max 0 Y0) high)))
  (define Y (max 0 (if (paged-known? p) (min Y0 (- (desk-height el p) high)) Y0)))
  (define at (sheet-at el p f Y))
  (define (bottom row) (min (placed-row-bottom row) (+ (placed-row-y row) (flow-row-height (placed-row-row row)))))
  ;; below the last row of a page the next page's first row is the one that is kept in place
  (define last-row (let ([rows (paged-rows p f at)]) (and (pair? rows) (last rows))))
  (define n (if (and last-row (>= (- Y (room-top el p at)) (bottom last-row)) (page-there? p f (add1 at)) (pair? (paged-rows p f (add1 at)))) (add1 at) at))
  (define rows (own-rows p f n))
  (define y (- Y (room-top el p n)))
  (define row
    (if (or (null? rows) (< y 0))
        (or (findf (lambda (r) (>= (+ (placed-row-y r) (lead (placed-row-row r))) -0.01)) rows) (and (pair? rows) (car rows)))
        (or (for/last ([r (in-list rows)] #:when (<= (placed-row-y r) y)) r) (car rows))))
  (define off (if row (- y (row-base f row)) (+ y (below-end p n))))
  (define kept
    (cond [(not row) off]
          [(not (starts-page? row rows (own-top p f n))) off]
          [(< (abs (- Y (page-start el p n))) 1e-6) 0]
          [(= off 0) 1/8]
          [else off]))
  (define top (if row (flow-row-start (placed-row-row row)) (let-values ([(pos _off _skip) (paged-mark p n)]) pos)))
  (set-text-state-desk! (state el) (vector p top kept Y))
  (struct-copy text-view-state s [top top] [offset kept]))
;; To the upper edge of page n, or to the end when there are fewer
(define (state-at-page el s n)
  (define f (flow-of el)) (define p (pages-of el f))
  (state-at-desk el s (if (page-there? p f n) (page-start el p n) (desk-height el p))))
;; The page, from 0, that shows a position.
(define (page-of el pos affinity)
  (define f (flow-of el))
  (define-values (n _top) (line-on-desk el (flow-place-at f pos affinity)))
  n)

;; ---- what is on them ------------------------------------------------------------------------------------------

;; The sheets that show between from and to in the view: (cons n y), y whole, so that all on a sheet is as sharp as it is without pages
(define (sheets-in-view el [from 0] [to (full-height el)])
  (define f (flow-of el)) (define p (pages-of el f))
  (define Y (desk-top el))
  (define end (if (page-setup-sheet? (paper el)) (sub1 to) to))   ; the surface of one sheet may be a part of a point higher than it
  (define first-one (sheet-at el p f (max 0 (+ Y from))))
  ;; where a sheet starts follows from the one before it, so none is worked out that does not show
  (let loop ([n first-one] [top (sheet-top el p first-one)])
    (define y (exact-round (- top Y)))
    (if (and (< y end) (page-there? p f n))
        (cons (cons n y) (loop (add1 n) (+ top (sheet-height (paged-page-setup p n)) (sheet-gap el))))
        '())))
;; What sheet n shows, y below the view's top
(define (rows-of-sheet el n y)
  (define f (flow-of el)) (define p (pages-of el f))
  (define on (paged-page-setup p n))
  (define-values (tx _w) (sheet-column el on))
  (define top (+ y (paged-top p n)))
  (for/list ([r (in-list (paged-rows p f n))])
    (placed-row-moved r tx top y (+ y (sheet-height on)))))
(define (row-end r) (min (placed-row-bottom r) (+ (placed-row-y r) (flow-row-height (placed-row-row r)))))
(define (rows-on-sheets el from to) (filter-not repeated-row? (all-on-sheets el from to)))
(define (rows-again-on-sheets el) (filter repeated-row? (all-on-sheets el 0 (full-height el))))
(define (all-on-sheets el from to)
  (for*/list ([sheet (in-list (sheets-in-view el from to))] [r (in-list (rows-of-sheet el (car sheet) (cdr sheet)))]
              #:when (and (> (row-end r) from) (< (max (placed-row-y r) (placed-row-top r)) to)))
    r))
;; -> a placement of the sheet at y in the view, and the place nearest y that has a row on it
(define (sheet-near el y)
  (define f (flow-of el)) (define p (pages-of el f))
  (define Y (desk-top el))
  ;; no row of the text's is on the pages after its end
  (define n (let up ([n (sheet-at el p f (+ Y y))]) (if (and (> n 0) (null? (paged-rows p f n))) (up (sub1 n)) n)))
  (define rows (filter-not repeated-row? (rows-of-sheet el n (exact-round (- (sheet-top el p n) Y)))))
  (values (placement f rows) (max (max (placed-row-y (first rows)) (placed-row-top (first rows))) (min y (- (row-end (last rows)) 1/2)))))

;; The page-setup of the sheet at y in the view
(define (sheet-setup-at el y)
  (define f (flow-of el)) (define p (pages-of el f))
  (paged-page-setup p (sheet-at el p f (max 0 (+ (desk-top el) y)))))

;; -> the page of a place of the flow's, and where on the desk its line's letters start
(define (line-on-desk el place)
  (define f (flow-of el)) (define p (pages-of el f))
  (define r (flow-place-row place)) (define line (flow-place-line place))
  (define down (+ (below-top f r) (flow-place-y place) (flow-row-space-before line)))
  (define n (page-with p f (flow-row-start r) down))
  (define-values (page found)
    ;; where a table's row is cut, a line that was not whole is on the next one
    (for*/fold ([page n] [found #f]) ([m (in-list (list n (add1 n) (sub1 n)))] #:unless found #:when (and (>= m 0) (page-there? p f m)))
      (define l (placement-line-of (placement f (own-rows p f m)) place))
      (if (and l (placed-line-in-sight? l)) (values m (placed-line-top l)) (values page #f))))
  (define (guess)
    (define row (findf (lambda (q) (= (flow-row-start (placed-row-row q)) (flow-row-start r))) (own-rows p f n)))
    (if row (+ (row-base f row) down) 0))
  (values page (+ (room-top el p page) (or found (guess)))))

;; s scrolled as little as shows its caret. With the first line of a page comes the page's upper edge, when there is room for both.
(define (revealed-on-sheet el s)
  (define f (flow-of el)) (define p (pages-of el f))
  (define place (flow-place-at f (text-view-state-caret s) (text-view-state-affinity s)))
  (define line (flow-place-line place))
  (define-values (n top) (line-on-desk el place))
  (define bottom (+ top (flow-row-line-height line)))
  (define high (full-height el))
  (define Y (desk-top el s))
  (define edge (page-start el p n))
  (define first? (and (< (- top (room-top el p n)) 1) (<= (- bottom edge) high)))
  (define to
    (cond [(< top (+ Y pad)) (if first? edge (- top pad))]
          [(> bottom (+ Y high (- pad))) (- (+ bottom pad) high)]
          [else #f]))
  (define down (if to (state-at-desk el s (min to (- top pad))) s))
  ;; and sideways, where the sheet is wider than the view
  (define over (sheet-overflow el))
  (cond
    [(= over 0) (struct-copy text-view-state down [scroll-x 0])]
    [else
     (define on (paged-page-setup p n))
     (define x (+ (sheet-lead el on) (fourth (sheet-margins on)) (flow-place-x place) (flow-caret-x f line (text-view-state-caret s) (text-view-state-affinity s))))
     (define now (min over (text-view-state-scroll-x s)))
     (define wide (desk-width el))
     (struct-copy text-view-state down
                  [scroll-x (max 0 (min over (cond [(< x (+ now 2)) (- x 24)] [(> x (+ now wide -2)) (+ (- x wide) 24)] [else now])))])]))
