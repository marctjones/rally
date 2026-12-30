#lang racket/base
;; The text view's text on sheets of paper (docs/DESIGN.md section 11, C2, "Documents in pages"; rally #436). The sheets lie on a desk, below one another
;; or several side by side (rally #521), and the view shows a part of it: page-layout.rkt says what is on each, and here is where each is. Y is a place on the desk, from its top; y one
;; in the view.
;;
;; The view's state keeps its scroll as it does without pages, a position and how far below the top of its row the view starts, so an edit further up
;; moves nothing. That is below 0 where the view starts in the margin above the row; and 0 for the row that a page starts with is the
;; page's upper edge, with the desk above it.
;;
;; The sheets of one document may be of several kinds (rally #621). Which page a place on the desk is on follows from the pages before it.
(require racket/list racket/math "../../base/text-lib.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/flow-heights.rkt"
         "../../mechanisms/placed-text.rkt" "../../mechanisms/page-layout.rkt" "../../mechanisms/page-foot.rkt" "../../mechanisms/text-view-state.rkt" "../../tree/element.rkt" "../../runtime/element-services.rkt" "state.rkt" "document.rkt" "column.rkt" "edge-lines.rkt")
(provide sheet-overflow sheet-lead sheet-left sheet-column sheets-column heights-of pages-of page-there? sheet-top desk-top desk-height state-at-desk state-at-page page-of sheets-in-view rows-of-sheet rows-on-sheets rows-again-on-sheets sheet-near sheet-beside line-on-desk revealed-on-sheet)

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
       (define width (sheet-text-width setup))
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
       (define width (sheet-text-width setup))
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
       (define width (sheet-text-width setup))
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

;; The sheets lie in rows, `across` in each and the last one shorter, their upper edges at one height.
;;
;; What of the desk is left free between two of them, and around them; and how wide it is.
(define (sheet-gap el) (if (page-setup-sheet? (paper el)) 0 16))
(define (desk-width el) (- (view-width el) (if (page-setup-sheet? (paper el)) 0 (unzoomed el bar-width))))
;; How many are side by side: what the view asks for or has room for, and no more than there are, so that these are in the middle.
(define (across el)
  (define asked (property el 'pages-across))
  (cond
    [(or (eqv? asked 1) (page-setup-sheet? (paper el))) 1]
    [else
     (define most (if (eq? asked 'fit) (max 1 (exact-floor (/ (- (desk-width el) (sheet-gap el)) (+ (widest-sheet el) (sheet-gap el))))) asked))
     (define f (flow-of el)) (define p (pages-of el f))
     (if (page-there? p f (sub1 most)) most (max 1 (paged-count p)))]))
;; Of a setup without sections there is one width, whatever the text is.
(define (widest-sheet el)
  (define on (paper el))
  (if (hash-empty? (page-setup-sections on)) (sheet-width on)
      (for/fold ([w 0]) ([s (in-vector (sections el))]) (max w (sheet-width (section-setup s))))))
(define (sheets-wide el widest k) (+ (* k widest) (* (sub1 k) (sheet-gap el))))
;; How far the sheets can be scrolled sideways: not at all while a whole row of them is in view, which is then in the middle.
(define (sheet-overflow el) (overflow el (widest-sheet el) (across el)))
(define (overflow el widest k)
  (if (page-setup-sheet? (paper el)) 0 (max 0 (- (+ (sheets-wide el widest k) (* 2 (sheet-gap el))) (desk-width el)))))
;; Each sheet is in the middle of its column, which is as wide as the widest. How far one of this page-setup is from the left end of the desk in column c, from 0; and
;; where it is in the view, after any scrolling sideways
(define (lead-in-column el setup c [widest (widest-sheet el)])
  (+ (sheet-gap el) (* c (+ widest (sheet-gap el))) (floor (/ (- widest (sheet-width setup)) 2))))
(define (left-in-column el setup c)
  (define widest (widest-sheet el)) (define k (across el))
  (define over (overflow el widest k))
  (+ (if (bar-left? el) (unzoomed el bar-width) 0)
     (if (> over 0)
         (- (lead-in-column el setup c widest) (exact-round (min over (text-view-state-scroll-x (view el)))))
         (+ (* c (+ widest (sheet-gap el))) (floor (/ (- (desk-width el) (sheets-wide el widest k) (- (sheet-width setup) widest)) 2))))))
;; They go the way that the view is read.
(define (column-of el n) (let* ([k (across el)] [c (remainder n k)]) (if (bar-left? el) (- k c 1) c)))
(define (setup-of el n) (paged-page-setup (pages-of el (flow-of el)) n))
(define (sheet-lead el n) (lead-in-column el (setup-of el n) (column-of el n)))
(define (sheet-left el n) (left-in-column el (setup-of el n) (column-of el n)))
(define (left-margin setup) (fourth (sheet-margins setup)))
;; -> where the text starts on sheet n in the view, and how wide it is there; and the same of all columns together
(define (sheet-column el n) (define on (setup-of el n)) (values (+ (sheet-left el n) (left-margin on)) (sheet-text-width on)))
(define (sheets-column el)
  (define last-column (sub1 (across el)))
  (for/fold ([from +inf.0] [to -inf.0] #:result (values from (- to from))) ([s (in-vector (sections el))])
    (define on (section-setup s))
    (define (text-left-in c) (+ (left-in-column el on c) (left-margin on)))
    (define-values (left right) (values (text-left-in 0) (+ (text-left-in last-column) (sheet-text-width on))))
    (if (eqv? from +inf.0) (values left right) (values (min from left) (max to right)))))

;; Where sheet n starts, from 0, one that is known, and the room between its margins
(define (sheet-top el p n)
  (define row (quotient n (across el)))
  (+ (rows-above p (across el) row) (* (add1 row) (sheet-gap el))))
;; How high the first `rows` rows of k sheets are together, each as high as its highest. Within a section all are the same.
(define (rows-above p k rows)
  (cond
    [(= k 1) (if (= rows 0) 0 (let ([n (sub1 rows)]) (+ (paged-above p n) (sheet-height (paged-page-setup p n)))))]
    [else
     (let up ([rows rows] [below 0])
       (cond
         [(= rows 0) below]
         [else
          (define n (sub1 (* rows k)))
          (define same (quotient (+ (paged-run p n) k -1) k))     ; the first row of this section alone
          (if (< same rows)
              (up same (+ below (* (- rows same) (sheet-height (paged-page-setup p n)))))
              (up (sub1 rows) (+ below (row-high p k (sub1 rows)))))]))]))
;; How high a row is, by those of its sheets that are known
(define (row-high p k row)
  (define-values (known _pos) (paged-reached p))
  (for/fold ([h 0]) ([n (in-range (* row k) (min known (* (add1 row) k)))]) (max h (sheet-height (paged-page-setup p n)))))
(define (room-top el p n) (+ (sheet-top el p n) (paged-top p n)))
;; The first sheet of the row at Y, to which the desk above it counts, or of the last row. It works out the pages up to there.
(define (sheet-at el p f Y)
  (define k (across el))
  (define (end)     ; of the rows that are known
    (define-values (n _pos) (paged-reached p))
    (define rows (if (paged-known? p) (rows-of n k) (quotient n k)))
    (+ (whole-rows p k rows) (* rows (sheet-gap el))))
  (define (there?) (> (end) Y))
  (page-there? p f 0)
  (unless (there?)
    (paged-measure! p (if (> (- Y (end)) (* many (sheet-height (paged-page-setup p 0)))) (flow-afresh f) f) there?))
  (define-values (n _pos) (paged-reached p))
  (let find ([lo 0] [hi (quotient (sub1 n) k)])      ; the last row that starts no later
    (cond [(= lo hi) (* lo k)]
          [else (define mid (quotient (+ lo hi 1) 2)) (if (<= (page-start el p (* mid k)) Y) (find mid hi) (find lo (sub1 mid)))])))
(define (rows-of n k) (quotient (+ n k -1) k))
;; the same as rows-above, where the last row may be shorter
(define (whole-rows p k rows) (if (= rows 0) 0 (+ (rows-above p k (sub1 rows)) (row-high p k (sub1 rows)))))
;; An estimate as the count is, until all are known
(define (desk-height el p)
  (define k (across el))
  (define rows (rows-of (paged-count p) k))
  (define high
    (cond [(= k 1) (paged-high p)]
          [(paged-known? p) (whole-rows p k rows)]
          [else (/ (paged-high p) k)]))
  (+ high (* (add1 rows) (sheet-gap el))))

;; How far r is below the first row that starts where it does, from which the state's offset counts.
(define (below-top f r)
  (let loop ([q (flow-top-row f (flow-row-start r))]) (if (or (not q) (eq? q r)) 0 (+ (flow-row-height q) (loop (flow-row-after f q))))))
(define (lead r) (if (flow-line? r) (flow-row-room-above r) 0))
;; The rows of page n that are the text's own there, and where they begin: below those of a table's head that stand there again
(define (own-rows p f n) (filter-not repeated-row? (paged-rows p f n)))
(define (own-top p f n) (for/fold ([y 0]) ([r (in-list (paged-rows p f n))] #:when (repeated-row? r)) (placed-row-bottom r)))
(define (starts-page? row rows top) (and (eq? row (car rows)) (>= (+ (placed-row-y row) (lead (placed-row-row row))) (- top 0.01))))
(define (row-base f row) (- (placed-row-y row) (below-top f (placed-row-row row))))

;; Where on the desk the view starts in state s. What state-at-desk was asked for is kept, and what is found here, since a frame asks again and again.
(define (desk-top el [s (view el)])
  (define f (flow-of el)) (define p (pages-of el f))
  (define-values (top off part) (values (text-view-state-top s) (text-view-state-offset s) (text-view-state-part s)))
  (define at (text-state-desk (state el)))
  (cond
    [(and at (eq? p (vector-ref at 0)) (= top (vector-ref at 1)) (= off (vector-ref at 2)) (eqv? part (vector-ref at 3))) (vector-ref at 4)]
    [else
     (define r (flow-top-row f (min top (rope-length (text-flow-text f)))))
     (define start (flow-row-start r))
     (define n (or (and part (page-of-part el p f r part off)) (page-with p f start (max off (lead r)))))
     (define rows (own-rows p f n))
     (define Y
      (cond
       [(null? rows) (max 0 (+ (room-top el p n) (- off (below-end p n))))]
       [else
        (define row (or (findf (lambda (q) (= (flow-row-start (placed-row-row q)) start)) rows) (car rows)))
        (if (and (= off 0) (starts-page? row rows (own-top p f n))) (page-start el p n) (max 0 (+ (room-top el p n) (row-base f row) off)))]))
     (set-text-state-desk! (state el) (vector p top off part Y))
     Y]))
;; The page that is `part` pages after the first of those that row r goes over, or #f when the row is not there, as after an edit in it, or the view does not start on that page
(define (page-of-part el p f r part off)
  (define n (+ part (page-with p f (flow-row-start r) (lead r))))
  (define row (and (page-there? p f n) (findf (lambda (q) (= (flow-row-start (placed-row-row q)) (flow-row-start r))) (own-rows p f n))))
  (define Y (and row (+ (room-top el p n) (row-base f row) off)))
  ;; from the margins above it on, which are at the foot of the row of sheets before
  (and row (<= (page-start el p (max 0 (- n (across el)))) Y (+ (sheet-top el p n) (sheet-height (paged-page-setup p n)))) n))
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
  ;; the page whose row is kept in place: the first at Y with text there, or where all of them end above it the one below
  (define below (+ at (across el)))
  (define (goes-on? m) (let ([rows (paged-rows p f m)]) (and (pair? rows) (< (- Y (room-top el p m)) (bottom (last rows))))))
  (define n
    (cond [(null? (paged-rows p f at)) at]
          [(for/first ([m (in-range at below)] #:when (and (page-there? p f m) (goes-on? m))) m)]
          [(and (page-there? p f below) (pair? (paged-rows p f below))) below]
          [else at]))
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
  ;; which of the pages that a row goes over it is, where the offset alone would say another: in the margins between them, the row's parts above and below are as near
  (define part
    (and row
         (let ([from (lead (flow-top-row f top))])
           (and (not (= n (page-with p f top (max kept from)))) (max 0 (- n (page-with p f top from)))))))
  (set-text-state-desk! (state el) (vector p top kept part Y))
  (struct-copy text-view-state s [top top] [offset kept] [part part]))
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

;; The sheets that show between from and to in the view, whether or not they do from left to right: (cons n y), y whole, so that all on a sheet is as sharp as it is without pages
(define (sheets-in-view el [from 0] [to (full-height el)])
  (define f (flow-of el)) (define p (pages-of el f))
  (define Y (desk-top el))
  (define end (if (page-setup-sheet? (paper el)) (sub1 to) to))   ; the surface of one sheet may be a part of a point higher than it
  (define first-one (sheet-at el p f (max 0 (+ Y from))))
  ;; where a sheet starts follows from the one before it, so none is worked out that does not show
  (define k (across el))
  (let loop ([n first-one] [top (sheet-top el p first-one)])
    (define y (exact-round (- top Y)))
    (define row (if (< y end) (for/list ([m (in-range n (+ n k))] #:when (page-there? p f m)) (cons m y)) '()))
    (if (null? row) '() (append row (loop (+ n k) (+ top (row-high p k (quotient n k)) (sheet-gap el)))))))
;; What sheet n shows, y below the view's top
(define (rows-of-sheet el n y)
  (define f (flow-of el)) (define p (pages-of el f))
  (define on (paged-page-setup p n))
  (define-values (tx _w) (sheet-column el n))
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
;; The sheet nearest a point of the view: of the row there the one it is on or beside
(define (sheet-beside el x y)
  (define f (flow-of el)) (define p (pages-of el f))
  (define first-one (sheet-at el p f (max 0 (+ (desk-top el) y))))
  (define (away n) (define left (sheet-left el n)) (max 0 (- left x) (- x (+ left (sheet-width (paged-page-setup p n))))))
  (argmin away (for/list ([n (in-range first-one (+ first-one (across el)))] #:when (page-there? p f n)) n)))
;; -> a placement of that sheet, and the place nearest y that has a row on it
(define (sheet-near el x y)
  (define f (flow-of el)) (define p (pages-of el f))
  (define Y (desk-top el))
  ;; no row of the text's is on the pages after its end
  (define n (let up ([n (sheet-beside el x y)]) (if (and (> n 0) (null? (paged-rows p f n))) (up (sub1 n)) n)))
  (define rows (filter-not repeated-row? (rows-of-sheet el n (exact-round (- (sheet-top el p n) Y)))))
  (values (placement f rows) (max (max (placed-row-y (first rows)) (placed-row-top (first rows))) (min y (- (row-end (last rows)) 1/2)))))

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
     (define x (+ (sheet-lead el n) (left-margin (paged-page-setup p n)) (flow-place-x place) (flow-caret-x f line (text-view-state-caret s) (text-view-state-affinity s))))
     (define now (min over (text-view-state-scroll-x s)))
     (define wide (desk-width el))
     (struct-copy text-view-state down
                  [scroll-x (max 0 (min over (cond [(< x (+ now 2)) (- x 24)] [(> x (+ now wide -2)) (+ (- x wide) 24)] [else now])))])]))
