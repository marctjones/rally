#lang racket/base
;; A long text on pages of paper (layer 2; docs/DESIGN.md section 11, C2, "Documents in pages"; rally #436): how large the paper is, and where
;; in the text each page starts. Pages are a layout of a flow (text-flow.rkt) and no part of the text.
;;
;;   (page-setup #:paper 'default #:margins 72 #:scale 1 #:header #f #:footer #f #:header-distance #f #:footer-distance #f #:first-number #f #:sections (hash))
;;                    in points, 72 to the inch
;;       #:paper      'default, the size the print system starts with; 'a4, 'letter and so on; or (cons width height)
;;       #:margins    one number, or (list top right bottom left)
;;       #:scale      how many pixels of a view a point is: 4/3 for a text whose sizes are 96 to the inch, as in a word processor (rally #524)
;;       #:header, #:footer   (n count -> what stands in the upper or the lower margin of page n, from 1, of count): a string, which is centred,
;;                    a rich text, an editor state with the decorations of its own, such as pictures, a page-line, or #f. While the pages are still being worked out count is an estimate.
;;                    One that takes three arguments is given a page-info too
;;       #:header-distance, #:footer-distance    how far from the paper's edge the header and the footer stand (rally #629). What is higher than the margin then
;;                    moves the text of its page away. #f: in the middle of the margin, and what is higher is cut
;;       #:first-number   the number of the first page, or of the section's first one; #f: 1, or for a section the one after the page before
;;       #:sections   a hash from the names of sections to a page-setup for each (rally #621). A section starts a page with the paragraph that has its name as
;;                    the attribute 'section, and goes on to the next one that does. A name that is not in the hash starts nothing
;;   (page-info number sheet section section-page section-count setup)   a page: the number it has, which it is of all, from 1, the name of its section, or #f,
;;                    which it is of the section's and how many those are, and the page-setup that it goes by
;;   (page-line #:left #f #:middle #f #:right #f)     what stands at the left, in the middle and at the right of a margin, each as above (rally #521)
;;   (sheet-width s)  (sheet-height s)  (sheet-margins s)     its paper and margins in the pixels that a text is laid out in
;;   (page-setup-as-sheet s)    the same for a surface of one sheet, as printing takes it: no room between the pages and no desk under them
;;
;;   (sections-in text properties setup)     where the sections of a text start, as a vector of them, the first at 0 with setup itself, unless one starts there
;;   (sections-widths sections)  how wide the text is in each, as a flow takes it (text-flow.rkt)
;;   (page-plan sections high key)   what the pages of a text go by. high: side setup number count info -> how many pixels a header or a footer needs, or #f where none has a
;;                              distance from the edge; key: what the answers of high depend on besides, compared with equal?
;;   (make-paged h plan)        the pages of a text whose heights are h (flow-heights.rkt). plan: a page-plan, or a number, so much room between the margins
;;   (paged-next p h plan)      those after p's text or its look has changed, with what of them still holds. Called before h is asked anything
;;   (paged-page! p f n)        whether there is a page n, counted from 0; it works out those up to it. f: the flow, or one like it (flow-afresh)
;;   (paged-measure! p f enough?)    works out pages until enough? says yes; -> whether all are known
;;   (paged-reached p)          -> how many are known, and the position up to which the text is on them, or #f when all of it is
;;   (paged-known? p)  (paged-count p)     whether all are, and how many there are: an estimate until then
;;   (paged-mark p n)           where page n, one that is known, starts: a position, how far below the top of the row that starts there, and how far below
;;                              that again the page before went on
;;   (paged-page-of! p f pos off)    the page that shows what is off below the top of the row that starts at pos
;;   (paged-page-setup p n)  (paged-room p n)  (paged-top p n)    the setup of page n, how high its text may be, and how far below its sheet's edge that starts
;;   (paged-above p n)          how high the sheets before page n are together
;;   (paged-high p)             how high all are together, an estimate as the count is
;;   (paged-info p n)           the page-info of page n; with an estimate for the section's count until all pages of it are known
;;   (paged-rows p f n)         what page n shows, from the top down, as placed rows (placed-text.rkt) from the left upper corner of the room
;;
;; A page that starts inside a table, below the rows that head it, shows those rows again at its top (repeated-row, placed-text.rkt), and has so much
;; less room. That goes by where it starts alone, and so does not stand in its mark.
;;
;; A page is its mark and the next one's: it shows the rows from the one to the other. A mark below a paragraph's space leaves that space out, and one
;; inside a table's row cuts the row. The lines of two cells do not end at one height: so the page before may have gone on for a stretch below the mark (skip),
;; of which the one shows the lines that end in it and the other those that go on. Where a page ends goes by its mark and by the text from there on to a place that is kept with it (seen);
;; so after an edit a page holds that starts where one did and has nothing of what changed up to that place, if it has the room that it had.
;;
;; How much room a page has goes by its section, and with a header or a footer that has a distance from the edge by how high that is on this page. That is asked
;; once for each page and kept. The count is not known by then, and may be another once it is: so all of the asking is done with a count of a thousand more than the
;; page's number, on the screen and on paper alike.
(require "../base/contract.rkt" racket/list "text-flow.rkt" "flow-heights.rkt" "placed-text.rkt" "../base/text-lib.rkt" "../base/rich-text.rkt"
         (only-in "../base/platform-lib.rkt" default-paper-size paper-size-by-name paper-size-width paper-size-height))
(define points/c (and/c rational? positive?))
(define margin/c (and/c rational? (>=/c 0)))
(struct page-line (left middle right) #:transparent)
(define said/c (or/c #f string? rich-text? editor-state?))
(struct page-setup (width height margins scale header footer header-distance footer-distance first-number sections sheet?) #:transparent)
(struct page-info (number sheet section section-page section-count setup) #:transparent)
(define number/c exact-nonnegative-integer?)
(define count/c exact-positive-integer?)
(define edge/c (first-or/c #f (-> number/c count/c page-info? (or/c said/c page-line?)) (-> number/c count/c (or/c said/c page-line?))))
(define sections/c (hash/c any/c page-setup? #:immutable #t #:flat? #t))
(define place/c exact-nonnegative-integer?)
(provide
 (contract-out
  [page-setup? (-> any/c boolean?)]
  [rename setup page-setup (->* () (#:paper (or/c 'default 'a4 'a3 'a5 'letter 'legal (cons/c points/c points/c))
                                    #:margins (or/c margin/c (list/c margin/c margin/c margin/c margin/c)) #:scale points/c #:header edge/c #:footer edge/c
                                    #:header-distance (or/c #f margin/c) #:footer-distance (or/c #f margin/c) #:first-number (or/c #f number/c) #:sections sections/c)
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
  [page-setup-header-distance (-> page-setup? (or/c #f margin/c))]
  [page-setup-footer-distance (-> page-setup? (or/c #f margin/c))]
  [page-setup-first-number (-> page-setup? (or/c #f number/c))]
  [page-setup-sections (-> page-setup? sections/c)]
  [page-info? (-> any/c boolean?)]
  [page-info-number (-> page-info? number/c)]
  [page-info-sheet (-> page-info? count/c)]
  [page-info-section (-> page-info? any/c)]
  [page-info-section-page (-> page-info? count/c)]
  [page-info-section-count (-> page-info? count/c)]
  [page-info-setup (-> page-info? page-setup?)]
  [page-says (-> edge/c number/c count/c page-info? (or/c said/c page-line?))]
  [struct section ([start place/c] [name any/c] [setup page-setup?])]
  [sections-in (-> rope? property-set? page-setup? sections-found/c)]
  [sections-widths (-> sections-found/c (or/c points/c (vectorof (cons/c place/c points/c))))]
  [struct page-plan ([sections sections-found/c] [high (or/c #f (-> (or/c 'header 'footer) page-setup? number/c count/c page-info? (>=/c 0)))] [key any/c])]
  [page-setup-sheet? (-> page-setup? boolean?)]
  [page-setup-as-sheet (-> page-setup? page-setup?)]
  [paged? (-> any/c boolean?)]
  [paged-heights (-> paged? flow-heights?)]
  [paged-plan (-> paged? page-plan?)]
  [make-paged (-> flow-heights? (or/c points/c page-plan?) paged?)]
  [paged-next (-> paged? flow-heights? (or/c points/c page-plan?) paged?)]
  [paged-page! (-> paged? text-flow? place/c boolean?)]
  [paged-measure! (-> paged? text-flow? (-> any/c) boolean?)]
  [paged-reached (-> paged? (values place/c (or/c #f place/c)))]
  [paged-known? (-> paged? boolean?)]
  [paged-count (-> paged? exact-positive-integer?)]
  [paged-mark (-> paged? place/c (values place/c (>=/c 0) (or/c #f (>=/c 0))))]
  [paged-page-of! (-> paged? text-flow? place/c real? place/c)]
  [paged-page-setup (-> paged? place/c page-setup?)]
  [paged-room (-> paged? place/c points/c)]
  [paged-top (-> paged? place/c margin/c)]
  [paged-above (-> paged? place/c (>=/c 0))]
  [paged-high (-> paged? (>=/c 0))]
  [paged-info (-> paged? place/c page-info?)]
  [paged-rows (-> paged? text-flow? place/c (listof placed-row?))]))

;; ---- paper ----------------------------------------------------------------------------------------

(define (new-page-line #:left [left #f] #:middle [middle #f] #:right [right #f]) (page-line left middle right))
(define (setup #:paper [paper 'default] #:margins [margins 72] #:scale [scale 1] #:header [header #f] #:footer [footer #f]
               #:header-distance [header-distance #f] #:footer-distance [footer-distance #f] #:first-number [first-number #f] #:sections [sections (hash)])
  (define-values (w h)
    (cond [(pair? paper) (values (car paper) (cdr paper))]
          [else (define size (if (eq? paper 'default) (default-paper-size) (paper-size-by-name paper)))
                (values (paper-size-width size) (paper-size-height size))]))
  (define all (if (list? margins) margins (make-list 4 margins)))
  ;; less than this holds no word and no line, and would make a page of each letter
  (unless (and (>= (- w (second all) (fourth all)) 36) (>= (- h (first all) (third all)) 36))
    (raise-arguments-error 'page-setup "the margins leave no room on the paper" "margins" margins "width" w "height" h))
  ;; one text is laid out at one scale
  (for ([(name s) (in-hash sections)] #:unless (= (page-setup-scale s) scale))
    (raise-arguments-error 'page-setup "a section has another scale than the text" "section" name "scale" (page-setup-scale s) "the text's scale" scale))
  (page-setup w h all scale header footer header-distance footer-distance first-number sections #f))
(define (page-setup-as-sheet s) (struct-copy page-setup s [sheet? #t]))
(define (sheet-width s) (* (page-setup-scale s) (page-setup-width s)))
(define (sheet-height s) (* (page-setup-scale s) (page-setup-height s)))
(define (sheet-margins s) (for/list ([m (in-list (page-setup-margins s))]) (* (page-setup-scale s) m)))
(define (text-width s) (let ([m (sheet-margins s)]) (- (sheet-width s) (second m) (fourth m))))
;; What a header or a footer says on a page.
(define (page-says edge number count info) (and edge (if (procedure-arity-includes? edge 3) (edge number count info) (edge number count))))

;; ---- sections ---------------------------------------------------------------------------------------

;; From start on, to where the next one starts.
(struct section (start name setup))
;; Checked without a wrapper round the vector: a plan holds for as long as its sections are the same vector (elements/text/sheets.rkt)
(define sections-found/c (vectorof section? #:immutable #t #:flat? #t))
(define (sections-in t properties setup)
  (define setups (page-setup-sections setup))
  (define found
    (if (hash-empty? setups)
        '()
        (for*/list ([r (in-list (property-set-of-key properties 'section))]
                    [own (in-value (hash-ref setups (third r) #f))] #:when own
                    ;; a range may have several breaks in it, one after another
                    [line (in-range (rope-offset->line t (first r)) (add1 (rope-offset->line t (sub1 (second r)))))]
                    [start (in-value (rope-line->offset t line))]
                    [at (in-value (paragraph-break t start))]
                    #:when (and at (<= (first r) at) (< at (second r)) (starts-section? t properties start at)))
          (section start (third r) own))))
  (vector->immutable-vector (list->vector (if (and (pair? found) (= 0 (section-start (car found)))) found (cons (section 0 #f setup) found)))))
;; Whether a section can start with the paragraph from start to its break at: in a table only with the first of the table, all of which is then in it.
(define (starts-section? t properties start at)
  (define (ends at) (hash-ref (property-set-at properties at) 'ends #f))
  (case (ends at)
    [(row table) #f]
    [(cell cell-paragraph) (or (= start 0) (not (memq (ends (sub1 start)) '(cell-paragraph cell row))))]
    [else #t]))
(define (sections-widths sections)
  (define widths (for/list ([s (in-vector sections)]) (text-width (section-setup s))))
  (if (andmap (lambda (w) (= w (car widths))) widths)
      (car widths)
      (for/vector ([s (in-vector sections)] [w (in-list widths)]) (cons (section-start s) w))))

(struct page-plan (sections high key))
;; Pages with so much room, for what has no paper.
(define (plan-of room)
  (if (page-plan? room) room (page-plan (vector-immutable (section 0 #f (page-setup 1 room '(0 0 0 0) 1 #f #f #f #f #f (hash) #f))) #f #f)))
;; How far down its sheet the text of a page starts, and how much room it has: what the margins leave, or less for a header and a footer that have a distance from
;; the edge and need more than their margins. They take three quarters of it at the most, or no text would get on.
(define (frame-for plan setup number info)
  (define high (page-plan-high plan))
  (define-values (top _right bottom _left) (apply values (sheet-margins setup)))
  (define room (- (sheet-height setup) top bottom))
  (define (more side edge distance margin)
    (if (and high edge distance)
        (max 0 (ceiling (- (+ (* (page-setup-scale setup) distance) (high side setup number (+ number 1000) info)) margin)))
        0))
  (define above (more 'header (page-setup-header setup) (page-setup-header-distance setup) top))
  (define below (more 'footer (page-setup-footer setup) (page-setup-footer-distance setup) bottom))
  (define fit (if (> (+ above below) (* 3/4 room)) (/ (* 3/4 room) (+ above below)) 1))
  (define-values (from-top from-bottom) (values (floor (* fit above)) (floor (* fit below))))
  (values (+ top from-top) (- room from-top from-bottom)))

;; ---- the pages that are known ---------------------------------------------------------------------

;; It starts at mark, and the next one at next, or #f for the last page. A mark is (list pos off skip). skip #f: a line is cut there, one higher than a page. seen:
;; the place up to which the text was looked at to say so. stand: where it stands among the others.
(struct page (mark next seen stand))
;; section: which one of the plan's; in: which page of that one, from 1; number: the one it has; from: how high the sheets before the section are together; top,
;; room: how far down the sheet the text starts, and how much room there is
(struct stand (section in number from top room))
(define (page-pos pg) (first (page-mark pg)))
(define (page-off pg) (second (page-mark pg)))
;; found: the pages known from the first on, n of them, in a vector with room for more. held: others that hold for this text, by their marks, which are
;; pages of it when the one before ends there. kept: what paged-rows gave. plan: a page-plan. frames: what frame-for said, by the page, for a plan whose
;; headers have a say.
(struct paged (heights plan [found #:mutable] [n #:mutable] held kept frames))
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
;; The one that holds for a mark and has the room that a page there has now, at its new place, or #f.
(define (held-at pg at)
  (and pg (= (stand-room (page-stand pg)) (stand-room at)) (page (page-mark pg) (page-next pg) (page-seen pg) at)))
;; Goes on over the pages that hold already, as far as no header has to be asked how high it is.
(define (follow! p)
  (define m (next-mark p))
  (define held (and m (hash-ref (paged-held p) m #f)))
  (define at (and held (stand-of p m #f)))
  (define pg (and at (held-at held at)))
  (when pg (add-page! p pg) (follow! p)))

;; Where the page that starts at mark m after those found stands. ask?: whether a header may be asked how high it is; without, #f where one has to be
(define (stand-of p m ask?)
  (define plan (paged-plan p))
  (define sections (page-plan-sections plan))
  (define before (and (> (paged-n p) 0) (page-stand (last-page p))))
  (define s   ; the last section that starts no later
    (let on ([i (if before (stand-section before) 0)])
      (if (and (< (add1 i) (vector-length sections)) (<= (section-start (vector-ref sections (add1 i))) (first m))) (on (add1 i)) i)))
  (if (and before (= s (stand-section before)))
      (if (page-plan-high plan)
          (framed p ask? s (add1 (stand-in before)) (add1 (stand-number before)) (stand-from before))
          (stand s (add1 (stand-in before)) (add1 (stand-number before)) (stand-from before) (stand-top before) (stand-room before)))     ; as the page before it
      (framed p ask? s 1 (or (page-setup-first-number (setup-of p s)) (if before (add1 (stand-number before)) 1))
              (if before (+ (stand-from before) (* (stand-in before) (sheet-height (setup-of p (stand-section before))))) 0))))
(define (framed p ask? s in number from)
  (define plan (paged-plan p))
  (define sheet (add1 (paged-n p)))
  (define name (section-name (vector-ref (page-plan-sections plan) s)))
  (define (work-out) (let-values ([(top room) (frame-for plan (setup-of p s) number (page-info number sheet name in (+ in 1000) (setup-of p s)))]) (cons top room)))
  (define key (and (page-plan-high plan) (list sheet number in name)))
  (define frame
    (cond [(not key) (work-out)]
          [(hash-ref (paged-frames p) key #f)]
          [ask? (when (> (hash-count (paged-frames p)) (+ 2000 (* 4 sheet))) (hash-clear! (paged-frames p)))     ; of pages that have moved on since
                (let ([v (work-out)]) (hash-set! (paged-frames p) key v) v)]
          [else #f]))
  (and frame (stand s in number from (car frame) (cdr frame))))

(define (make-paged h plan) (paged h (plan-of plan) (make-vector 16 #f) 0 (hash) (make-hasheqv) (make-hash)))
(define (paged-next old h plan0)
  (define plan (plan-of plan0))
  (define c (and (not (eq? h (paged-heights old))) (flow-heights-change h)))
  (define (moved pos) (if c (changes-map-pos c pos #:side 'after) pos))
  (define len (if c (changes-length c) +inf.0))
  (define (still pg)
    (define-values (pos next seen)
      (values (moved (page-pos pg)) (and (page-next pg) (cons (moved (first (page-next pg))) (rest (page-next pg))))
              (if (> (page-seen pg) len) (places-in h) (moved (page-seen pg)))))
    (and (heights-known-in? h pos seen) (not (ormap (lambda (at) (and (< pos at) (<= at seen))) moved-sections))
         (page (cons pos (rest (page-mark pg))) next seen (page-stand pg))))
  ;; where a section starts now and did not, or did and does not
  (define moved-sections
    (let ([starts (lambda (plan) (for/list ([s (in-vector (page-plan-sections plan))]) (section-start s)))])
      (define-values (before after) (values (map moved (starts (paged-plan old))) (starts plan)))
      (if (equal? before after) '() (append (remv* before after) (remv* after before)))))
  (define same? (or c (eq? h (paged-heights old))))
  ;; those that were found, and from the last of them on, where they were not all found yet, those that held
  (define reached (if (> (paged-n old) 0) (page-pos (last-page old)) 0))
  (define candidates
    (if same?
        (append (for/list ([i (in-range (paged-n old))]) (page-ref old i))
                (if (paged-known? old) '() (for/list ([pg (in-hash-values (paged-held old))] #:when (> (page-pos pg) reached)) pg)))
        '()))
  (define held (for*/hash ([pg (in-list candidates)] [now (in-value (still pg))] #:when now) (values (page-mark now) now)))
  (define p (paged h plan (make-vector 16 #f) 0 held (make-hasheqv) (if (equal? (page-plan-key plan) (page-plan-key (paged-plan old))) (paged-frames old) (make-hash))))
  (follow! p)
  p)

(define (paged-reached p) (values (paged-n p) (let ([m (next-mark p)]) (and m (first m)))))
(define (paged-known? p) (not (next-mark p)))
(define (find-next! p f)
  (define m (next-mark p))
  (define at (stand-of p m #t))
  (add-page! p (or (held-at (hash-ref (paged-held p) m #f) at) (page-from (paged-heights p) f (page-plan-sections (paged-plan p)) at m)))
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
  (if (paged-known? p) n (for/fold ([n n]) ([s+left (in-list (left-to-find p))]) (+ n (cdr s+left)))))
;; About how many pages are still to be found in each section, as (list (cons section count) ...): by how much of the text is left, and how high all of it is
(define (left-to-find p)
  (define at (car (next-mark p)))
  (define sections (page-plan-sections (paged-plan p)))
  (define all (places-in (paged-heights p)))
  (define total (heights-total (paged-heights p)))
  (for/list ([s (in-vector sections)] [i (in-naturals)]
             #:when (or (= (add1 i) (vector-length sections)) (> (section-start (vector-ref sections (add1 i))) at)))
    (define from (max at (section-start s)))
    (define to (if (= (add1 i) (vector-length sections)) all (section-start (vector-ref sections (add1 i)))))
    (define left (- (/ to all) (/ from all)))
    (define-values (_top room) (frame-for (page-plan sections #f #f) (section-setup s) 1 #f))
    (cons i (max 1 (inexact->exact (ceiling (/ (* left total) room)))))))
(define (setup-of p i) (section-setup (vector-ref (page-plan-sections (paged-plan p)) i)))
(define (page-stand-of p n) (page-stand (page-ref p n)))
(define (paged-page-setup p n) (setup-of p (stand-section (page-stand-of p n))))
(define (paged-room p n) (stand-room (page-stand-of p n)))
(define (paged-top p n) (stand-top (page-stand-of p n)))
(define (paged-above p n)
  (define at (page-stand-of p n))
  (+ (stand-from at) (* (sub1 (stand-in at)) (sheet-height (paged-page-setup p n)))))
(define (paged-high p)
  (define n (paged-n p))
  (define found (if (= n 0) 0 (+ (paged-above p (sub1 n)) (sheet-height (paged-page-setup p (sub1 n))))))
  (if (paged-known? p) found (for/fold ([y found]) ([s+left (in-list (left-to-find p))]) (+ y (* (cdr s+left) (sheet-height (setup-of p (car s+left))))))))
(define (paged-info p n)
  (define at (page-stand-of p n))
  (define s (stand-section at))
  ;; those found: up to the first one of another section
  (define last-one
    (let find ([lo n] [hi (sub1 (paged-n p))])
      (if (>= lo hi) lo (let ([mid (quotient (+ lo hi 1) 2)]) (if (= s (stand-section (page-stand-of p mid))) (find mid hi) (find lo (sub1 mid)))))))
  (define more (if (or (paged-known? p) (< last-one (sub1 (paged-n p)))) 0 (for/first ([s+left (in-list (append (left-to-find p) (list (cons s 0))))] #:when (= s (car s+left))) (cdr s+left))))
  (page-info (stand-number at) (add1 n) (section-name (vector-ref (page-plan-sections (paged-plan p)) s)) (stand-in at) (+ (stand-in at) (- last-one n) more) (setup-of p s)))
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
(define (set-break f sections from to)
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
  (define named (for*/list ([s (in-vector sections)] [start (in-value (section-start s))] #:when (and (< from start) (<= start to) (= start (flow-row-start (flow-row-at f start))))) start))
  (define all (append starts inside named))
  (and (pair? all) (apply min all)))

;; The page that starts at a mark, which stands at `at`.
(define (page-from h f sections at from)
  (define whole-room (stand-room at))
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
  (define set (set-break f sections pos (if over (flow-row-start over) (rope-length t))))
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
  (page from next seen at))

;; ---- what a page shows --------------------------------------------------------------------------------

(define (paged-rows p f n)
  (hash-ref! (paged-kept p) n
             (lambda ()
               (define pg (page-ref p n))
               (define-values (pos off skip) (apply values (page-mark pg)))
               (define first-row (flow-top-row f pos))
               (define-values (again high) (rows-again f (paged-room p n) first-row))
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
