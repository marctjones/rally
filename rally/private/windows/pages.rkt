#lang racket/base
;; A tree as pages of paper (layer 5; docs/DESIGN.md §9 "Printing", rally #283).
;;
;;   (paginate view #:paper 'default #:margins 54 #:theme light-theme #:header #f #:footer #f) -> (listof print-page?)
;;       lays view out as wide as the paper is between its margins, as high as it gets, and cuts what it draws into pages.
;;       A page ends above a line of text, a picture, or a small shape such as a button that would not fit whole, and
;;       within one only where it is higher than a page. An element with #:page-break-before? is the first on its page. A unit of the tree is a point, 72 to the inch.
;;       #:paper      'default, the size the print system starts with; 'a4, 'letter and so on; or (cons width height)
;;                    in points, the wider first for a page on its side
;;       #:margins    in points, on every side; #:header and #:footer go in the middle of the upper and lower one:
;;                    (n count -> element or #f), for page n, from 1, of count
;;   (paginate-text document (page-setup) #:font #f #:line-spacing 1.25 #:paragraph-space 'both #:decorations '() #:floating #f #:theme light-theme)
;;       -> (listof print-page?), a document of a text view on the pages that the view has with the same #:pages, #:font, #:line-spacing,
;;       #:paragraph-space, #:decorations and #:floating (rally #436, #537).
;;       print.rkt has the same without holding the interface thread, paginate-text-soon, by text-paging
;;   Pages are immutable values: (append (paginate a) (paginate b)) starts b on a page of its own.
;;
;; view is in no window, and may go in one afterwards. It is drawn once, as it is now, with nothing moving.
(require "../base/contract.rkt" racket/flonum racket/list racket/match racket/math
         "../drawing/print-page.rkt" "../drawing/page-structure.rkt" "../base/platform-lib.rkt" "../runtime/root.rkt" (submod "../runtime/root.rkt" printing) "../drawing/theme.rkt" "../drawing/path.rkt" "../drawing/picture.rkt"
         "../drawing/gfx.rkt" (submod "../drawing/gfx.rkt" recording) "../tree/element-author.rkt" "../base/geom.rkt" "../drawing/current-backend.rkt"
         "../drawing/drawing-backend.rkt" "../drawing/shaped-text.rkt" "../theme/default.rkt"
         "../base/text-lib.rkt" "../drawing/font.rkt" "../mechanisms/page-layout.rkt" "../tree/text-decoration.rkt" "../tree/floating.rkt" "../elements/text-view.rkt" (only-in "../elements/text/state.rkt" make-printed!)
         "../elements/dialog.rkt" "../controls/choice.rkt" "../controls/number-field.rkt" "../controls/simple.rkt"
         "../tree/action.rkt" "../tree/signal.rkt" "../mechanisms/layout.rkt" "../base/words.rkt" racket/list)

(define points/c (and/c rational? positive?))
(define paper/c (or/c 'default 'a4 'a3 'a5 'letter 'legal (cons/c points/c points/c)))
(define edge/c (or/c #f (-> exact-positive-integer? exact-positive-integer? (or/c #f element?))))
(provide
 (contract-out
  [paginate (->* (element?) (#:paper paper/c #:margins (and/c rational? (>=/c 0)) #:theme theme? #:header edge/c #:footer edge/c)
                 (listof print-page?))]
  [paginate-text (->* (editor-state? page-setup?)
                      (#:font (or/c #f font?) #:line-spacing (>=/c 1) #:paragraph-space (or/c 'both 'larger)
                       #:decorations (or/c decoration-source/c (listof decoration-source/c)) #:floating (or/c #f (-> any/c (or/c #f floating?))) #:theme theme?)
                      (listof print-page?))]
  [text-paging (->* (editor-state? page-setup? (or/c #f font?) (>=/c 1) (or/c 'both 'larger) (or/c decoration-source/c (listof decoration-source/c)) theme?) (#:floating (or/c #f (-> any/c (or/c #f floating?))))
                   (values (-> (-> any/c) (values (or/c #f (listof print-page?)) (real-in 0 1))) (-> any)))]
  [page-setup-dialog (->* () (#:open? (or/c boolean? signal?) #:on-dismiss (or/c #f (-> any))
                              #:paper paper/c #:margins (and/c rational? (>=/c 0))
                              #:on-choose (or/c #f (-> paper/c (and/c rational? (>=/c 0)) any)))
                          element?)]))

(define (paginate view #:paper [paper 'default] #:margins [margin 54] #:theme [theme light-theme] #:header [header #f] #:footer [footer #f])
  (define-values (w h) (paper-points paper))
  (define-values (room-w room-h) (values (exact-floor (- w (* 2 margin))) (- h (* 2 margin))))
  (unless (and (positive? room-w) (positive? room-h))
    (raise-arguments-error 'paginate "the margins leave no room on the paper" "margins" margin "width" w "height" h))
  (define-values (ops high breaks) (tree-drawing view room-w theme (make-marking)))
  (define lines (by-line ops))
  (define slices
    (let ([all (for/list ([s (in-list (page-spans (unbroken lines 0 room-h) high room-h breaks))])
                 (cons (car s) (let ([on (slice lines (car s) (cdr s))]) (if (blank? on) '() on))))])
      ;; room under the last thing drawn takes no page, but a tree that draws nothing is one page
      (or (let ([shown (dropf-right all (lambda (s) (null? (cdr s))))]) (and (pair? shown) shown)) (list (car all)))))
  (define count (length slices))
  ;; what a header or a footer draws, and where: in the middle of the margin that starts at top
  (define (edge make n top)
    (define el (and make (make n count)))
    (cond [el (define-values (ops high _breaks) (tree-drawing el room-w theme))
              (list ops (+ top (/ (- margin high) 2)))]
          [else #f]))
  (for/list ([s (in-list slices)] [n (in-naturals 1)])
    (define edges (filter values (list (edge header n 0) (edge footer n (- h margin)))))
    (marked-page w h
                 (lambda (g)
                   (draw-decoration! g
                     (lambda ()
                       (for ([e (in-list edges)]) (draw-list! g (car e) margin (cadr e)))
                       ;; as wide as the paper, so a shadow or a slanted letter at the side is whole
                       (call-with-clip g 0 margin w room-h
                         (lambda () (draw-list! g (cdr s) margin (- margin (car s))))))))
                 (parts-drawn (cdr s)))))

;; By a text view on a surface of one sheet, scrolled from page to page.
(define (paginate-text document setup #:font [font #f] #:line-spacing [spacing 1.25] #:paragraph-space [space 'both]
                       #:decorations [decorations '()] #:floating [floating #f] #:theme [theme light-theme])
  (define-values (go! close!) (text-paging document setup font spacing space decorations theme #:floating floating))
  (dynamic-wind void (lambda () (let-values ([(pages _done) (go! (lambda () #f))]) pages)) close!))

;; -> (go! done?), which works until done? says so, at least a page, and gives the pages or #f, and how much is done, from 0 to 1;
;;    and (close!), for when nobody asks for more
(define (text-paging document setup font spacing space decorations theme #:floating [floating #f])
  (define-values (w h) (values (sheet-width setup) (sheet-height setup)))
  (define small (/ 1 (page-setup-scale setup)))   ; the sheets are laid out in the view's pixels, and drawn as large as the paper is
  (define view (text-view document #:pages (page-setup-as-sheet setup) #:line-spacing spacing #:paragraph-space space #:decorations decorations #:floating floating #:read-only? #t))
  (make-printed! view)
  (when font (set-property! view 'font font))
  (define r (make-root view #:width w #:height (exact-ceiling h) #:scale print-scale #:theme theme #:clock #f))
  (define marking (make-marking))      ; one for all pages: a paragraph that goes over the end of one is one part
  (define begun? #f)
  (define laid-out 0)    ; how much of the text is on pages: all of it before the first is drawn, so that a footer can say how many there are
  (define drawn '())     ; the last page first
  (define laying 2/5)    ; of the whole time, about
  (define (draw-page n)
    ;; the surface is as large as the page: those of a section may be of another size
    (define on (text-view-page-setup view n))
    (define-values (w h) (values (sheet-width on) (exact-ceiling (sheet-height on))))
    (unless (and (= w (root-width r)) (= h (root-height r))) (root-resize! r w h) (void (root-frame! r)))
    (text-view-scroll-to-page! view n)
    (void (root-frame! r))
    (define g (make-gfx (root-width r) (root-height r) print-scale #:marking marking))
    (root-draw-tree! r g)
    (define ops (recorded g))
    (marked-page (page-setup-width on) (page-setup-height on)
                 (lambda (g)
                   (draw-decoration! g
                     (lambda () (if (= small 1) (draw-list! g ops 0 0) (call-with-transform g 0 0 #:scale small (lambda () (draw-list! g ops 0 0)))))))
                 (parts-drawn ops)))
  (define (go! done?)
    ;; a page at least, also when the time was up before the work began, as after a garbage collection
    (define asked? #f)
    (define (enough?) (begin0 (and asked? (done?)) (set! asked? #t)))
    (unless begun? (set! begun? #t) (void (root-frame! r)))
    (when (< laid-out 1) (set! laid-out (text-view-measure-pages! view enough?)))
    (cond
      [(< laid-out 1) (values #f (* laying laid-out))]
      [else
       (define count (text-view-page-count view))
       (let loop ([n (add1 (length drawn))])
         (cond [(> n count) (values (reverse drawn) 1)]
               [(enough?) (values #f (+ laying (* (- 1 laying) (/ (sub1 n) count))))]
               [else (set! drawn (cons (draw-page n) drawn)) (loop (add1 n))]))]))
  (values go! (lambda () (root-close! r))))

(define (paper-points paper)
  (cond [(pair? paper) (values (car paper) (cdr paper))]
        [else (define size (if (eq? paper 'default) (default-paper-size) (paper-size-by-name paper)))
              (values (paper-size-width size) (paper-size-height size))]))

;; Places go by quarters of a point, finer than a screen's.
(define print-scale 4)
;; What el draws at this width, how high it is then, and where the elements with #:page-break-before? are.
(define (tree-drawing el width theme [marking #f])
  (define r (make-root el #:width width #:height 1 #:scale print-scale #:theme theme #:clock #f))
  (dynamic-wind
   void
   (lambda ()
     (define-values (_ high) (root-natural-size r width))
     (root-resize! r width (max 1 (exact-ceiling high)))
     (void (root-frame! r))
     (define g (make-gfx width (root-height r) print-scale #:marking marking))
     (root-draw-tree! r g)
     (define tree (root-element r))
     (define breaks
       (for/list ([e (in-list (cons tree (element-descendants tree)))] #:when (property e 'page-break-before?))
         (rect-y (element-absolute-bounds e))))
     (values (recorded g) (root-height r) (sort breaks <)))
   (lambda () (root-close! r))))

;; ---- what a drawing covers, from top to bottom --------------------------------------------------------
;; gfx.rkt says what the operations are. A span is (cons top bottom).

;; Two lines of text can overlap by a little, and a sum of heights can be off by one: that much is not a cut.
(define slack 0.5)

(define (shaped-lines t)
  (define-values (rtl? lines handle)
    ((drawing-backend-shape (current-drawing-backend)) (shaped-text-runs t) (shaped-text-width t) (shaped-text-direction t) (shaped-text-indent t)
                                                            (shaped-text-justify? t)))
  lines)

;; The list with each paragraph drawn a line at a time, each with its span: #(line top bottom operation).
(define (by-line ops)
  (append-map
   (lambda (op)
     (match op
       [(vector 'text shaped line x y ink)
        (for/list ([ln (in-list (shaped-lines shaped))] [i (in-naturals)] #:when (or (not line) (= i line)))
          (define-values (left baseline)
            (if line (values x y) (values (+ x (layout-line-x ln)) (+ y (layout-line-baseline ln)))))
          (define top (+ (- baseline (layout-line-baseline ln)) (layout-line-top ln)))
          (vector 'line top (+ top (layout-line-height ln)) (vector 'text shaped i left baseline ink)))]
       [(vector 'translate dx dy inner) (list (vector 'translate dx dy (by-line inner)))]
       [(vector 'clip x y w h inner) (list (vector 'clip x y w h (by-line inner)))]
       [(vector 'clip-path path dx dy inner) (list (vector 'clip-path path dx dy (by-line inner)))]
       [(vector 'transform x y degrees sx sy inner) (list (vector 'transform x y degrees sx sy (by-line inner)))]
       [(vector 'opacity alpha x y w h inner) (list (vector 'opacity alpha x y w h (by-line inner)))]
       [(vector 'blend mode x y w h inner) (list (vector 'blend mode x y w h (by-line inner)))]
       [(vector (and kind (or 'part 'letters)) what inner) (list (vector kind what (by-line inner)))]
       [(vector 'mask by x y w h mask inner) (list (vector 'mask by x y w h mask (by-line inner)))]
       [_ (list op)]))
   ops))

;; The span of an operation that is no group of others moved; #f when it draws nothing.
(define (span op)
  (match op
    [(vector 'line top bottom _) (cons top bottom)]
    [(vector 'fill-rect _ _ y _ h) (cons y (+ y h))]
    [(vector 'fill-rounded-rect _ _ y _ h _) (cons y (+ y h))]
    [(vector (or 'stroke-rect 'stroke-rounded-rect) _ width _ y _ h _ ...) (cons (- y (/ width 2)) (+ y h (/ width 2)))]
    [(vector 'stroke-line _ width _ y0 _ y1 _ ...) (cons (- (min y0 y1) (/ width 2)) (+ (max y0 y1) (/ width 2)))]
    [(vector 'fill-path _ outline _ dy)
     (define ys (append-map (match-lambda [(list 'close) '()] [(list _ xys ...) (every-other (cdr xys))]) (path-steps outline)))
     (and (pair? ys) (cons (+ dy (apply min ys)) (+ dy (apply max ys))))]
    [(vector 'stroke-path _ width outline _ dy _ ...)
     (define ys (append-map (match-lambda [(list 'close) '()] [(list _ xys ...) (every-other (cdr xys))]) (path-steps outline)))
     (and (pair? ys) (cons (+ dy (apply min ys) (- (/ width 2))) (+ dy (apply max ys) (/ width 2))))]
    [(vector 'clip-path outline _ dy inner)
     (define ys (append-map (match-lambda [(list 'close) '()] [(list _ xys ...) (every-other (cdr xys))]) (path-steps outline)))
     (and (pair? ys) (cons (+ dy (apply min ys)) (+ dy (apply max ys))))]
    [(vector 'image img _ y part size)
     (define-values (_w h) (picture-size img))
     (cons y (+ y (cond [size (cdr size)] [part (cadddr part)] [else h])))]
    [(vector 'image-scaled _ _ y _ h) (cons y (+ y h))]
    [(vector 'shadow _ _ y _ h _) (cons y (+ y h))]
    [(vector 'glass _ y _ h _ ...) (cons y (+ y h))]
    [(vector 'clip _ y _ h _) (cons y (+ y h))]
    [(vector (or 'opacity 'blend) _ _ y _ h _) (cons y (+ y h))]
    [(vector 'mask _ _ y _ h _ _) (cons y (+ y h))]
    [(vector 'layer _ _ _ _ _ y _ h _) (cons y (+ y h))]
    [(vector 'link _ y _ h _) (cons y (+ y h))]
    [(vector 'corners _ _ _ _ a b c d _) (define ys (map cdr (list a b c d))) (cons (apply min ys) (apply max ys))]
    [(vector 'points _ size _ places) (tall places (/ size 2))]
    [(vector 'triangles places _ _) (tall places 0)]
    [(vector 'smoothing _) #f]))
;; from the highest to the lowest of places, x and y in turn, and as far again on both sides; #f for none
(define (tall places far)
  (for/fold ([s #f]) ([y (in-flvector places 1 #f 2)])
    (if s (cons (min (car s) (- y far)) (max (cdr s) (+ y far))) (cons (- y far) (+ y far)))))
(define (every-other l) (if (null? l) '() (cons (car l) (if (null? (cdr l)) '() (every-other (cddr l))))))

;; The spans no page should end in, dy further down: of lines, pictures and layers up to a page high, and of shapes up to a
;; quarter of one, since a taller shape is the ground of other things.
(define (unbroken ops dy page)
  (append-map
   (lambda (op)
     (define (whole most)
       (match (span op)
         [(cons top bottom) #:when (<= (- bottom top) most) (list (cons (+ top dy) (+ bottom dy)))]
         [_ '()]))
     (match op
       [(vector 'translate _ by inner) (unbroken inner (+ dy by) page)]
       [(vector (or 'opacity 'blend 'mask 'part 'letters) _ ... inner) (unbroken inner dy page)]
       [(vector 'clip-path _ _ dy0 inner) (unbroken inner (+ dy dy0) page)]
       [(vector 'transform _ _ _ _ _ inner) (unbroken inner dy page)]
       [(vector 'clip _ y _ h inner)
        (for*/list ([s (in-list (unbroken inner dy page))]
                    [top (in-value (max (car s) (+ y dy)))] [bottom (in-value (min (cdr s) (+ y dy h)))] #:when (< top bottom))
          (cons top bottom))]
       [(vector (or 'line 'image 'image-scaled 'layer 'corners) _ ...) (whole page)]
       [(vector (or 'shadow 'glass 'smoothing 'link) _ ...) '()]
       [_ (whole (/ page 4))]))
   ops))

;; Where each page starts and ends, for a drawing `high` high.
(define (page-spans kept high page [breaks '()])
  (let loop ([from 0] [kept kept])
    (define full (+ from page))
    (define to0 (if (<= high (+ full slack)) high (page-end kept from full)))
    (define to (for/fold ([at to0]) ([y (in-list breaks)] #:when (and (> y (+ from slack)) (< y (- to0 slack))))
                 (min at y)))
    (cond [(<= high (+ to slack)) (list (cons from (if (< to high) to full)))]
          [else (cons (cons from to) (loop to (filter (lambda (s) (> (cdr s) to)) kept)))])))
;; The lowest place down to full that cuts none of the kept spans. Moving up out of one may be into another.
(define (page-end kept from full)
  (let up ([at full])
    (define clear
      (for/fold ([top at]) ([s (in-list kept)] #:when (and (> (- at (car s)) slack) (> (- (cdr s) at) slack))) (min top (car s))))
    (cond [(= clear at) at]
          [(<= clear (+ from slack)) full]   ; nothing fits: what is there is higher than a page, or fills it
          [else (up clear)])))

;; What of ops shows from `from` to `to`, as operations gfx.rkt knows. The page's clip cuts what reaches past them; what is
;; wholly outside is left out, so that a PDF does not hold it, for its text could be found and copied.
(define (slice ops from to)
  (define (shows? s)
    (and s
         (let ([high (- (cdr s) (car s))] [shown (- (min (cdr s) to) (max (car s) from))])
           (if (zero? high) (and (<= from (car s)) (< (car s) to)) (> shown (min slack (/ high 2)))))))
  (define (group inner from to make)
    (define shown (slice inner from to))
    (and (pair? shown) (make shown)))
  (define shown
    (filter-map
     (lambda (op)
       (match op
         [(vector 'smoothing _) op]
         [(vector 'translate dx dy inner) (group inner (- from dy) (- to dy) (lambda (l) (vector 'translate dx dy l)))]
         [(vector 'transform x y degrees sx sy inner) (group inner from to (lambda (l) (vector 'transform x y degrees sx sy l)))]
         [(vector 'part _ '()) op]     ; that a part is read before others
         [(vector (and kind (or 'part 'letters)) what inner) (group inner from to (lambda (l) (vector kind what l)))]
         [(vector 'clip-path path dx dy inner) (group inner (- from dy) (- to dy) (lambda (l) (vector 'clip-path path dx dy l)))]
         [_ #:when (not (shows? (span op))) #f]
         [(vector 'clip x y w h inner) (group inner from to (lambda (l) (vector 'clip x y w h l)))]
         [(vector 'opacity alpha x y w h inner) (group inner from to (lambda (l) (vector 'opacity alpha x y w h l)))]
         [(vector 'blend mode x y w h inner) (group inner from to (lambda (l) (vector 'blend mode x y w h l)))]
         [(vector 'mask by x y w h mask inner) (group inner from to (lambda (l) (vector 'mask by x y w h mask l)))]
         [(vector 'line _ _ text) text]
         [_ op]))
     ops))
  (if (andmap (lambda (op) (eq? (vector-ref op 0) 'smoothing)) shown) '() shown))
;; A dialog in which a person chooses the paper and the margins, in points. on-choose is given the paper and the margin.
(define papers '(default a5 a4 a3 letter legal))
(define (paper-title p) (string-titlecase (symbol->string p)))
(define (page-setup-dialog #:open? [open? #f] #:on-dismiss [on-dismiss #f]
                           #:paper [paper 'default] #:margins [margin 54]
                           #:on-choose [on-choose #f])
  (define start (if (member paper papers) paper (car papers)))
  (define chosen (if (signal? paper) paper (signal start)))
  (define margins (if (signal? margin) margin (signal (if (number? margin) margin 54))))
  (define (dismiss!) (when on-dismiss (on-dismiss)))
  (dialog #:title (word 'page-setup) #:open? open? #:on-dismiss dismiss!
          #:default (action 'choose (word 'ok)
                            #:run (lambda ()
                                    (when on-choose
                                      (on-choose (if (signal? paper) start (signal-ref chosen))
                                                 (signal-ref margins)))
                                    (dismiss!)))
          (column #:gap 12
                  (row #:gap 8 #:align 'center
                       (text (word 'paper))
                       (choice papers #:label paper-title #:name (word 'paper) #:selected (if (signal? paper) start chosen)
                               #:on-change (lambda (p) (unless (signal? paper) (signal-set! chosen p)))))
                  (row #:gap 8 #:align 'center
                       (text (word 'margins))
                       (number-field margins #:name (word 'margins) #:min 0 #:max 200 #:on-change (lambda (n) (unless (signal? margin) (signal-set! margins n))))))))

