#lang racket/base
;; diagram (layer 4; primitive; docs/DESIGN.md section 11, "Diagrams"; rally #642): a program's things as parts, and lines between
;; those that are joined. It finds places for them; a person chooses a part, opens its menu and moves it.
;;
;;   (diagram #:source (diagram-source things joined #:label name-of #:key id-of) #:flow 'down #:lines 'curved
;;            #:selected key #:on-select (lambda (thing) ...) #:on-activate (lambda (thing) ...)
;;            #:places (hash) #:on-move (lambda (places) ...) #:movable? #t #:zoom 1 #:on-zoom (lambda (zoom) ...) #:empty "Nothing yet")
;;       places   where parts are that were moved: a hash from a key to (cons x y), the part's middle, in the diagram's units; the
;;                others stand where the layout puts them. on-move gets the whole hash with the one that moved.
;;       zoom     a number, or 'fit: as large as shows all of it, and never larger than its own size
;;   (diagram-select! el key) -> whether there is such a part; it is brought into view   (diagram-part-rect el key) -> rect or #f
;;
;; Arrow keys choose the nearest part that way, Home and End the first and the last, letters one by its label; Return activates; Shift
;; with an arrow moves the chosen part. The shortcut key with + - 0 zooms. The wheel and a drag of the ground scroll, and a part that is
;; dragged past an edge scrolls on. Escape puts a part that is being dragged back.
;;
;; Element style parts: 'part (a part's ground, border, text, radius), 'hover and 'selected (its border then), 'detail (its second line),
;; 'line (the border is its ink, the foreground its label's), 'scroll-bar.
(require "../base/contract.rkt" racket/list racket/math racket/string "../base/geom.rkt" "../base/words.rkt" "../base/parallel-work.rkt" "../drawing/gfx.rkt" "../drawing/theme.rkt"
         "../tree/element.rkt" "../tree/signal.rkt" "../tree/semantics.rkt" "../tree/row-texts.rkt" "../mechanisms/layout.rkt" "../mechanisms/input.rkt" "../mechanisms/style.rkt"
         (only-in "../mechanisms/accessibility.rkt" vnode) "../mechanisms/diagram-source.rkt" "../mechanisms/diagram-layout.rkt"
         "../runtime/behavior.rkt" "../runtime/element-services.rkt" "../paint-kit/base.rkt" "../paint-kit/scroll-bar.rkt" "diagram/drawing.rkt" "diagram/style-names.rkt")
(define places/c (and/c hash? immutable? (hash/c any/c (cons/c rational? rational?) #:flat? #t)))
(define least-zoom 1/5)
(define most-zoom 4)
(define least-read 3/10)   ; under this no text can be read, and none is drawn
(define zoom/c (or/c 'fit (real-in least-zoom most-zoom)))
(provide diagram diagram-type diagram-style-names diagram? places/c zoom/c
         (contract-out
          [diagram-select! (-> diagram? any/c boolean?)]
          [diagram-part-rect (-> diagram? any/c (or/c #f rect?))]))

;; ---- what it keeps -----------------------------------------------------------------------------------------
;; made from the source, and made again when it, the look or the flow changes:
;;   from (list source flow font detail-font), graph, boxes (vector), found (vector of places), bends, and joins: the lines at each part,
;;   a vector of lists of their indices; around: for each line the box of its bends, or #f, and last that of all of them; all: the extent, once asked for
;; read: (cons from graph), of the source there is now, which is another while the places for it are being found; finding: that, or #f;
;; reveal: the key of a part that is to be shown once there is a place for it; watched?: whether leaving the window stops the finding
;; made from those and the places given:
;;   placed-from (cons places from), spots (vector of rects), routes (vector, #f where not made yet)
;; hover: the index under the pointer; zoomed: the zoom that was last laid out; anchor: (list view-x view-y x y), a point of the diagram to be
;; kept under a point of the view while the zoom changes; hold: a dragging or a panning, or #f
(struct state (from graph boxes found bends around all joins placed-from spots routes hover zoomed anchor hold read finding reveal watched?) #:mutable #:authentic)
(struct dragging (index grip-x grip-y zoom moved? at) #:mutable)       ; grip: from the part's corner to the pointer; at: the pointer in the view
(struct panning (x y from) #:mutable)                                  ; where the pointer was, and the offset then
(define (state-of el) (hash-ref! (element-data el) 'diagram (lambda () (state #f (graph (vector) (vector) (hash)) (vector) (vector) (vector) (vector #f) #f (vector) #f #f #f #f #f #f #f #f #f #f #f))))

(define margin 24)        ; around all of it, in its own units
(define key-step 10)

;; The graph that is shown. That of a small source is made here. For a large one the window goes on meanwhile and shows the graph before it,
;; or nothing at first: its texts are measured a few at a time, and its places are found on another core (rally #665).
(define (graph-now el)
  (define st (state-of el))
  (define font (look-ref (element-look el) 'font))
  (define small (look-ref (element-look el 'detail) 'font font))
  (define from (list (property el 'source) (property el 'flow) font small))
  (unless (equal? from (state-from st))
    (unless (and (state-read st) (equal? from (car (state-read st))))
      (set-state-read! st (cons from (source-graph (property el 'source)))))
    (define g (cdr (state-read st)))
    (cond
      ;; what is printed has no later
      [(or (small? g) (not (element-may-move? el)))
       (stop-finding! st)
       (define m (measuring from g))
       (measure-until! m +inf.0)
       (define-values (found bends around) (find-places m))
       (show-graph! st m found bends around)]
      ;; one that is under way is shown before a newer one is begun, or a source that changes all the time would never be seen
      [(not (state-finding st)) (begin-finding! el from g)]))
  (state-graph st))
(define (small? g) (<= (+ (vector-length (graph-parts g)) (vector-length (graph-links g))) 500))
(define (flow-shown el) (let ([from (state-from (state-of el))]) (if from (second from) (property el 'flow))))

;; A graph whose texts are being measured. at: how many of its parts and then of its lines are done; label-w, label-h: the room of the lines' labels
(struct measured (from graph boxes at label-w label-h) #:mutable #:authentic)
(define (measuring from g) (measured from g (make-vector (vector-length (graph-parts g)) #f) 0 0 0))
;; -> whether all of it is done
(define (measure-until! m end)
  (define g (measured-graph m))
  (define-values (font small) (values (third (measured-from m)) (fourth (measured-from m))))
  (define n (vector-length (graph-parts g))) (define all (+ n (vector-length (graph-links g))))
  (let loop ([i (measured-at m)])
    (cond
      [(= i all) (set-measured-at! m i) #t]
      [(> (current-inexact-milliseconds) end) (set-measured-at! m i) #f]
      [(< i n) (vector-set! (measured-boxes m) i (make-box (vector-ref (graph-parts g) i) font small)) (loop (add1 i))]
      [else
       (define-values (w h) (label-size (vector-ref (graph-links g) (- i n)) small))
       (set-measured-label-w! m (max w (measured-label-w m))) (set-measured-label-h! m (max h (measured-label-h m)))
       (loop (add1 i))])))
;; -> places, bends and the boxes around those. Touches nothing that a window's thread changes
(define (find-places m)
  (define g (measured-graph m)) (define flow (second (measured-from m)))
  (define-values (found bends)
   (lay-out-graph (for/vector #:length (vector-length (measured-boxes m)) ([b (in-vector (measured-boxes m))]) (cons (box-w b) (box-h b)))
                 (for/vector #:length (vector-length (graph-links g)) ([l (in-vector (graph-links g))]) (cons (link-from l) (link-to l)))
                 #:flow flow #:layer-gap (max 52 (+ 40 (if (memq flow '(down up)) (measured-label-h m) (measured-label-w m))))))
  (define boxes (for/list ([points (in-vector bends)]) (and (pair? points) (box-around points))))
  (define corners (append* (for/list ([b (in-list boxes)] #:when b) (list (cons (rect-x b) (rect-y b)) (cons (rect-right b) (rect-bottom b))))))
  (values found bends (list->vector (append boxes (list (and (pair? corners) (box-around corners)))))))
(define (box-around points)
  (define-values (x y r b)
    (for/fold ([x +inf.0] [y +inf.0] [r -inf.0] [b -inf.0]) ([p (in-list points)])
      (values (min x (car p)) (min y (cdr p)) (max r (car p)) (max b (cdr p)))))
  (rect x y (- r x) (- b y)))
(define (show-graph! st m found bends around)
  (define g (measured-graph m))
  (define joins (make-vector (vector-length (graph-parts g)) '()))
  (for ([k (in-range (sub1 (vector-length (graph-links g))) -1 -1)])
    (define l (vector-ref (graph-links g) k))
    (define (at! i) (vector-set! joins i (cons k (vector-ref joins i))))
    (at! (link-from l))
    (unless (= (link-from l) (link-to l)) (at! (link-to l))))
  (set-state-graph! st g) (set-state-boxes! st (measured-boxes m)) (set-state-found! st found) (set-state-bends! st bends) (set-state-around! st around) (set-state-joins! st joins)
  (set-state-placed-from! st #f)
  (set-state-hover! st #f)
  (when (dragging? (state-hold st)) (set-state-hold! st #f))
  (set-state-from! st (measured-from m)))

(struct finding (told [stop! #:mutable]))    ; told: the signal that each step posts to, so that the window has its turn between two
(define slice 8)                             ; ms
(define (stop-finding! st)
  (define f (state-finding st))
  (when f
    (set-state-finding! st #f)
    ((finding-stop! f))))
(define (begin-finding! el from g)
  (define st (state-of el))
  (define m (measuring from g))
  (define told (signal #f #:equal? eq?))
  (define (go-on!) (signal-post! told (vector 'measure)))
  (define unobserve
    (signal-observe! told
      (lambda (v)
        (cond
          [(not (eq? f (state-finding st))) (void)]
          [(exn? v) (stop-finding! st) (raise v)]
          [(list? v)
           (stop-finding! st)
           (apply show-graph! st m v)
           (define wanted (state-reveal st))
           (set-state-reveal! st #f)
           (define i (and wanted (hash-ref (graph-index g) wanted #f)))
           (when i (reveal! el i))
           (invalidate! el '(measure paint accessibility))]
          [(measure-until! m (+ (current-inexact-milliseconds) slice))
           (define stop-work!
             (start-parallel-work
              (lambda () (signal-post! told (with-handlers ([exn:fail? values]) (call-with-values (lambda () (find-places m)) list))))))
           (set-finding-stop!! f (lambda () (unobserve) (stop-work!)))]
          [else (go-on!)]))))
  (define f (finding told unobserve))
  (set-state-finding! st f)
  (go-on!)
  (unless (state-watched? st)
    (set-state-watched?! st #t)
    (while-attached! el (lambda ()
                          (unless (state-finding st) (invalidate! el '(measure paint accessibility)))
                          (lambda () (stop-finding! st))))))
(define (placed-now el)
  (define g (graph-now el))
  (define st (state-of el))
  (define places (property el 'places))
  (define from (list places (property el 'lines)))
  (unless (equal? from (state-placed-from st))
    (define boxes (state-boxes st))
    (define drag (and (dragging? (state-hold st)) (state-hold st)))
    (define spots
      (for/vector #:length (vector-length boxes) ([b (in-vector boxes)] [p (in-vector (graph-parts g))] [f (in-vector (state-found st))] [i (in-naturals)])
        (define at (hash-ref places (part-key p) #f))
        (cond [(and drag (dragging-moved? drag) (= i (dragging-index drag))) (vector-ref (state-spots st) i)]   ; under the pointer for now
              [at (rect (- (car at) (/ (box-w b) 2)) (- (cdr at) (/ (box-h b) 2)) (box-w b) (box-h b))]
              [else (rect (car f) (cdr f) (box-w b) (box-h b))])))
    (set-state-spots! st spots) (set-state-all! st #f)
    (set-state-routes! st (make-vector (vector-length (graph-links g)) #f))
    (set-state-placed-from! st from))
  g)
(define (spots-now el) (placed-now el) (state-spots (state-of el)))
;; after placed-now
(define (route-now el k)
  (define st (state-of el))
  (define g (state-graph st))
  (or (vector-ref (state-routes st) k)
      (let ()
        (define l (vector-ref (graph-links g) k))
        (define-values (a b) (values (link-from l) (link-to l)))
        (define spots (state-spots st))
        (define (where i) (vector-ref spots i))
        (define (shape i) (part-shape (vector-ref (graph-parts g) i)))
        (define (as-found? i) (let ([f (vector-ref (state-found st) i)]) (and (= (car f) (rect-x (where i))) (= (cdr f) (rect-y (where i))))))
        (define r
          (if (= a b)
              (loop-route (where a))
              (route-between (where a) (shape a) (where b) (shape b)
                             (if (and (as-found? a) (as-found? b)) (vector-ref (state-bends st) k) '())
                             (flow-shown el) (property el 'lines) (beside st k a b))))
        (vector-set! (state-routes st) k r)
        r)))
;; What line k can't be drawn outside of, known without making its route
(define (around-line st k)
  (define l (vector-ref (graph-links (state-graph st)) k))
  (define ends (rect-union (vector-ref (state-spots st) (link-from l)) (vector-ref (state-spots st) (link-to l))))
  (define bends (vector-ref (state-around st) k))
  (define all (if bends (rect-union ends bends) ends))
  (rect (- (rect-x all) 32) (- (rect-y all) 32) (+ (rect-w all) 64) (+ (rect-h all) 64)))
;; Lines between the same two parts stand beside each other: 0 for one alone
(define (beside st k a b)
  (define-values (at-a at-b) (values (vector-ref (state-joins st) a) (vector-ref (state-joins st) b)))
  (define same (let loop ([x at-a] [y at-b]) (cond [(null? x) (filter (lambda (k) (memv k at-b)) at-a)] [(null? y) (filter (lambda (k) (memv k at-a)) at-b)] [else (loop (cdr x) (cdr y))])))
  (* 14 (- (index-of same k) (/ (sub1 (length same)) 2))))

;; ---- where it is seen --------------------------------------------------------------------------------------
;; All of it with the margin, in its own units
(define (extent el)
  (define spots (spots-now el))
  (define st (state-of el))
  (or (state-all st)
      (let ([all (extent-of spots (vector-ref (state-around st) (sub1 (vector-length (state-around st)))))]) (set-state-all! st all) all)))
(define (extent-of spots of-bends)
  (define-values (x y r b)
    (for/fold ([x +inf.0] [y +inf.0] [r -inf.0] [b -inf.0]) ([s (in-sequences (in-vector spots) (if of-bends (list of-bends) '()))])
      (values (min x (rect-x s)) (min y (rect-y s)) (max r (rect-right s)) (max b (rect-bottom s)))))
  (if (zero? (vector-length spots))
      (rect 0 0 (* 2 margin) (* 2 margin))
      (rect (- x margin) (- y margin) (+ (- r x) (* 2 margin)) (+ (- b y) (* 2 margin)))))
(define (fit-in all w h) (max 1/100 (min 1 (/ w (rect-w all)) (/ h (rect-h all)))))
(define (view-size el) (let ([b (element-bounds el)]) (values (max 1 (rect-w b)) (max 1 (rect-h b)))))
(define (zoom-now el)
  (define hold (state-hold (state-of el)))
  (define zoom (property el 'zoom))
  (cond [(and (dragging? hold) (eq? zoom 'fit)) (dragging-zoom hold)]
        [(eq? zoom 'fit) (let-values ([(w h) (view-size el)]) (fit-in (extent el) w h))]
        [else zoom]))
;; The point of the diagram at the view's top left corner. What the person scrolled to is kept; it starts at the first part's end of it.
(define (offset el)
  (define all (extent el))
  (define-values (w h) (view-size el))
  (define z (zoom-now el))
  (define kept (if (eq? (property el 'zoom) 'fit) #f (element-datum el 'seen #f)))
  (define-values (vw vh) (values (/ w z) (/ h z)))
  (define flow (flow-shown el))
  (define (middle lo len view) (+ lo (/ (- len view) 2)))
  (define-values (x0 y0)
    (cond [kept (values (car kept) (cdr kept))]
          [else (values (cond [(<= (rect-w all) vw) (middle (rect-x all) (rect-w all) vw)] [(eq? flow 'left) +inf.0] [(eq? flow 'right) -inf.0]
                              [else (middle (rect-x all) (rect-w all) vw)])
                        (cond [(<= (rect-h all) vh) (middle (rect-y all) (rect-h all) vh)] [(eq? flow 'up) +inf.0] [(eq? flow 'down) -inf.0]
                              [else (middle (rect-y all) (rect-h all) vh)]))]))
  (define (within at lo len view) (let ([a (min lo (- (+ lo len) view))] [b (max lo (- (+ lo len) view))]) (max a (min b at))))
  (if (dragging? (state-hold (state-of el)))
      (values x0 y0)                                                   ; the ground stays while a part is on its way past its edge
      (values (within x0 (rect-x all) (rect-w all) vw) (within y0 (rect-y all) (rect-h all) vh))))
(define (keep-offset! el x y) (hash-set! (element-data el) 'seen (cons x y)))
;; -> whether it moved
(define (scroll-to! el x y)
  (define-values (x0 y0) (offset el))
  (keep-offset! el x y)
  (define-values (x1 y1) (offset el))
  (keep-offset! el x1 y1)
  (define moved? (not (and (= x0 x1) (= y0 y1))))
  (when moved? (invalidate! el '(paint accessibility)))
  moved?)
(define (->diagram el vx vy) (let-values ([(x y) (offset el)] [(z) (zoom-now el)]) (values (+ x (/ vx z)) (+ y (/ vy z)))))
(define (->view el r)
  (define-values (x y) (offset el))
  (define z (zoom-now el))
  (rect (* z (- (rect-x r) x)) (* z (- (rect-y r) y)) (* z (rect-w r)) (* z (rect-h r))))
(define (reveal! el i)
  (define r (vector-ref (spots-now el) i))
  (define-values (x y) (offset el))
  (define-values (w h) (view-size el))
  (define z (zoom-now el))
  (define (toward at lo hi len) (cond [(< (- lo 12) at) (- lo 12)] [(> (+ hi 12) (+ at len)) (- (+ hi 12) len)] [else at]))
  (scroll-to! el (toward x (rect-x r) (rect-right r) (/ w z)) (toward y (rect-y r) (rect-bottom r) (/ h z))))

(define (part-at el vx vy)
  (define-values (x y) (->diagram el vx vy))
  (define spots (spots-now el))
  (for/last ([s (in-vector spots)] [i (in-naturals)] #:when (rect-contains? s x y)) i))

;; ---- choosing, moving, zooming -----------------------------------------------------------------------------
(define (thing-of el i) (part-thing (vector-ref (graph-parts (placed-now el)) i)))
(define (chosen el) (let ([k (property el 'selected)]) (and k (hash-ref (graph-index (placed-now el)) k #f))))
(define (choose! el i)
  (reveal! el i)
  (choose-part! el (vector-ref (graph-parts (placed-now el)) i)))
(define (choose-part! el p)
  (unless (equal? (part-key p) (property el 'selected))
    (set-uncontrolled! el 'selected (part-key p))
    (invalidate! el '(paint accessibility))
    (run-callback! el 'on-select (part-thing p))))
(define (diagram-select! el key)
  (define shown (placed-now el))
  (define st (state-of el))
  ;; what the source has now, where its places are still being found
  (define g (if (state-finding st) (cdr (state-read st)) shown))
  (define i (hash-ref (graph-index g) key #f))
  (define now (hash-ref (graph-index shown) key #f))
  (when (and i (state-finding st)) (set-state-reveal! st key))
  (when (and i now) (reveal! el now))
  (and i (begin (choose-part! el (vector-ref (graph-parts g) i)) #t)))
(define (diagram-part-rect el key)
  (define i (hash-ref (graph-index (placed-now el)) key #f))
  (and i (->view el (vector-ref (spots-now el) i))))

(define (drop-routes! el i)
  (define st (state-of el))
  (for ([k (in-list (vector-ref (state-joins st) i))]) (vector-set! (state-routes st) k #f)))
(define (put-at! el i x y)
  (define st (state-of el))
  (define s (vector-ref (spots-now el) i))
  (vector-set! (state-spots st) i (rect x y (rect-w s) (rect-h s)))
  (set-state-all! st #f)
  (drop-routes! el i)
  (invalidate! el '(paint accessibility)))
;; The part is moved, and the program is told
;; To half units: the middle of a part of an odd height is at one, and a part stays on the line that it was moved along
(define (halves v) (/ (exact-round (* 2 v)) 2))
(define (moved! el i x y)
  (define s (vector-ref (spots-now el) i))
  (define places (hash-set (property el 'places) (part-key (vector-ref (graph-parts (state-graph (state-of el))) i))
                           (cons (halves (+ x (/ (rect-w s) 2))) (halves (+ y (/ (rect-h s) 2))))))
  (set-state-placed-from! (state-of el) #f)                            ; what it shows now is what #:places says
  (set-uncontrolled! el 'places places)
  (invalidate! el (if (eq? (property el 'zoom) 'fit) '(measure paint accessibility) '(paint accessibility)))
  (run-callback! el 'on-move places))
(define (let-go! el)
  (set-state-hold! (state-of el) #f)
  (set-state-placed-from! (state-of el) #f)
  (element-wake! el 0 #f)
  (invalidate! el '(paint accessibility)))

(define (zoom-by! el by [vx #f] [vy #f])
  (define-values (w h) (view-size el))
  (define z (zoom-now el))
  (zoom-to! el (max least-zoom (min most-zoom (* z by))) (or vx (/ w 2)) (or vy (/ h 2))))
(define (zoom-to! el to vx vy)
  (unless (eqv? to (property el 'zoom))
    (define-values (x y) (->diagram el vx vy))
    (set-state-anchor! (state-of el) (list vx vy x y))
    (set-uncontrolled! el 'zoom to)
    (invalidate! el '(measure paint accessibility))
    (run-callback! el 'on-zoom to)))

;; ---- layout ------------------------------------------------------------------------------------------------
(define (natural el) (let ([all (extent el)] [zoom (property el 'zoom)]) (let ([z (if (eq? zoom 'fit) 1 zoom)]) (size (ceiling (* z (rect-w all))) (ceiling (* z (rect-h all)))))))
(define (layout el c)
  (define all (extent el))
  (define st (state-of el))
  (define s
    (cond [(eq? (property el 'zoom) 'fit)
           (define z (fit-in all (constraints-max-w c) (constraints-max-h c)))
           (constraints-clamp c (size (ceiling (* z (rect-w all))) (ceiling (* z (rect-h all)))))]
          [else (constraints-clamp c (natural el))]))
  ;; what was in the middle of the view, or under the pointer, stays there while the zoom changes
  (define zoom (property el 'zoom))
  (define was (state-zoomed st))
  (when (and was (not (eqv? was zoom)) (real? zoom))
    (define-values (w h) (values (size-w s) (size-h s)))
    (define anchor
      (or (state-anchor st)
          (let ([kept (element-datum el 'seen #f)])
            (and kept (real? was) (list (/ w 2) (/ h 2) (+ (car kept) (/ w 2 was)) (+ (cdr kept) (/ h 2 was)))))))
    (when anchor (keep-offset! el (- (third anchor) (/ (first anchor) zoom)) (- (fourth anchor) (/ (second anchor) zoom)))))
  (set-state-anchor! st #f)
  (set-state-zoomed! st zoom)
  s)

;; ---- painting ----------------------------------------------------------------------------------------------
(define (paint el g w h)
  (define look (element-look el))
  (draw-look! g 0 0 w h look (fill-ground (look-ref look 'radius)))
  (define graph (placed-now el))
  (define spots (spots-now el))
  (cond
    [(zero? (vector-length spots))
     (when (and (property el 'empty) (not (state-finding (state-of el)))) (draw-text-in! g (property el 'empty) 8 0 (- w 16) h look #:center? #t))]
    [else
     (define-values (x y) (offset el))
     (define z (zoom-now el))
     (define seen (rect x y (/ w z) (/ h z)))
     (define (in-sight? r) (not (rect-empty? (rect-intersect seen r))))
     (define on (chosen el))
     (define st (state-of el))
     (define held (let ([d (state-hold st)]) (and (dragging? d) (dragging-moved? d) (dragging-index d))))
     (define looks (make-hasheq))
     ;; a theme may have no rule for a part: then its text and its edge are in the diagram's own ink
     (define (look-of part)
       (hash-ref! looks part
                  (lambda ()
                    (define own (element-look el part))
                    (define ink (look-ref look 'foreground))
                    (for/fold ([l own]) ([k (in-list '(foreground border))]) (if (look-ref l k) l (hash-set l k ink))))))
     (define line (look-of 'line)) (define marked (look-of 'selected))
     (define small (look-ref (look-of 'detail) 'font (look-ref look 'font)))
     (define links (graph-links graph))
     (define text? (>= z least-read))
     (define shown (for*/list ([k (in-range (vector-length links))] #:when (in-sight? (around-line st k)) [r (in-value (route-now el k))] #:when (in-sight? (route-bounds r))) (cons k r)))
     (define (of-chosen? l) (and on (or (= on (link-from l)) (= on (link-to l)))))
     (call-with-clip g 0 0 w h
       (lambda ()
         (call-with-translation g (- (* z x)) (- (* z y)) (lambda () (call-with-transform g 0 0 #:scale z
           (lambda ()
             ;; the chosen part's lines over the others
             (for* ([chosen? (in-list '(#f #t))] [s (in-list shown)])
               (define l (vector-ref links (car s)))
               (when (eq? chosen? (and (of-chosen? l) #t))
                 (draw-route! g (cdr s) l (look-ref (if chosen? marked line) 'border) (if chosen? 2 1))))
             (for ([s (in-list shown)])
               (define l (vector-ref links (car s)))
               (when (and text? (link-label l)) (draw-route-label! g (cdr s) l small (look-ref line 'foreground) (look-ref look 'background))))
             (define (part! i)
               (define s (vector-ref spots i))
               (when (in-sight? s) (draw-part-box! g (vector-ref (state-boxes st) i) (rect-x s) (rect-y s) look-of (eqv? i on) (eqv? i (state-hover st)) #:text? text?)))
             (for ([i (in-range (vector-length spots))] #:unless (eqv? i held)) (part! i))
             (when held (part! held))))))))
     (define ink (or (look-ref (element-look el 'scroll-bar) 'background) (look-ref look 'foreground)))
     (define down ((scroll-bar-place (bar-down el)))) (define across ((scroll-bar-place (bar-across el))))
     (when down (draw-scroll-thumb! g el (- w 9) (+ (car down) scroll-thumb-inset) 4 (- (cdr down) (* 2 scroll-thumb-inset)) ink))
     (when across (draw-scroll-thumb! g el (+ (car across) scroll-thumb-inset) (- h 9) (- (cdr across) (* 2 scroll-thumb-inset)) 4 ink))])
  (when (focused? el) (draw-ring! g el 0 0 w h)))

;; ---- the bars ----------------------------------------------------------------------------------------------
(define (bar el axis)
  (define down? (eq? axis 'vertical))
  (define (now)                                                        ; -> the view and all of it in its units, and how far along
    (define all (extent el)) (define z (zoom-now el))
    (define-values (w h) (view-size el)) (define-values (x y) (offset el))
    (if down? (values (/ h z) (rect-h all) (- y (rect-y all)) (rect-y all)) (values (/ w z) (rect-w all) (- x (rect-x all)) (rect-x all))))
  (define (track) (let-values ([(w h) (view-size el)]) (if down? h w)))
  (define (go! along) (let-values ([(x y) (offset el)]) (if down? (scroll-to! el x along) (scroll-to! el along y))))
  (scroll-bar axis track
              (lambda ()
                (define-values (view total at _lo) (now))
                (and (> total (+ view 1/2))
                     (scroll-thumb (track) view total (or (scroll-bar-dragged el axis) (/ at (- total view))))))
              (lambda (f) (define-values (view total _at lo) (now)) (go! (+ lo (* f (- total view)))))
              (lambda (way) (define-values (view _total at lo) (now)) (go! (+ lo at (* way 9/10 view))))))
(define (bar-down el) (bar el 'vertical))
(define (bar-across el) (bar el 'horizontal))
(define (scrolls el)
  (define all (extent el)) (define z (zoom-now el))
  (define-values (w h) (view-size el)) (define-values (x y) (offset el))
  (bars-scrolling (rect 0 0 w h) (lambda (dx dy) (let-values ([(x y) (offset el)]) (scroll-to! el (+ x (/ dx z)) (+ y (/ dy z)))))
                  #:down (bar-down el) #:y (* z (- y (rect-y all))) #:y-max (- (* z (rect-h all)) h)
                  #:across (bar-across el) #:x (* z (- x (rect-x all))) #:x-max (- (* z (rect-w all)) w)))
(define (bar-under el x y)
  (define-values (w h) (view-size el))
  (define-values (down across) (values (bar-down el) (bar-across el)))
  (cond [(and (>= x (- w scroll-bar-reach)) ((scroll-bar-place down))) (cons down y)]
        [(and (>= y (- h scroll-bar-reach)) ((scroll-bar-place across))) (cons across x)]
        [else #f]))

;; ---- events ------------------------------------------------------------------------------------------------
(define start-after 4)     ; how far the pointer goes before a part goes with it

(define (light! el i)
  (define st (state-of el))
  (unless (eqv? i (state-hover st))
    (set-state-hover! st i)
    (invalidate! el '(paint))))
(define (drag-to! el vx vy)
  (define d (state-hold (state-of el)))
  (define-values (x y) (->diagram el vx vy))
  (set-dragging-at! d (cons vx vy))
  (put-at! el (dragging-index d) (- x (dragging-grip-x d)) (- y (dragging-grip-y d)))
  (define-values (w h) (view-size el))
  (define (over at len) (cond [(< at 0) at] [(> at len) (- at len)] [else 0]))
  ;; past an edge it goes on for as long as the pointer is there
  (unless (and (zero? (over vx w)) (zero? (over vy h)))
    (element-wake! el 30
                   (lambda (_)
                     (when (and (eq? d (state-hold (state-of el))) (equal? (dragging-at d) (cons vx vy)))
                       (define-values (x y) (offset el))
                       (define z (zoom-now el))
                       (define (step by) (/ (max -24 (min 24 (/ by 2))) z))
                       (keep-offset! el (+ x (step (over vx w))) (+ y (step (over vy h))))
                       (drag-to! el vx vy))))))

(define (on-event el e)
  (define st (state-of el))
  (define hold (state-hold st))
  (case (event-type e)
    [(key-down) (on-key el e)]
    [(wheel pinch) (or (zoom-behavior el e (lambda (by) (zoom-by! el by (event-x e) (event-y e))))
                       (and (wheel-event? e) (on-wheel el e)))]
    [(pointer-down)
     (define-values (x y) (values (event-x e) (event-y e)))
     (define i (part-at el x y))
     (define on-bar (and (eq? (pointer-event-button e) 'left) (bar-under el x y)))
     (cond
       [on-bar (scroll-bar-press! el (car on-bar) (cdr on-bar))]
       [i
        (define z (zoom-now el))
        (choose! el i)
        (when (and (eq? (pointer-event-button e) 'left) (property el 'movable?) (not (property el 'drag)))
          (claim-press! el)
          (define-values (dx dy) (->diagram el x y))
          (define s (vector-ref (spots-now el) i))
          (set-state-hold! st (dragging i (- dx (rect-x s)) (- dy (rect-y s)) z #f (cons x y))))]
       [(and (eq? (pointer-event-button e) 'left) (not (property el 'drag)))
        (claim-press! el)
        (set-state-hold! st (panning x y (call-with-values (lambda () (offset el)) cons)))])
     #t]
    [(pointer-move)
     (define-values (x y) (values (event-x e) (event-y e)))
     (cond
       [(not (has-state? el 'pressed)) (when hold (let-go! el)) (light! el (part-at el x y))]
       [(or (scroll-bar-move! el (bar-down el) y) (scroll-bar-move! el (bar-across el) x)) (void)]
       [(dragging? hold)
        (when (and (not (dragging-moved? hold)) (> (max (abs (- x (car (dragging-at hold)))) (abs (- y (cdr (dragging-at hold))))) start-after))
          ;; from now on the ground stays where it is
          (set-state-hold! st #f)
          (let-values ([(ox oy) (offset el)]) (keep-offset! el ox oy))
          (set-state-hold! st hold)
          (set-dragging-moved?! hold #t))
        (when (dragging-moved? hold) (drag-to! el x y))]
       [(panning? hold)
        (define z (zoom-now el))
        (scroll-to! el (- (car (panning-from hold)) (/ (- x (panning-x hold)) z)) (- (cdr (panning-from hold)) (/ (- y (panning-y hold)) z)))])
     #f]
    [(pointer-up)
     (when (scroll-bar-release! el) (invalidate! el '(paint)))
     (when hold
       (define s (and (dragging? hold) (dragging-moved? hold) (vector-ref (state-spots st) (dragging-index hold))))
       (let-go! el)
       (when s (moved! el (dragging-index hold) (rect-x s) (rect-y s))))
     #f]
    [(pointer-leave) (unless hold (light! el #f)) #f]
    [(click)
     (define i (part-at el (event-x e) (event-y e)))
     (when (and i (= (pointer-event-clicks e) 2)) (run-callback! el 'on-activate (thing-of el i)))
     #t]
    [else #f]))

(define (on-wheel el e)
  (define-values (x y) (offset el))
  (define z (zoom-now el))
  (define all (extent el))
  (define-values (w h) (view-size el))
  ;; one that shows all of itself leaves the wheel to what it is in
  (define across? (> (rect-w all) (+ (/ w z) 1/2)))
  (define down? (> (rect-h all) (+ (/ h z) 1/2)))
  (and (or across? down?)
       (begin
         (scroll-to! el (if across? (+ x (/ (* wheel-step (wheel-event-dx e)) z)) x) (if down? (+ y (/ (* wheel-step (wheel-event-dy e)) z)) y))
         (light! el (part-at el (event-x e) (event-y e)))
         #t)))

(define (on-key el e)
  (define k (key-event-key e))
  (define mods (key-event-mods e))
  (define g (placed-now el))
  (define spots (spots-now el))
  (define n (vector-length spots))
  (define on (chosen el))
  (define way (case k [(left) '(-1 . 0)] [(right) '(1 . 0)] [(up) '(0 . -1)] [(down) '(0 . 1)] [else #f]))
  (define hold (state-hold (state-of el)))
  (cond
    [(and (eq? k 'escape) (dragging? hold) (dragging-moved? hold)) (let-go! el) #t]
    [(and (equal? mods (list (shortcut-mod))) (memv k '(#\+ #\= #\- #\0)))
     (if (eqv? k #\0)
         (let-values ([(w h) (view-size el)]) (zoom-to! el 1 (/ w 2) (/ h 2)))
         (zoom-by! el (if (eqv? k #\-) 5/6 6/5)))
     #t]
    [(zero? n) #f]
    [(and way (equal? mods '(shift)))
     (and on (property el 'movable?)
          (let ([s (vector-ref spots on)])
            (moved! el on (+ (rect-x s) (* key-step (car way))) (+ (rect-y s) (* key-step (cdr way))))
            (reveal! el on)
            #t))]
    [(pair? mods) #f]
    [way (choose! el (if on (or (nearest spots on (car way) (cdr way)) on) 0)) #t]
    [(eq? k 'home) (choose! el 0) #t]
    [(eq? k 'end) (choose! el (sub1 n)) #t]
    [(eq? k 'enter) (when on (run-callback! el 'on-activate (thing-of el on))) #t]
    [else (type-ahead-behavior el e #:count n #:current on #:select! (lambda (i) (choose! el i))
                               #:label (lambda (i) (part-label (vector-ref (graph-parts g) i))))]))
;; The part to go to from i: the one least far that way, where a step aside counts for more than a step on
(define (nearest spots i dx dy)
  (define (mid i) (let ([s (vector-ref spots i)]) (values (+ (rect-x s) (/ (rect-w s) 2)) (+ (rect-y s) (/ (rect-h s) 2)))))
  (define-values (x y) (mid i))
  (define-values (found _)
    (for/fold ([found #f] [least +inf.0]) ([j (in-range (vector-length spots))] #:unless (= i j))
      (define-values (x* y*) (mid j))
      (define on (+ (* dx (- x* x)) (* dy (- y* y))))
      (define aside (abs (+ (* dy (- x* x)) (* dx (- y* y)))))
      (define far (+ on (* 5/2 aside)))
      (if (and (> on 1) (< far least)) (values j far) (values found least))))
  found)

;; ---- what is told of it ------------------------------------------------------------------------------------
(define names-most 6)
;; What joins a part, in words: "To Ada (reports to), Ben. From Clara."
(define (joined-words g joins i)
  (define (named which other)
    (define all (for*/list ([k (in-list (vector-ref joins i))] [l (in-value (vector-ref (graph-links g) k))] #:when (= (which l) i))
                  (define name (part-label (vector-ref (graph-parts g) (other l))))
                  (if (link-label l) (format "~a (~a)" name (link-label l)) name)))
    (define shown (if (> (length all) names-most) (take all names-most) all))
    (and (pair? all)
         (string-append (string-join shown ", ") (if (eq? shown all) "" (string-append ", " (word 'and-more (- (length all) names-most)))))))
  (define-values (to from) (values (named link-from link-to) (named link-to link-from)))
  (define said (filter values (list (part-detail (vector-ref (graph-parts g) i)) (and to (word 'leads-to to)) (and from (word 'comes-from from)))))
  (and (pair? said) (string-join said ". ")))

(define (nodes el)
  (define g (placed-now el))
  (define spots (spots-now el))
  (define-values (w h) (view-size el))
  (define-values (x y) (offset el))
  (define z (zoom-now el))
  (define view (rect 0 0 w h))
  (define around (rect (- w) (- h) (* 3 w) (* 3 h)))        ; a view more on each side
  (define on (chosen el))
  (define n (vector-length spots))
  (for*/list ([i (in-range n)]
              [r (in-value (let ([s (vector-ref spots i)]) (rect (* z (- (rect-x s) x)) (* z (- (rect-y s) y)) (* z (rect-w s)) (* z (rect-h s)))))]
              #:unless (and (rect-empty? (rect-intersect around r)) (not (eqv? i on))))
    (define p (vector-ref (graph-parts g) i))
    (vnode (part-key p) 'list-item (part-label p) #:bounds r #:out-of-view? (rect-empty? (rect-intersect view r)) #:presents (part-presents p)
           #:states (if (eqv? i on) '(selected) '()) #:position (add1 i) #:set-size n
           #:description (joined-words g (state-joins (state-of el)) i)
           #:text (lambda () (part-line p))
           #:actions (hasheq 'select (lambda (_) (diagram-select! el (part-key p)))
                             'press (lambda (_) (run-callback! el 'on-activate (part-thing p)))))))
(define (part-line p) (if (part-detail p) (string-append (part-label p) "\t" (part-detail p)) (part-label p)))
(define (texts el which)
  (define g (placed-now el))
  (define parts (graph-parts g))
  (define at (if (eq? which 'chosen) (let ([i (chosen el)]) (if i (vector i) (vector))) #f))
  (define (ref i) (vector-ref parts (if at (vector-ref at i) i)))
  (row-texts (vector-length (or at parts)) (lambda (i) (part-key (ref i))) (lambda (i) (let ([p (ref i)]) (if (part-detail p) (list (part-label p) (part-detail p)) (list (part-label p)))))))

(define (key-of el thing) ((source-key-of (property el 'source)) thing))
(define-element diagram
  #:keeps '(seen)
  #:properties (append look-properties
                  (properties [source (diagram-source '() (lambda (_) '())) #:undescribed measure paint accessibility #:contract diagram-source?]
                         [flow 'down measure paint accessibility #:contract flow/c]
                         [lines 'curved paint #:contract (or/c 'curved 'square)]
                         [selected #f paint accessibility]
                         [places (hash) measure paint accessibility #:contract places/c]
                         [movable? #t #:contract boolean?]
                         [zoom 1 measure paint accessibility #:contract zoom/c]
                         [empty #f paint #:contract (or/c #f string?)]
                         [on-select #f #:event (key-of selected) #:contract (or/c #f (takes/c (-> any/c any)))]
                         [on-activate #f #:event key-of #:contract (or/c #f (takes/c (-> any/c any)))]
                         [on-move #f #:event ((lambda (el places) places) places) #:contract (or/c #f (takes/c (-> hash? any)))]
                         [on-zoom #f #:event ((lambda (el zoom) zoom) zoom) #:contract (or/c #f (takes/c (-> real? any)))]))
  #:content 'source
  #:intrinsic natural
  #:layout layout
  #:paint paint
  #:on-event on-event
  #:pans (lambda (el) (append (if ((scroll-bar-place (bar-down el))) '(y) '()) (if ((scroll-bar-place (bar-across el))) '(x) '())))
  #:focusable? #t
  #:overflow ring-overflow
  #:repaint-boundary? #t
  #:role 'list
  #:semantics (lambda (el) (semantics #:role 'list #:states (if (state-finding (state-of el)) '(busy) '()) #:actions (hasheq 'select (lambda (key) (diagram-select! el key)))))
  #:scrolls scrolls
  #:rows nodes
  #:row-texts texts
  #:active-row (lambda (el) (property el 'selected)))
