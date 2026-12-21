#lang racket/base
;; The drawing layer (docs/TEXT-ENGINE-DESIGN.md §6, decided 2026-12-13): the one interface every
;; surface Rackmac paints itself draws through -- the status bar, the Library's painted lists,
;; bench-table%, the text view, and later the custom controls of the chrome. Callers never send a
;; message to a dc<%>; this module is the only place that does, so that Skia or racket/gui's GL
;; canvas can replace racket/draw underneath without touching a caller.
;;
;; The interface is kept small on purpose; a new backend implements exactly these:
;;
;;   surfaces   gfx?  ->gfx  image-gfx  measure-gfx  gfx-backing-scale  gfx-size
;;   mode       gfx-set-smoothing!   'aligned (snap to device pixels), 'smoothed, 'unsmoothed
;;   fills      fill-rect!  fill-path!
;;   strokes    stroke-line!  stroke-rect!  stroke-rounded-rect!
;;   paths      make-path  path-move-to!  path-line-to!  path-curve-to!  path-close!  path-scale!
;;   images     make-image  draw-image!
;;   clipping   call-with-clip  call-with-translation
;;   text       text-extent  text-width  draw-text!  text-x-at  text-index-at
;;   native     gfx-bitmap-target, for a host's text shaper
;;
;; Every drawing call is stateless: it names its own color, width and font, so no call depends on
;; what an earlier one left behind. The one exception is the smoothing mode, a property of the
;; surface (like a canvas's antialiasing), which persists until it is set again.
;;
;; Values: a color is a color% or a color name (what ui/tokens.rkt's `token` returns); a font is a
;; font% (what theme.rkt's `ui-font` returns); an image is a bitmap%. These are racket/draw's
;; descriptions, plain data with no drawing in them; another backend reads their fields (rgb,
;; face, size, weight; pixels) rather than replacing them. A path is this module's own value.
;;
;; Requires racket/draw only, never racket/gui: a canvas is reached by sending it `get-dc`, which
;; every racket/gui canvas answers.
(require racket/class racket/draw racket/contract/base (only-in "color.rkt" color/c))
(define dim/c (and/c real? (not/c negative?)))
(define font/c (is-a?/c font%))
(define image/c (is-a?/c bitmap%))
(provide
 (contract-out
  [gfx? (-> any/c boolean?)]
  [->gfx (-> (or/c gfx? (is-a?/c dc<%>)) gfx?)]
  [image-gfx (-> image/c gfx?)]
  [measure-gfx (-> gfx?)]
  [gfx-backing-scale (-> gfx? (and/c real? positive?))]
  [gfx-size (-> gfx? (values real? real?))]
  [gfx-bitmap-target (-> gfx? (values (or/c #f image/c) real? real? (or/c #f (list/c real? real? real? real?))))]
  [gfx-set-smoothing! (-> gfx? (or/c 'aligned 'smoothed 'unsmoothed) void?)]
  [fill-rect! (-> gfx? color/c real? real? real? real? void?)]
  [fill-rounded-rect! (-> gfx? color/c real? real? real? real? real? void?)]
  [fill-path! (-> gfx? color/c gfx-path? real? real? void?)]
  [stroke-line! (-> gfx? color/c dim/c real? real? real? real? void?)]
  [stroke-rect! (-> gfx? color/c dim/c real? real? real? real? void?)]
  [stroke-rounded-rect! (-> gfx? color/c dim/c real? real? real? real? real? void?)]
  [gfx-path? (-> any/c boolean?)]
  [make-path (-> gfx-path?)]
  [path-move-to! (-> gfx-path? real? real? void?)]
  [path-line-to! (-> gfx-path? real? real? void?)]
  [path-curve-to! (-> gfx-path? real? real? real? real? real? real? void?)]
  [path-close! (-> gfx-path? void?)]
  [path-scale! (-> gfx-path? real? real? void?)]
  [make-image (->* (exact-positive-integer? exact-positive-integer?) (#:scale (and/c real? positive?) #:opaque? any/c) image/c)]
  [draw-image! (->* (gfx? image/c real? real?) (#:part (or/c #f (list/c real? real? dim/c dim/c)) #:size (or/c #f (cons/c dim/c dim/c))) any)]
  [draw-image-scaled! (-> gfx? image/c real? real? dim/c dim/c any)]
  [call-with-clip (-> gfx? real? real? real? real? (-> any) any)]
  [call-with-translation (-> gfx? real? real? (-> any) any)]
  [text-extent (-> gfx? string? font/c (values real? real? real? real?))]
  [text-width (-> gfx? string? font/c real?)]
  [draw-text! (->* (gfx? string? real? real? font/c color/c) (#:combine? any/c) void?)]
  [text-x-at (-> gfx? string? font/c exact-integer? real?)]
  [text-index-at (-> gfx? string? font/c real? exact-nonnegative-integer?)]))

;; ---- surfaces ---------------------------------------------------------------------------------

;; clip: the rectangle drawing is held to, as a list x y w h in the surface's own units whatever the origin, or #f.
;; Kept here because a dc's region cannot say it: the bounding box of an intersection is that of the union.
;; ops: #f for a surface that draws; for one that records (below), what was recorded so far, newest first.
(struct gfx (dc [clip #:mutable] [ops #:mutable]))
(define (surface dc) (gfx dc #f #f))

;; A surface over a racket/draw dc<%>, or the surface itself. The one place a dc<%> becomes a
;; surface: callers that are handed a dc at the edge (a test's bitmap-dc%, a print job) pass it
;; straight to a drawing function, which calls this.
(define (->gfx v) (if (gfx? v) v (surface v)))

;; A surface that draws into an image (from make-image or read-bitmap); `image-gfx-done!` is not
;; needed: racket/draw flushes on every call.
(define (image-gfx img) (surface (new bitmap-dc% [bitmap img])))

;; A surface for measuring text outside a paint (layout runs before anything is drawn). Text
;; measured here matches text drawn on any surface at the same font.
(define measure-surface #f)
(define (measure-gfx)
  (unless measure-surface (set! measure-surface (image-gfx (make-bitmap 1 1))))
  measure-surface)

(define (gfx-backing-scale g)
  (define dc (gfx-dc g))
  (if (is-a? dc bitmap-dc%)
      (let ([bm (send dc get-bitmap)]) (if bm (send bm get-backing-scale) 1.0))
      (send dc get-backing-scale)))

;; The surface's size in logical units, as two values.
(define (gfx-size g) (send (gfx-dc g) get-size))

;; What a host's text shaper (host/pango-text.rkt) needs to draw on the surface itself: the image, the origin's x
;; and y in the image's logical units, and the clip as a list x y w h in the same units, or #f for none. The image
;; is #f when the surface is not one (a printer's). Rally moves the origin and clips to rectangles, and never
;; scales or rotates (call-with-translation, call-with-clip), so these say all there is.
(define (gfx-bitmap-target g)
  (define dc (gfx-dc g))
  (define-values (ox oy) (send dc get-origin))
  (values (and (is-a? dc bitmap-dc%) (send dc get-bitmap)) ox oy (gfx-clip g)))

;; 'aligned: shapes snap to device pixels (crisp 1 px rules and fills); 'smoothed: antialiased
;; at fractional positions (curves, rounded corners, icons); 'unsmoothed: neither.
(define (gfx-set-smoothing! g mode)
  (if (gfx-ops g)
      (record! g (vector 'smoothing mode))
      (send (gfx-dc g) set-smoothing mode)))

;; ---- fills and strokes ------------------------------------------------------------------------

(define (fill-rect! g color x y w h)
  (cond
    [(gfx-ops g) (record! g (vector 'fill-rect color x y w h))]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen color 1 'transparent)
     (send dc set-brush color 'solid)
     (send dc draw-rectangle x y w h)]))

(define (stroke-line! g color width x0 y0 x1 y1)
  (cond
    [(gfx-ops g) (record! g (vector 'stroke-line color width x0 y0 x1 y1))]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen color width 'solid)
     (send dc draw-line x0 y0 x1 y1)]))

;; An outline of `width`, centered on the rectangle's edge (as a pen draws it).
(define (stroke-rect! g color width x y w h)
  (cond
    [(gfx-ops g) (record! g (vector 'stroke-rect color width x y w h))]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen color width 'solid)
     (send dc set-brush color 'transparent)
     (send dc draw-rectangle x y w h)]))

(define (stroke-rounded-rect! g color width x y w h radius)
  (cond
    [(gfx-ops g) (record! g (vector 'stroke-rounded-rect color width x y w h radius))]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen color width 'solid)
     (send dc set-brush color 'transparent)
     (send dc draw-rounded-rectangle x y w h radius)]))

;; ---- paths ------------------------------------------------------------------------------------

(struct gfx-path (p))
(define (make-path) (gfx-path (new dc-path%)))
(define (path-move-to! p x y) (send (gfx-path-p p) move-to x y))
(define (path-line-to! p x y) (send (gfx-path-p p) line-to x y))
(define (path-curve-to! p x1 y1 x2 y2 x3 y3) (send (gfx-path-p p) curve-to x1 y1 x2 y2 x3 y3))
(define (path-close! p) (send (gfx-path-p p) close))
(define (path-scale! p sx sy) (send (gfx-path-p p) scale sx sy))

;; Fills `path` offset by (dx, dy), with the nonzero winding rule.
(define (fill-path! g color path dx dy)
  (cond
    [(gfx-ops g) (record! g (vector 'fill-path color path dx dy))]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen color 1 'transparent)
     (send dc set-brush color 'solid)
     (send dc draw-path (gfx-path-p path) dx dy 'winding)]))

;; ---- images -----------------------------------------------------------------------------------

;; A w x h (logical) image at `scale` device pixels per unit, transparent unless `opaque?`.
(define (make-image w h #:scale [scale 1.0] #:opaque? [opaque? #f])
  (make-bitmap w h (not opaque?) #:backing-scale scale))

;; Draws img with its top left at x, y; or, given #:part (list sx sy sw sh), only that rectangle of
;; it (in the image's own units), with that rectangle's top left at x, y. Given #:size (cons w h),
;; the image (or the part) is scaled, smoothly, to fill a w x h rectangle at x, y: a slide's picture,
;; a thumbnail.
(define (draw-image! g img x y #:part [part #f] #:size [size #f])
  (cond
    [(gfx-ops g) (record! g (vector 'image img x y part size))]
    [else
     (define dc (gfx-dc g))
     (define-values (sx sy sw sh)
       (if part
           (values (car part) (cadr part) (caddr part) (cadddr part))
           (values 0 0 (send img get-width) (send img get-height))))
     (cond
       [size (send dc draw-bitmap-section-smooth img x y (car size) (cdr size) sx sy sw sh)]
       [part (send dc draw-bitmap-section img x y sx sy sw sh)]
       [else (send dc draw-bitmap img x y)])]))

;; ---- clipping and translation -----------------------------------------------------------------

;; Runs thunk with drawing clipped to the rectangle (intersected with any clip already in force),
;; and restores the clip afterwards.
(define (call-with-clip g x y w h thunk)
  (cond
    [(gfx-ops g) (record-group g (lambda (inner) (vector 'clip x y w h inner)) thunk)]
    [else
     (define dc (gfx-dc g))
     (define old (send dc get-clipping-region))
     (define r (new region% [dc dc]))
     (send r set-rectangle x y (max 0 w) (max 0 h))
     (when old (send r intersect old))
     (define-values (ox oy) (send dc get-origin))
     (define outer (gfx-clip g))
     (define x0 (+ x ox)) (define y0 (+ y oy)) (define x1 (+ x0 (max 0 w))) (define y1 (+ y0 (max 0 h)))
     (define inner
       (if outer
           (let ([left (max x0 (car outer))] [top (max y0 (cadr outer))])
             (list left top (max 0 (- (min x1 (+ (car outer) (caddr outer))) left)) (max 0 (- (min y1 (+ (cadr outer) (cadddr outer))) top))))
           (list x0 y0 (- x1 x0) (- y1 y0))))
     (send dc set-clipping-region r)
     (set-gfx-clip! g inner)
     (dynamic-wind void thunk (lambda () (send dc set-clipping-region old) (set-gfx-clip! g outer)))]))

;; Runs thunk with the origin moved by (dx, dy), and restores it afterwards.
(define (call-with-translation g dx dy thunk)
  (cond
    [(gfx-ops g) (record-group g (lambda (inner) (vector 'translate dx dy inner)) thunk)]
    [else
     (define dc (gfx-dc g))
     (define-values (ox oy) (send dc get-origin))
     (send dc set-origin (+ ox dx) (+ oy dy))
     (dynamic-wind void thunk (lambda () (send dc set-origin ox oy)))]))

;; ---- text -------------------------------------------------------------------------------------

;; s's width, height, descent and ascent in `font`, as four values.
(define (text-extent g s font)
  (send (gfx-dc g) get-text-extent s font))

(define (text-width g s font)
  (define-values (w h d a) (send (gfx-dc g) get-text-extent s font))
  w)

;; s with its top-left at (x, y), in `font` and `color`, on a transparent ground. combine?: let the
;; text shaper join across characters (kerning, ligatures) where it can, as a paragraph is shaped;
;; #f draws character by character, which measures identically to text-extent.
(define (draw-text! g s x y font color #:combine? [combine? #f])
  (cond
    [(gfx-ops g) (record! g (vector 'text s x y font color (and combine? #t)))]
    [else
     (define dc (gfx-dc g))
     (send dc set-font font)
     (send dc set-text-foreground color)
     (send dc draw-text s x y combine?)]))

;; The x offset of the boundary before character i of s, as drawn from x = 0.
(define (text-x-at g s font i)
  (if (<= i 0) 0 (text-width g (substring s 0 (min i (string-length s))) font)))

;; The character boundary of s nearest to x (0 to (string-length s)), by bisection on the width
;; of prefixes: O(log n) measurements, never one per character.
(define (text-index-at g s font x)
  (define n (string-length s))
  (cond
    [(<= x 0) 0]
    [(>= x (text-width g s font)) n]
    [else
     ;; lo's prefix ends at or before x; hi's after it
     (let loop ([lo 0] [hi n])
       (if (<= (- hi lo) 1)
           (let ([xl (text-x-at g s font lo)] [xh (text-x-at g s font hi)])
             (if (<= (- x xl) (- xh x)) lo hi))
           (let ([mid (quotient (+ lo hi) 2)])
             (if (<= (text-x-at g s font mid) x) (loop mid hi) (loop lo mid)))))]))

;; ---- added for the chrome's controls (rackmac/ui/controls/, #536) -----------------------------
;; Kept apart from the interface above, with its own provide, so additions from parallel work on
;; the text view (Phase 3) do not touch the same lines.

;; A filled rectangle with corners of `radius` (as a button's or a checkbox's ground is drawn).
(define (fill-rounded-rect! g color x y w h radius)
  (cond
    [(gfx-ops g) (record! g (vector 'fill-rounded-rect color x y w h radius))]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen color 1 'transparent)
     (send dc set-brush color 'solid)
     (send dc draw-rounded-rectangle x y w h radius)]))

;; ---- added for the text view's widgets (Phase 4, F0) ---------------------------------------------
;; Kept apart, with its own provide, as above.

;; Draws all of img into the box (x y w h), scaled smoothly (an image preview drawn at the size its
;; widget was given).
(define (draw-image-scaled! g img x y w h)
  (if (gfx-ops g)
      (record! g (vector 'image-scaled img x y w h))
      (send (gfx-dc g) draw-bitmap-section-smooth img x y w h 0 0 (send img get-width) (send img get-height))))

;; ---- recording (rally #134; docs/DESIGN.md §6 "Drawing") ---------------------------------------------
;;
;; The second implementation of the interface above: a surface that draws nothing and keeps what it
;; was asked to draw, as a display list. Rally's root records an element's painter once and replays
;; the list while the element is clean; a test reads a list as text; a later backend (Skia, a GPU)
;; implements `replay!` and nothing else. Internal: required as (submod "gfx.rkt" recording), by the
;; root and by private/display-list.rkt, never by an application.
;;
;; A display list is a list of operations, each an immutable-in-use vector that starts with its name:
;;
;;   #(fill-rect color x y w h)              #(fill-rounded-rect color x y w h radius)
;;   #(stroke-line color width x0 y0 x1 y1)  #(stroke-rect color width x y w h)
;;   #(stroke-rounded-rect color width x y w h radius)
;;   #(fill-path color path dx dy)           #(text string x y font color combine?)
;;   #(image image x y part size)            #(image-scaled image x y w h)
;;   #(smoothing mode)
;;   #(clip x y w h list)                    #(translate dx dy list)
;;
;; The measuring calls (text-extent, text-width, text-x-at, text-index-at, gfx-backing-scale,
;; gfx-size) are answered by the surface the recorder was made over, so a recording made for a
;; surface measures as a paint on it would.
(define (record! g op) (set-gfx-ops! g (cons op (gfx-ops g))))
;; The operations thunk records become one operation, made by `make` from their list.
(define (record-group g make thunk)
  (define outer (gfx-ops g))
  (set-gfx-ops! g '())
  (dynamic-wind
   void
   thunk
   (lambda () (set-gfx-ops! g (cons (make (reverse (gfx-ops g))) outer)))))

(module+ recording
  (provide
   (contract-out
    [recording-gfx (-> gfx? gfx?)]
    [recorded (-> gfx? list?)]
    [replay! (-> gfx? list? void?)]
    [draw-or-record! (-> gfx? any/c (-> gfx? any) void?)]
    [path-datum (-> gfx-path? any/c)]))
  ;; What a path holds, as data two paths can be compared by.
  (define (path-datum p) (call-with-values (lambda () (send (gfx-path-p p) get-datum)) list))
  ;; For drawing that goes past this module's calls (a text shaper's, straight onto the image): on a surface
  ;; that draws, draws now; on one that records, becomes one operation that draws when replayed. `what` says
  ;; what it is to a reader of the list; it is not drawn from.
  (define (draw-or-record! g what draw)
    (if (gfx-ops g)
        (record! g (vector 'drawn what draw))
        (void (draw g))))
  ;; A surface that records, measuring as `over` does.
  (define (recording-gfx over) (gfx (gfx-dc over) #f '()))
  ;; What it has recorded, oldest first.
  (define (recorded g) (reverse (or (gfx-ops g) '())))
  ;; Draws a display list on g.
  (define (replay! g ops)
    (for ([op (in-list ops)])
      (define (at i) (vector-ref op i))
      (case (at 0)
        [(fill-rect) (fill-rect! g (at 1) (at 2) (at 3) (at 4) (at 5))]
        [(fill-rounded-rect) (fill-rounded-rect! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6))]
        [(text) (draw-text! g (at 1) (at 2) (at 3) (at 4) (at 5) #:combine? (at 6))]
        [(stroke-line) (stroke-line! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6))]
        [(stroke-rect) (stroke-rect! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6))]
        [(stroke-rounded-rect) (stroke-rounded-rect! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6) (at 7))]
        [(fill-path) (fill-path! g (at 1) (at 2) (at 3) (at 4))]
        [(image) (draw-image! g (at 1) (at 2) (at 3) #:part (at 4) #:size (at 5))]
        [(image-scaled) (draw-image-scaled! g (at 1) (at 2) (at 3) (at 4) (at 5))]
        [(smoothing) (gfx-set-smoothing! g (at 1))]
        [(drawn) (void ((at 2) g))]
        [(clip) (call-with-clip g (at 1) (at 2) (at 3) (at 4) (lambda () (replay! g (at 5))))]
        [(translate) (call-with-translation g (at 1) (at 2) (lambda () (replay! g (at 3))))]
        [else (raise-argument-error 'replay! "a display-list operation" op)]))))

(module+ test
  (require rackunit)
  ;; #:size scales the image to fill the rectangle: a 2x2 red image drawn into 8x8 covers the corner pixels
  (define red (make-image 2 2 #:opaque? #t))
  (fill-rect! (image-gfx red) "red" 0 0 2 2)
  (define out (make-image 10 10 #:opaque? #t))
  (define g (image-gfx out))
  (fill-rect! g "white" 0 0 10 10)
  (void (draw-image! g red 1 1 #:size (cons 8 8)))
  (define (pixel x y)
    (define bs (make-bytes 4))
    (send out get-argb-pixels x y 1 1 bs)
    (list (bytes-ref bs 1) (bytes-ref bs 2) (bytes-ref bs 3)))
  ;; smoothing blends the edges; the inside is the image's color, well past its own 2x2
  (check-equal? (pixel 5 5) '(255 0 0))
  (check-true (< (cadr (pixel 3 6)) 128))
  (check-true (> (cadr (pixel 9 9)) 128)))
