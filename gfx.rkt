#lang racket/base
;; The drawing layer (docs/TEXT-ENGINE-DESIGN.md §6, decided 2026-12-13): the one interface every
;; surface Rackmac paints itself draws through -- the status bar, the Library's painted lists,
;; bench-table%, the text view, and later the custom controls of the chrome. Callers never send a
;; message to a dc<%>; this module is the only place that does, so that Skia or racket/gui's GL
;; canvas can replace racket/draw underneath without touching a caller.
;;
;; The interface is kept small on purpose; a new backend implements exactly these:
;;
;;   surfaces   gfx?  measure-gfx  gfx-backing-scale  gfx-size
;;   mode       gfx-set-smoothing!   'aligned (snap to device pixels), 'smoothed, 'unsmoothed
;;   fills      fill-rect!  fill-path!  clear-rect! (to transparent, on an image)
;;   strokes    stroke-line!  stroke-rect!  stroke-rounded-rect!
;;   pictures   draw-image!  render-picture  read-picture  write-picture
;;   shadows    draw-shadow!
;;   clipping   call-with-clip  call-with-translation
;;   groups     call-with-opacity
;;   text       draw-shaped-text!  what text-layout.rkt draws a paragraph with
;;
;; Every drawing call is stateless: it names its own color, width and font, so no call depends on
;; what an earlier one left behind. The one exception is the smoothing mode. An image's surface starts
;; 'aligned, and a mode holds until it is set again or the clip or the translation it was set in ends, so
;; what one element's painter sets does not reach the next one (rally #188).
;;
;; Values are Rally's own, immutable and with nothing of racket/draw in them: a color is what color.rkt's parse-color
;; takes; a font is font.rkt's, a path path.rkt's, an image picture.rkt's. A paint is a color or a gradient
;; (paint.rkt), which runs over the shape it fills; a shadow is paint.rkt's too.
;;
;; For Rally's own modules, not its programs: a surface over a racket/draw dc<%> (->gfx) or bitmap% (image-gfx,
;; make-image), and the image behind one (gfx-bitmap-target). Requires racket/draw only, never racket/gui.
(require racket/class racket/draw racket/contract/base racket/file racket/math racket/port (only-in "color.rkt" color/c parse-color rgba? rgba-alpha) "geom.rkt" "paint.rkt" "path.rkt" "picture.rkt"
         (only-in (submod "picture.rkt" stored) picture-at-scale) "private/draw-objects.rkt" "private/shadow-tile.rkt" "private/shaped-text.rkt" "private/surface-bitmap.rkt")
(define dim/c (and/c real? (not/c negative?)))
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
  [fill-rect! (-> gfx? paint/c real? real? real? real? void?)]
  [clear-rect! (-> gfx? real? real? real? real? void?)]
  [fill-rounded-rect! (-> gfx? paint/c real? real? real? real? real? void?)]
  [fill-path! (-> gfx? paint/c drawing-path? real? real? void?)]
  [stroke-line! (-> gfx? color/c dim/c real? real? real? real? void?)]
  [stroke-rect! (-> gfx? paint/c dim/c real? real? real? real? void?)]
  [stroke-rounded-rect! (-> gfx? paint/c dim/c real? real? real? real? real? void?)]
  [make-image (->* (exact-positive-integer? exact-positive-integer?) (#:scale (and/c real? positive?) #:opaque? any/c) image/c)]
  [draw-image! (->* (gfx? picture? real? real?) (#:part (or/c #f (list/c real? real? dim/c dim/c)) #:size (or/c #f (cons/c dim/c dim/c))) void?)]
  [draw-image-scaled! (-> gfx? picture? real? real? dim/c dim/c void?)]
  [render-picture (->* (exact-positive-integer? exact-positive-integer? (-> gfx? any)) (#:scale (and/c real? positive?)) picture?)]
  [read-picture (->* ((or/c bytes? path-string? input-port?)) (#:scale (and/c real? positive?)) (or/c #f picture?))]
  [write-picture (->* (picture?) ((or/c 'png 'jpeg)) bytes?)]
  [draw-shadow! (-> gfx? shadows/c real? real? real? real? dim/c void?)]
  [call-with-opacity (-> gfx? (real-in 0 1) real? real? real? real? (-> any) any)]
  [call-with-clip (-> gfx? real? real? real? real? (-> any) any)]
  [call-with-translation (-> gfx? real? real? (-> any) any)]))

;; ---- surfaces ---------------------------------------------------------------------------------

;; clip: the rectangle drawing is held to, as a list x y w h in the surface's own units whatever the origin, or #f.
;; Kept here because a dc's region cannot say it: the bounding box of an intersection is that of the union.
;; dc: changed only while a group is drawn on an image of its own (call-with-opacity).
;; ops: #f for a surface that draws; for one that records (below), what was recorded so far, newest first.
(struct gfx ([dc #:mutable] [clip #:mutable] [ops #:mutable]))
(define (surface dc) (gfx dc #f #f))

;; A surface over a racket/draw dc<%>, or the surface itself. The one place a dc<%> becomes a
;; surface: callers that are handed a dc at the edge (a test's bitmap-dc%, a print job) pass it
;; straight to a drawing function, which calls this.
(define (->gfx v) (if (gfx? v) v (surface v)))

;; A surface that draws into an image (from make-image or read-bitmap); `image-gfx-done!` is not
;; needed: racket/draw flushes on every call.
;; It starts 'aligned: unsmoothed, as racket/draw starts, a pen's edge that falls on a clip's edge can be drawn a pixel
;; wider than without the clip, and Rally repaints through clips.
(define (image-gfx img)
  (define dc (new bitmap-dc% [bitmap img]))
  (send dc set-smoothing 'aligned)
  (surface dc))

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

;; What a host's text shaper (pango-text.rkt) needs to draw on the surface itself: the image, the origin's x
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

;; what a fill has for an outline, and an outline for a fill
(define no-pen (make-pen #:style 'transparent))
(define no-brush (make-brush #:style 'transparent))

;; A color as racket/draw takes it.
(define (ink color) (color-object (parse-color color)))
;; Sets dc to fill with a paint, over a shape that takes the box x y w h.
(define (fill-with! dc paint x y w h)
  (send dc set-pen no-pen)
  (if (gradient? paint)
      (send dc set-brush (new brush% [gradient (dc-gradient paint x y w h)]))
      (send dc set-brush (ink paint) 'solid)))
;; A gradient of racket/draw's, over the box.
(define (dc-gradient p x y w h)
  (define stops (for/list ([s (in-list (gradient-stops p))]) (list (car s) (ink (cdr s)))))
  (cond
    [(linear-gradient? p)
     (define from (linear-gradient-from p))
     (define-values (x0 dx) (case from [(left top-left bottom-left) (values x w)] [(right top-right bottom-right) (values (+ x w) (- w))] [else (values x 0)]))
     (define-values (y0 dy) (case from [(top top-left top-right) (values y h)] [(bottom bottom-left bottom-right) (values (+ y h) (- h))] [else (values y 0)]))
     (define across (sqrt (+ (* dx dx) (* dy dy))))
     (define part (if (and (linear-gradient-length p) (> across 0)) (/ (linear-gradient-length p) across) 1))
     (new linear-gradient% [x0 x0] [y0 y0] [x1 (+ x0 (* part dx))] [y1 (+ y0 (* part dy))] [stops stops])]
    [else
     (define cx (+ x (* w (car (radial-gradient-center p))))) (define cy (+ y (* h (cdr (radial-gradient-center p)))))
     (new radial-gradient% [x0 cx] [y0 cy] [r0 0] [x1 cx] [y1 cy] [r1 (* (max w h) (radial-gradient-radius p))] [stops stops])]))
;; An outline in a gradient, `width` wide and centered on the edge of the box: racket/draw's pens have none, so it is what
;; lies between two boxes, filled.
(define (fill-outline! dc paint width x y w h radius)
  (define half (/ width 2))
  (define path (new dc-path%))
  (define (box! by)
    (define bw (+ w (* 2 by))) (define bh (+ h (* 2 by)))
    (define r (min (max 0 (+ radius by)) (/ (max 0 bw) 2) (/ (max 0 bh) 2)))
    (when (and (> bw 0) (> bh 0))
      (if (and (> radius 0) (> r 0))
          (send path rounded-rectangle (- x by) (- y by) bw bh r)
          (send path rectangle (- x by) (- y by) bw bh))))
  (box! half) (box! (- half))
  (fill-with! dc paint (- x half) (- y half) (+ w width) (+ h width))
  (send dc draw-path path 0 0 'odd-even))

(define (fill-rect! g color x y w h)
  (cond
    [(gfx-ops g) (record! g (vector 'fill-rect color x y w h))]
    [else
     (define dc (gfx-dc g))
     (fill-with! dc color x y w h)
     (send dc draw-rectangle x y w h)]))

;; Makes the rectangle transparent: what a popup's own surface has for ground. Not for a painter: a surface that records
;; does not take it.
(define (clear-rect! g x y w h)
  (when (gfx-ops g) (raise-argument-error 'clear-rect! "a surface that draws" g))
  (call-with-clip g x y w h (lambda () (send (gfx-dc g) erase))))

(define (stroke-line! g color width x0 y0 x1 y1)
  (cond
    [(gfx-ops g) (record! g (vector 'stroke-line color width x0 y0 x1 y1))]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen (ink color) width 'solid)
     (send dc draw-line x0 y0 x1 y1)]))

;; An outline of `width`, centered on the rectangle's edge (as a pen draws it).
(define (stroke-rect! g color width x y w h)
  (cond
    [(gfx-ops g) (record! g (vector 'stroke-rect color width x y w h))]
    [(gradient? color) (fill-outline! (gfx-dc g) color width x y w h 0)]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen (ink color) width 'solid)
     (send dc set-brush no-brush)
     (send dc draw-rectangle x y w h)]))

(define (stroke-rounded-rect! g color width x y w h radius)
  (cond
    [(gfx-ops g) (record! g (vector 'stroke-rounded-rect color width x y w h radius))]
    [(gradient? color) (fill-outline! (gfx-dc g) color width x y w h radius)]
    [else
     (define dc (gfx-dc g))
     (send dc set-pen (ink color) width 'solid)
     (send dc set-brush no-brush)
     (send dc draw-rounded-rectangle x y w h radius)]))

;; ---- paths ------------------------------------------------------------------------------------

;; Fills `path` offset by (dx, dy), with the nonzero winding rule.
(define (fill-path! g color path dx dy)
  (cond
    [(gfx-ops g) (record! g (vector 'fill-path color path dx dy))]
    [else
     (define dc (gfx-dc g))
     (define-values (x y w h) (if (gradient? color) (send (path-object path) get-bounding-box) (values 0 0 0 0)))
     (fill-with! dc color (+ x dx) (+ y dy) w h)
     (send dc draw-path (path-object path) dx dy 'winding)]))

;; ---- images -----------------------------------------------------------------------------------

;; A w x h (logical) image at `scale` device pixels per unit, transparent unless `opaque?`.
(define (make-image w h #:scale [scale 1.0] #:opaque? [opaque? #f])
  (make-bitmap w h (not opaque?) #:backing-scale scale))

;; What draw paints on a surface of w x h logical pixels, clear to begin with, as a picture.
(define (render-picture w h draw #:scale [scale 1])
  (define bm (make-surface-bitmap w h #:alpha? #t #:backing-scale scale))
  (draw (image-gfx bm))
  (bitmap->picture bm))

;; The picture in a file, a port or bytes, in PNG, JPEG, GIF or BMP; #f when what is there is none of these. A file that is
;; not there is an error, as for any other read. scale: how many of its pixels go to a logical one.
(define (read-picture from #:scale [scale 1])
  (define bs (cond [(bytes? from) from] [(input-port? from) (port->bytes from #:close? #f)] [else (file->bytes from)]))
  (define bm (with-handlers ([exn:fail? (lambda (e) #f)]) (read-bitmap (open-input-bytes bs) 'unknown/alpha)))
  (and bm (send bm ok?) (picture-at-scale (bitmap->picture bm) scale)))
;; The bytes of a file that holds the picture.
(define (write-picture p [format 'png])
  (define out (open-output-bytes))
  (send (picture-object (picture-at-scale p 1)) save-file out format)
  (get-output-bytes out))

;; Draws img with its top left at x, y; or, given #:part (list sx sy sw sh), only that rectangle of
;; it (in the image's own units), with that rectangle's top left at x, y. Given #:size (cons w h),
;; the image (or the part) is scaled, smoothly, to fill a w x h rectangle at x, y: a slide's picture,
;; a thumbnail.
(define (draw-image! g img x y #:part [part #f] #:size [size #f])
  (cond
    [(gfx-ops g) (record! g (vector 'image img x y part size))]
    [else (draw-bitmap! (gfx-dc g) (picture-object img) x y part size)]))
(define (draw-bitmap! dc img x y part size)
  (define-values (sx sy sw sh)
    (if part
        (values (car part) (cadr part) (caddr part) (cadddr part))
        (values 0 0 (send img get-width) (send img get-height))))
  (void (cond
          [size (draw-stretched! dc img x y (car size) (cdr size) sx sy sw sh)]
          [part (send dc draw-bitmap-section img x y sx sy sw sh)]
          [else (send dc draw-bitmap img x y)])))

;; Part of an image at another size. racket/draw's draw-bitmap-section-smooth is this, for a bitmap's dc only and not a printer's.
(define (draw-stretched! dc img x y w h sx sy sw sh)
  (define was (send dc get-transformation)) (define smoothing (send dc get-smoothing))
  (define (ratio to from) (if (zero? from) 1.0 (/ to from)))
  (define across (ratio w sw)) (define down (ratio h sh))
  (unless (or (zero? across) (zero? down))
    (send dc scale across down)
    (when (eq? smoothing 'unsmoothed) (send dc set-smoothing 'aligned))
    (send dc draw-bitmap-section img (/ x across) (/ y down) sx sy sw sh)
    (when (eq? smoothing 'unsmoothed) (send dc set-smoothing 'unsmoothed))
    (send dc set-transformation was)))

;; ---- clipping and translation -----------------------------------------------------------------

;; Runs thunk with drawing clipped to the rectangle (intersected with any clip already in force),
;; and restores the clip afterwards.
(define (call-with-clip g x y w h thunk)
  (cond
    [(gfx-ops g) (record-group g (lambda (inner) (vector 'clip x y w h inner)) thunk)]
    [else
     (define dc (gfx-dc g))
     (define old (send dc get-clipping-region))
     (define smoothing (send dc get-smoothing))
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
     (dynamic-wind void thunk (lambda () (send dc set-clipping-region old) (send dc set-smoothing smoothing) (set-gfx-clip! g outer)))]))

;; Runs thunk with the origin moved by (dx, dy), and restores it afterwards.
(define (call-with-translation g dx dy thunk)
  (cond
    [(gfx-ops g) (record-group g (lambda (inner) (vector 'translate dx dy inner)) thunk)]
    [else
     (define dc (gfx-dc g))
     (define-values (ox oy) (send dc get-origin))
     (define smoothing (send dc get-smoothing))
     (send dc set-origin (+ ox dx) (+ oy dy))
     (dynamic-wind void thunk (lambda () (send dc set-origin ox oy) (send dc set-smoothing smoothing)))]))

;; ---- shadows and groups -------------------------------------------------------------------------

;; The shadows a box with corners of `radius` throws, drawn under all of it, the last of the list first. Each is a blurred
;; box (private/shadow-tile.rkt) kept for its blur and its corners. What is between the corners is the same all along, so a
;; box of any size is drawn from one image in nine pieces, on whole device pixels.
(define (draw-shadow! g shadows x y w h radius)
  (cond
    [(gfx-ops g) (record! g (vector 'shadow shadows x y w h radius))]
    [else (for ([s (in-list (reverse shadows))]) (draw-one-shadow! g s x y w h radius))]))
(define (draw-one-shadow! g s x y w h radius)
  (define dc (gfx-dc g))
  (define scale (gfx-backing-scale g))
  (define-values (ox oy) (send dc get-origin))
  (define spread (shadow-spread s))
  (define (pixels v) (exact-round (* v scale)))
  (define left (pixels (+ x ox (shadow-x s) (- spread)))) (define top (pixels (+ y oy (shadow-y s) (- spread))))
  (define wide (- (pixels (+ x ox (shadow-x s) w spread)) left)) (define high (- (pixels (+ y oy (shadow-y s) h spread)) top))
  (define color (shadow-color s))
  (when (and (> wide 0) (> high 0) (> w 0) (> h 0) (> (rgba-alpha color) 0))
    (define corner (min (if (> radius 0) (pixels (max 0 (+ radius spread))) 0) (quotient (min wide high) 2)))
    (define t (shadow-tile color (pixels (shadow-blur s)) corner wide high))
    (for* ([row (in-list (shadow-tile-rows t))] [column (in-list (shadow-tile-columns t))])
      (define-values (sx sw dx dw) (apply values column)) (define-values (sy sh dy dh) (apply values row))
      (draw-stretched! dc (shadow-tile-image t)
                       (- (/ (+ left dx) scale) ox) (- (/ (+ top dy) scale) oy) (/ dw scale) (/ dh scale) sx sy sw sh))))

;; What thunk draws, as one picture laid on the surface at `alpha` (0 to 1). It is drawn on an image of its own, as large as
;; what shows of the rectangle x y w h, which must hold all of it.
(define (call-with-opacity g alpha x y w h thunk)
  (cond
    [(gfx-ops g) (record-group g (lambda (inner) (vector 'opacity alpha x y w h inner)) thunk)]
    [(= alpha 1) (thunk)]
    [else
     (define dc (gfx-dc g)) (define clip (gfx-clip g)) (define scale (gfx-backing-scale g))
     (define-values (ox oy) (send dc get-origin))
     (define-values (sw sh) (send dc get-size))
     (define all (rect-intersect (rect 0 0 sw sh) (rect (+ x ox) (+ y oy) (max 0 w) (max 0 h))))
     (define shown (if clip (rect-intersect all (apply rect clip)) all))
     (define (down v) (exact-floor (* v scale))) (define (up v) (exact-ceiling (* v scale)))
     (define left (down (rect-x shown))) (define top (down (rect-y shown)))
     (define (units from to) (max 1 (exact-ceiling (/ (- to from) scale))))
     (cond
       [(or (zero? alpha) (rect-empty? shown)) (void)]
       [else
        (define image (make-surface-bitmap (units left (up (rect-right shown))) (units top (up (rect-bottom shown))) #:alpha? #t #:backing-scale scale))
        (define group (new bitmap-dc% [bitmap image]))
        (send group set-smoothing (send dc get-smoothing))
        (define gx (/ left scale)) (define gy (/ top scale))     ; where the image is on the surface
        (send group set-origin (- ox gx) (- oy gy))
        (begin0
          (dynamic-wind (lambda () (set-gfx-dc! g group) (set-gfx-clip! g #f))
                        thunk
                        (lambda () (set-gfx-dc! g dc) (set-gfx-clip! g clip)))
          (let ([was (send dc get-alpha)])
            (send dc set-alpha (* was alpha))
            (send dc draw-bitmap image (- gx ox) (- gy oy))
            (send dc set-alpha was)))])]))

;; ---- added for the chrome's controls (rackmac/ui/controls/, #536) -----------------------------
;; Kept apart from the interface above, with its own provide, so additions from parallel work on
;; the text view (Phase 3) do not touch the same lines.

;; A filled rectangle with corners of `radius` (as a button's or a checkbox's ground is drawn).
(define (fill-rounded-rect! g color x y w h radius)
  (cond
    [(gfx-ops g) (record! g (vector 'fill-rounded-rect color x y w h radius))]
    [else
     (define dc (gfx-dc g))
     (fill-with! dc color x y w h)
     (send dc draw-rounded-rectangle x y w h radius)]))

;; ---- added for the text view's widgets (Phase 4, F0) ---------------------------------------------
;; Kept apart, with its own provide, as above.

;; Draws all of img into the box (x y w h), scaled smoothly (an image preview drawn at the size its
;; widget was given).
(define (draw-image-scaled! g img x y w h)
  (if (gfx-ops g)
      (record! g (vector 'image-scaled img x y w h))
      (draw-bitmap! (gfx-dc g) (picture-object img) x y #f (cons w h))))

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
;;   #(fill-path color path dx dy)           #(text shaped line x y ink), see draw-shaped-text!
;;   #(image image x y part size)            #(image-scaled image x y w h)
;;   #(smoothing mode)                       #(shadow shadows x y w h radius)
;;   #(clip x y w h list)                    #(translate dx dy list)
;;   #(opacity alpha x y w h list)
;;
;; A color of a fill or of an outline of a box is a paint: a color or a gradient.
;;
;; The measuring calls (gfx-backing-scale, gfx-size) are answered by the surface the recorder was made over, so a recording made for a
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
    [replay! (->* (gfx? list?) (#:within (or/c #f rect?)) void?)]
    [draw-shaped-text! (-> gfx? shaped-text? (or/c #f exact-nonnegative-integer?) real? real? (or/c #f rgba?) void?)]))
  ;; Draws shaped text with its top left at x, y, or one line of it, by its number, with the left end of its baseline
  ;; there. ink: the colour of its runs that have none of their own.
  (define (draw-shaped-text! g text line x y ink)
    (if (gfx-ops g)
        (record! g (vector 'text text line x y ink))
        (void ((shaped-text-draw text) g (shaped-text-handle text) line x y ink))))
  ;; A surface that records, measuring as `over` does.
  (define (recording-gfx over) (gfx (gfx-dc over) #f '()))
  ;; What it has recorded, oldest first.
  (define (recorded g) (reverse (or (gfx-ops g) '())))
  ;; Draws a display list on g. within: the part of the surface that is painted, in the list's coordinates (#f: all
  ;; of it); what is in a clip that lies outside it is passed over.
  (define (replay! g ops #:within [within #f])
    (for ([op (in-list ops)])
      (define (at i) (vector-ref op i))
      (case (at 0)
        [(fill-rect) (fill-rect! g (at 1) (at 2) (at 3) (at 4) (at 5))]
        [(fill-rounded-rect) (fill-rounded-rect! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6))]
        [(stroke-line) (stroke-line! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6))]
        [(stroke-rect) (stroke-rect! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6))]
        [(stroke-rounded-rect) (stroke-rounded-rect! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6) (at 7))]
        [(fill-path) (fill-path! g (at 1) (at 2) (at 3) (at 4))]
        [(image) (draw-image! g (at 1) (at 2) (at 3) #:part (at 4) #:size (at 5))]
        [(image-scaled) (draw-image-scaled! g (at 1) (at 2) (at 3) (at 4) (at 5))]
        [(smoothing) (gfx-set-smoothing! g (at 1))]
        [(text) (draw-shaped-text! g (at 1) (at 2) (at 3) (at 4) (at 5))]
        [(shadow) (draw-shadow! g (at 1) (at 2) (at 3) (at 4) (at 5) (at 6))]
        [(opacity)
         (define all (rect (at 2) (at 3) (at 4) (at 5)))
         (define shown (if within (rect-intersect within all) all))
         (unless (rect-empty? shown)
           (call-with-opacity g (at 1) (at 2) (at 3) (at 4) (at 5) (lambda () (replay! g (at 6) #:within shown))))]
        [(clip)
         (define inner (and within (rect-intersect within (rect (at 1) (at 2) (at 3) (at 4)))))
         (unless (and inner (rect-empty? inner))
           (call-with-clip g (at 1) (at 2) (at 3) (at 4) (lambda () (replay! g (at 5) #:within inner))))]
        [(translate)
         (define inner (and within (rect-translate within (- (at 1)) (- (at 2)))))
         (call-with-translation g (at 1) (at 2) (lambda () (replay! g (at 3) #:within inner)))]
        [else (raise-argument-error 'replay! "a display-list operation" op)]))))

(module+ test
  (require rackunit)
  ;; #:size scales the image to fill the rectangle: a 2x2 red image drawn into 8x8 covers the corner pixels
  (define red (render-picture 2 2 (lambda (g) (fill-rect! g "red" 0 0 2 2))))
  (define out (make-image 10 10 #:opaque? #t))
  (define g (image-gfx out))
  (fill-rect! g "white" 0 0 10 10)
  (draw-image! g red 1 1 #:size (cons 8 8))
  (define (pixel x y)
    (define bs (make-bytes 4))
    (send out get-argb-pixels x y 1 1 bs)
    (list (bytes-ref bs 1) (bytes-ref bs 2) (bytes-ref bs 3)))
  ;; smoothing blends the edges; the inside is the image's color, well past its own 2x2
  (check-equal? (pixel 5 5) '(255 0 0))
  (check-true (< (cadr (pixel 3 6)) 128))
  ;; a colour in digits is that colour, and one that lets the ground through is mixed with it
  (fill-rect! g "#204060" 0 0 10 10)
  (check-equal? (pixel 5 5) '(32 64 96))
  (fill-rect! g "white" 0 0 10 10)
  (fill-rect! g "#80000000" 0 0 10 10)
  (check-true (< 120 (car (pixel 5 5)) 135))
  (fill-rect! g "white" 0 0 10 10)
  (stroke-rect! g "#FF0000" 4 5 5 10 10)
  (check-equal? (pixel 6 5) '(255 0 0))
  (fill-rect! g "white" 0 0 10 10)
  (draw-image! g red 1 1 #:size (cons 8 8))
  (check-true (> (cadr (pixel 9 9)) 128))
  ;; a picture is what was drawn, comes back from a file as it was, and is not mistaken for another kind of file
  (define-values (w h pixels) (picture-pixels red))
  (check-equal? (list w h (subbytes pixels 0 4)) (list 2 2 (bytes 255 0 0 255)))
  (check-equal? (read-picture (write-picture red)) red)
  (define half (render-picture 3 2 #:scale 2 (lambda (g) (fill-rect! g "#80204060" 0 0 1 2))))
  (check-equal? (read-picture (write-picture half) #:scale 2) half)
  (check-false (read-picture #"not a picture")))
