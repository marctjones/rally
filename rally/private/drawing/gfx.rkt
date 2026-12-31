#lang racket/base
;; The drawing layer (layer 0; docs/DESIGN.md §6 "Drawing"): the one interface everything Rally paints is drawn through.
;; Nothing here draws. A surface keeps what it was asked to draw as a display list, plain data, and the drawing backend
;; (drawing/drawing-backend.rkt) lays the list on a frame, a picture or a page. The root keeps an element's list while the
;; element does not change, and a test reads one as text.
;;
;;   surfaces   gfx?  gfx-backing-scale  gfx-size
;;   mode       gfx-set-smoothing!   'aligned (snap to device pixels), 'smoothed, 'unsmoothed
;;   fills      fill-rect!  fill-rounded-rect!  fill-path!
;;   strokes    stroke-line!  stroke-rect!  stroke-rounded-rect!  stroke-path!
;;   pictures   draw-image!  draw-image-scaled!
;;   shadows    draw-shadow!
;;   clipping   call-with-clip  call-with-clip-path  call-with-translation  call-with-transform
;;   many       draw-points!  draw-triangles!
;;   groups     call-with-opacity  call-with-mask  call-with-blend  call-with-corners
;;   text       text-layout.rkt draws it
;;   results    render-picture  read-picture  write-picture  write-pdf
;;   limit      current-picture-limit
;;
;; Every drawing call is stateless: it names its own color, width and font, so no call depends on
;; what an earlier one left behind. The one exception is the smoothing mode. A surface starts
;; 'aligned, and a mode holds until it is set again or the clip or the translation it was set in ends, so
;; what one element's painter sets does not reach the next one (rally #188).
;;
;; Values are Rally's own and immutable: a color is what color.rkt's parse-color takes; a font is font.rkt's, a path
;; path.rkt's, an image picture.rkt's. A paint is a color or a gradient (paint.rkt), which runs over the shape it fills; a
;; shadow is paint.rkt's too.
;;
;; A display list is a list of operations, each an immutable-in-use vector that starts with its name:
;;
;;   #(fill-rect paint x y w h)              #(fill-rounded-rect paint x y w h radius)
;;   #(stroke-line color width x0 y0 x1 y1)  #(stroke-rect paint width x y w h)
;;   #(stroke-rounded-rect paint width x y w h radius)
;;   #(fill-path paint path dx dy)           by the path's own rule
;;   #(stroke-path paint width path dx dy)   the same outline, stroked
;;       each of these two has a pen (paint.rkt) after it where it has line ends, corners or dashes of its own
;;   #(clip-path path dx dy list)            what list draws, cut at the path
;;   #(transform x y degrees sx sy list)     what list draws, turned and scaled about (x, y)
;;   #(text shaped line x y ink)             see draw-shaped-text!
;;   #(image picture x y part size)          #(image-scaled picture x y w h)
;;   #(smoothing mode)                       #(shadow shadows x y w h radius)
;;   #(glass x y w h radius sigma saturation tint)   see draw-glass!
;;   #(clear x y w h)                       see draw-clear!
;;   #(clip x y w h list)                    #(translate dx dy list)
;;   #(opacity alpha x y w h list)
;;   #(points shape size color places)      places: an flvector, x and y of the middle of each
;;   #(triangles places colors order)       colors: an flvector with a number for each place, as the library has colours. order: #f, or an flvector
;;   #(blend mode x y w h list)             what list draws, as one picture whose colours meet those under it
;;   #(corners x y w h a b c d list)        what list draws in the box, seen with the box's corners at a to d, with the clock from the top left
;;   #(mask by x y w h mask list)            what list draws, as one picture, as far as what mask draws lets it show
;;   #(layer keeper version filters matrix x y w h list)   see draw-layer!
;;   #(part part list)                       what list draws belongs to the part (page-structure.rkt), or, for 'decoration, says nothing to a reader
;;   #(letters parts list)                   see draw-in-parts!
;;   #(link x y w h address)                 see draw-link!
;;       these three are there only on a surface that has a marking, and say something only in a PDF
(require "../base/contract.rkt" racket/flonum racket/list racket/port (only-in "color.rkt" color/c color-word rgba?) (only-in "effect.rkt" filter-value?) (only-in "../base/geom.rkt" rect?) "paint.rkt" "path.rkt" "picture.rkt" "picture-density.rkt"
         (only-in (submod "picture.rkt" stored) from-file picture-at-scale) "current-backend.rkt" "drawing-backend.rkt" "shaped-text.rkt" "page-structure.rkt")
(define dim/c (and/c real? (not/c negative?)))
(define size/c (and/c real? positive?))
;; x and y of each place in turn
(define places/c (flat-named-contract '(flvectorof x y ...) (lambda (v) (and (flvector? v) (even? (flvector-length v)) (for/and ([x (in-flvector v)]) (rational? x))))))
(define place/c (cons/c rational? rational?))
(provide current-picture-decoder)     ; checked by itself: with a contract no other parameter could be made from it (windows/picture-worker.rkt)
(provide
 (contract-out
  [gfx? (-> any/c boolean?)]
  [gfx-backing-scale (-> gfx? size/c)]
  [gfx-size (-> gfx? (values real? real?))]
  [gfx-set-smoothing! (-> gfx? (or/c 'aligned 'smoothed 'unsmoothed) void?)]
  [fill-rect! (-> gfx? paint/c real? real? real? real? void?)]
  [fill-rounded-rect! (-> gfx? paint/c real? real? real? real? real? void?)]
  [fill-path! (-> gfx? paint/c drawing-path? real? real? void?)]
  [stroke-path! (->* (gfx? paint/c dim/c drawing-path? real? real?)
                     (#:cap cap/c #:join join/c #:miter-limit (and/c rational? (>=/c 1)) #:dash (or/c #f dash/c) #:dash-offset rational?) void?)]
  [stroke-line! (->* (gfx? color/c dim/c real? real? real? real?) (#:cap cap/c #:dash (or/c #f dash/c) #:dash-offset rational?) void?)]
  [stroke-rect! (-> gfx? paint/c dim/c real? real? real? real? void?)]
  [stroke-rounded-rect! (-> gfx? paint/c dim/c real? real? real? real? real? void?)]
  [draw-image! (->* (gfx? picture? real? real?) (#:part (or/c #f (list/c real? real? dim/c dim/c)) #:size (or/c #f (cons/c dim/c dim/c))) void?)]
  [draw-image-scaled! (-> gfx? picture? real? real? dim/c dim/c void?)]
  [render-picture (->* (exact-positive-integer? exact-positive-integer? (-> gfx? any)) (#:scale size/c) picture?)]
  ;; any: what #:too-large answers is the caller's own
  [read-picture-apart (->* ((or/c bytes? path-string? input-port?)) (#:scale (or/c size/c 'file) #:too-large (-> exact-positive-integer? exact-positive-integer? any/c)) any/c)]
  [read-picture (->* ((or/c bytes? path-string? input-port?)) (#:scale (or/c size/c 'file) #:too-large (-> exact-positive-integer? exact-positive-integer? any/c)) any/c)]
  [current-picture-limit (parameter/c (or/c #f exact-positive-integer?))]
  [write-picture (->* (picture?) ((or/c 'png 'jpeg)) bytes?)]
  [write-pdf (->* (size/c size/c) (#:title string? #:author string? #:subject string? #:language string? #:created (or/c #f date?) #:modified (or/c #f date?)) #:rest (listof (-> gfx? any)) bytes?)]
  [draw-shadow! (-> gfx? shadows/c real? real? real? real? dim/c void?)]
  [call-with-opacity (-> gfx? (real-in 0 1) real? real? real? real? (-> any) any)]
  [call-with-mask (->* (gfx? (-> any) real? real? real? real? (-> any)) (#:by (or/c 'alpha 'lightness)) any)]
  [draw-points! (->* (gfx? color/c dim/c places/c) (#:shape (or/c 'round 'square)) void?)]
  [draw-triangles! (->* (gfx? places/c (vectorof color/c)) ((or/c #f (vectorof exact-nonnegative-integer?))) void?)]
  [call-with-blend (-> gfx? (apply or/c blend-modes) real? real? real? real? (-> any) any)]
  [call-with-corners (-> gfx? real? real? size/c size/c place/c place/c place/c place/c (-> any) any)]
  [call-with-clip (-> gfx? real? real? real? real? (-> any) any)]
  [call-with-clip-path (-> gfx? drawing-path? real? real? (-> any) any)]
  [call-with-translation (-> gfx? real? real? (-> any) any)]
  [call-with-transform (->* (gfx? real? real? (-> any)) (#:rotate real? #:scale (or/c real? (cons/c real? real?))) any)]))

;; width, height: in units, and scale: device pixels to one, what the measuring calls answer. ops: what was drawn, newest first. marking: #f, or
;; what keeps the parts of a page
(struct gfx (width height scale [ops #:mutable] marking))
(define gfx-backing-scale gfx-scale)
(define (gfx-size g) (values (gfx-width g) (gfx-height g)))
(define (record! g op) (set-gfx-ops! g (cons op (gfx-ops g))))
;; What thunk draws becomes one operation, made by `make` from its list.
(define (record-group! g make thunk)
  (define outer (gfx-ops g))
  (set-gfx-ops! g '())
  (dynamic-wind void thunk (lambda () (set-gfx-ops! g (cons (make (reverse (gfx-ops g))) outer)))))

;; 'aligned: shapes snap to device pixels (crisp 1 px rules and fills); 'smoothed: antialiased
;; at fractional positions (curves, rounded corners, icons); 'unsmoothed: neither.
(define (gfx-set-smoothing! g mode) (record! g (vector 'smoothing mode)))

(define (fill-rect! g paint x y w h) (record! g (vector 'fill-rect paint x y w h)))
;; A filled rectangle with corners of `radius` (as a button's or a checkbox's ground is drawn).
(define (fill-rounded-rect! g paint x y w h radius) (record! g (vector 'fill-rounded-rect paint x y w h radius)))
;; Fills `path` offset by (dx, dy).
(define (fill-path! g paint path dx dy) (record! g (vector 'fill-path paint path dx dy)))
;; Strokes `path` offset by (dx, dy), `width` wide, centered on the outline. cap: how its ends are, and those of its dashes; join and
;; miter-limit: how its corners are. dash: the lengths of dashes and of the gaps between them, in turn, in units; dash-offset: how far
;; into them the path starts.
(define (stroke-path! g paint width path dx dy #:cap [cap 'butt] #:join [join 'miter] #:miter-limit [limit 4] #:dash [dash #f] #:dash-offset [offset 0])
  (define p (pen-for cap join limit dash offset))
  (record! g (if p (vector 'stroke-path paint width path dx dy p) (vector 'stroke-path paint width path dx dy))))
(define (stroke-line! g color width x0 y0 x1 y1 #:cap [cap 'butt] #:dash [dash #f] #:dash-offset [offset 0])
  (define p (pen-for cap 'miter 4 dash offset))
  (record! g (if p (vector 'stroke-line color width x0 y0 x1 y1 p) (vector 'stroke-line color width x0 y0 x1 y1))))
;; #f for what a stroke is when nothing is said. An odd number of lengths is gone through twice, as in SVG: each is once a dash and once a gap.
(define (pen-for cap join limit dash offset)
  (and (or dash (not (eq? cap 'butt)) (not (eq? join 'miter)) (not (= limit 4)))
       (pen cap join limit (and dash (if (odd? (length dash)) (append dash dash) dash)) (if dash offset 0))))
;; An outline of `width`, centered on the rectangle's edge (as a pen draws it).
(define (stroke-rect! g paint width x y w h) (record! g (vector 'stroke-rect paint width x y w h)))
(define (stroke-rounded-rect! g paint width x y w h radius) (record! g (vector 'stroke-rounded-rect paint width x y w h radius)))

;; Draws img with its top left at x, y; or, given #:part (list sx sy sw sh), only that rectangle of
;; it (in the image's own units), with that rectangle's top left at x, y. Given #:size (cons w h),
;; the image (or the part) is scaled, smoothly, to fill a w x h rectangle at x, y: a slide's picture,
;; a thumbnail.
(define (draw-image! g img x y #:part [part #f] #:size [size #f]) (record! g (vector 'image img x y part size)))
;; Draws all of img into the box (x y w h), scaled smoothly.
(define (draw-image-scaled! g img x y w h) (record! g (vector 'image-scaled img x y w h)))

;; The shadows a box with corners of `radius` throws, drawn under all of it, the last of the list first.
(define (draw-shadow! g shadows x y w h radius) (record! g (vector 'shadow shadows x y w h radius)))

;; Runs thunk with drawing clipped to the rectangle, inside any clip already in force.
(define (call-with-clip g x y w h thunk)
  (record-group! g (lambda (inner) (vector 'clip x y w h inner)) thunk))
;; Runs thunk with drawing clipped to `path` moved by (dx, dy), inside any clip already in force.
(define (call-with-clip-path g path dx dy thunk)
  (record-group! g (lambda (inner) (vector 'clip-path path dx dy inner)) thunk))
;; Runs thunk with the origin moved by (dx, dy).
(define (call-with-translation g dx dy thunk)
  (record-group! g (lambda (inner) (vector 'translate dx dy inner)) thunk))
;; Runs thunk with drawing turned by #:rotate degrees and scaled by #:scale, about (x, y). A pair scales x and y apart.
(define (call-with-transform g x y thunk #:rotate [degrees 0] #:scale [scale 1])
  (define-values (sx sy) (if (pair? scale) (values (car scale) (cdr scale)) (values scale scale)))
  (record-group! g (lambda (inner) (vector 'transform x y degrees sx sy inner)) thunk))
;; What thunk draws, as one picture laid on the surface at `alpha` (0 to 1). The rectangle x y w h must hold all of it.
(define (call-with-opacity g alpha x y w h thunk)
  (record-group! g (lambda (inner) (vector 'opacity alpha x y w h inner)) thunk))
;; What thunk draws, as one picture that shows at each place as much as what draw-mask draws there is opaque, or, by its lightness, light
;; and opaque. The rectangle x y w h must hold all of it: outside it nothing shows. A smoothing mode set before holds in both.
(define (call-with-mask g draw-mask x y w h thunk #:by [by 'alpha])
  (define outer (gfx-ops g))
  (set-gfx-ops! g '())
  (define mask (dynamic-wind void (lambda () (draw-mask) (reverse (gfx-ops g))) (lambda () (set-gfx-ops! g outer))))
  (record-group! g (lambda (inner) (vector 'mask by x y w h mask inner)) thunk))

;; What thunk draws, as one picture whose colours meet those under it by a mode, a name of CSS's mix-blend-mode. The rectangle must hold all of it.
(define (call-with-blend g mode x y w h thunk)
  (record-group! g (lambda (inner) (vector 'blend mode x y w h inner)) thunk))
;; What thunk draws in the rectangle x y w h, as a picture of it that is seen from the side: its corners go to the four places, each (cons x y).
;; Outside it nothing shows, nor at all when the places make no such picture, as four on a line do.
(define (call-with-corners g x y w h top-left top-right bottom-right bottom-left thunk)
  (record-group! g (lambda (inner) (vector 'corners x y w h top-left top-right bottom-right bottom-left inner)) thunk))

;; A dot of a size, in one colour, round each place: x and y in turn in an flvector, which is copied.
(define (draw-points! g color size places #:shape [shape 'round]) (record! g (vector 'points shape size color (flvector-copy places))))
;; Triangles whose places have a colour each, and between them what is between those. order: which places make each triangle, by their
;; numbers from 0 on, three for each; with #f they are taken as they come.
(define (draw-triangles! g places colors [order #f])
  (define n (quotient (flvector-length places) 2))
  (define (refuse message . more) (apply raise-arguments-error 'draw-triangles! message more))
  (unless (= n (vector-length colors)) (refuse "each place needs a colour" "places" n "colours" (vector-length colors)))
  (unless (zero? (remainder (if order (vector-length order) n) 3)) (refuse "a triangle has three places" "count" (if order (vector-length order) n)))
  (when order (for ([i (in-vector order)] #:unless (< i n)) (refuse "there is no such place" "number" i "places" n)))
  (record! g (vector 'triangles (flvector-copy places) (for/flvector #:length n ([c (in-vector colors)]) (color-word c))
                     (and order (for/flvector #:length (vector-length order) ([i (in-vector order)]) (->fl i))))))

;; ---- pictures and pages -----------------------------------------------------------------------

;; What draw draws on a surface of w x h units.
(define (list-of w h scale draw)
  (define g (gfx w h scale '() #f))
  (draw g)
  (reverse (gfx-ops g)))

;; What draw paints on a surface of w x h logical pixels, clear to begin with, as a picture.
(define (render-picture w h draw #:scale [scale 1])
  (define backend (current-drawing-backend))
  (define (pixels v) (inexact->exact (ceiling (* scale v))))
  (define f ((drawing-backend-make-frame backend) (pixels w) (pixels h) scale #t '()))
  ((drawing-backend-paint backend) f (list-of w h scale draw) '())
  ((drawing-backend-read-frame backend) f))

;; How many pixels a picture that is read may have, or #f for any number: a file of a few kilobytes can say that it has billions, and
;; four bytes are needed for each. It holds for the clipboard and a drag too (host/native/clip-parts.rkt).
(define current-picture-limit (make-parameter 100000000 #f 'current-picture-limit))
;; The picture in a file, a port or bytes, in PNG, JPEG, GIF or BMP; #f when what is there is none of these. A file that is
;; not there is an error, as for any other read. scale: how many of its pixels go to a logical one, or 'file for what the file says of it.
;; too-large: gives the answer for one that is over the limit, from its width and height.
(define (read-picture from #:scale [scale 1] #:too-large [too-large (lambda (wide high) #f)])
  (read-with (drawing-backend-read-picture (current-drawing-backend)) from scale too-large #f))
;; The same for a picture that a stranger may have made: current-picture-decoder reads it, when there is one. That is a procedure of a
;; file's bytes and the most pixels, or #f, that answers as a drawing backend's read-picture does (windows/picture-worker.rkt; #445).
(define current-picture-decoder
  (make-parameter #f (lambda (v)
                       (unless (or (not v) (and (procedure? v) (procedure-arity-includes? v 2))) (raise-argument-error 'current-picture-decoder "(or/c #f (procedure-arity-includes/c 2))" v))
                       v)
                  'current-picture-decoder))
(define (read-picture-apart from #:scale [scale 1] #:too-large [too-large (lambda (wide high) #f)])
  (define apart (current-picture-decoder))
  (read-with (or apart (drawing-backend-read-picture (current-drawing-backend))) from scale too-large (and apart #t)))
(define (read-with decode from scale too-large apart?)
  (define most (current-picture-limit))
  (define bs (cond [(bytes? from) from] [(input-port? from) (bytes-up-to from most)] [else (call-with-input-file from (lambda (in) (bytes-up-to in most)))]))
  (define p (and bs (decode bs most)))
  (cond [(pair? p) (too-large (car p) (cdr p))]
        [else (and p (picture-at-scale (if (regexp-match? #rx#"^\377\330\377" bs) (from-file p (if apart? 'apart (bytes->immutable-bytes bs))) p) (if (eq? scale 'file) (file-scale bs) scale)))]))
;; All that in has, or #f where that is more than a file of most pixels takes, with no packing and room for what else it says.
(define (bytes-up-to in most)
  (cond
    [(not most) (port->bytes in #:close? #f)]
    [else
     (define out (open-output-bytes))
     (define room (+ (* 4 most) 1048576))
     (copy-port (make-limited-input-port in (add1 room) #f) out)
     (cond [(<= (file-position out) room) (get-output-bytes out #t)]
           [else (log-warning "rally: a picture's file of more than ~a bytes was not read: current-picture-limit sets the limit" room) #f])]))
;; The bytes of a file that holds the picture, and says how many of its pixels go to a logical one.
(define (write-picture p [format 'png]) (with-file-scale ((drawing-backend-write-picture (current-drawing-backend)) p format) (picture-scale p)))

;; The bytes of a PDF whose pages are w x h points, 72 to the inch, each drawn by one procedure; a unit is a point.
(define (write-pdf w h #:title [title ""] #:author [author ""] #:subject [subject ""] #:language [language ""] #:created [created #f] #:modified [modified #f] . draws)
  (pdf-bytes (current-drawing-backend) (document-info title author subject language created modified) '() (for/list ([draw (in-list draws)]) (lambda () (pdf-page w h (list-of w h 1 draw))))))

;; ---- for Rally's own modules --------------------------------------------------------------------
;; The root, the hosts, text-layout.rkt and runtime/display-list.rkt, never an application.
(module+ recording
  (provide
   (contract-out
    [make-gfx (->* (size/c size/c size/c) (#:marking (or/c #f marking?)) gfx?)]
    [gfx-marking (-> gfx? (or/c #f marking?))]
    [draw-marked! (->* (gfx? any/c (or/c symbol?) (-> any)) (#:alt (or/c #f string?) #:columns exact-positive-integer? #:rows exact-positive-integer? #:scope (or/c #f 'column 'row) #:leaf? boolean?) any)]
    [draw-as! (-> gfx? part? (-> any) any)]
    [draw-decoration! (-> gfx? (-> any) any)]
    [draw-in-parts! (-> gfx? (listof (cons/c exact-nonnegative-integer? (or/c #f part?))) (-> any) any)]
    [draw-link! (-> gfx? real? real? dim/c dim/c string? void?)]
    [parts-drawn (-> list? (listof part?))]
    [bare-text? (-> list? boolean?)]
    [blank? (-> list? boolean?)]
    [recording-gfx (-> gfx? gfx?)]
    [measure-gfx (-> gfx?)]
    [recorded (-> gfx? list?)]
    [draw-list! (-> gfx? list? real? real? void?)]
    [draw-shaped-text! (-> gfx? shaped-text? (or/c #f exact-nonnegative-integer?) real? real? (or/c #f rgba?) void?)]
    [struct layer-keeper ([version exact-nonnegative-integer?] [ops list?] [box rect?])]
    [draw-layer! (-> gfx? (or/c #f layer-keeper?) exact-nonnegative-integer? (listof filter-value?) (or/c #f vector?) real? real? dim/c dim/c list? void?)]
    [draw-clear! (-> gfx? real? real? real? real? void?)]
    [draw-glass! (-> gfx? real? real? real? real? dim/c dim/c dim/c color/c void?)]))
  (define (make-gfx w h scale #:marking [m #f]) (gfx w h scale '() m))
  ;; An empty surface that measures as `over` does.
  (define (recording-gfx over) (struct-copy gfx over [ops '()]))
  ;; One for reading what is drawn where there is no window.
  (define (measure-gfx) (gfx 1 1 1 '() #f))
  ;; What was drawn, oldest first.
  (define (recorded g) (reverse (gfx-ops g)))
  ;; What thunk draws belongs to a part, the one with this key in the part that is drawn now (page-structure.rkt), or to that one where it is a leaf.
  ;; On a surface without a marking it is only drawn.
  (define (draw-marked! g key kind thunk #:alt [alt #f] #:columns [columns 1] #:rows [rows 1] #:scope [scope #f] #:leaf? [leaf? #f])
    (define m (gfx-marking g))
    (define now (and m (marking-now m)))
    (cond [(or (not m) (and now (part-leaf? now))) (thunk)]
          [else (define p (marking-part! m key kind #:alt alt #:columns columns #:rows rows #:scope scope #:leaf? leaf?))
                (draw-as! g p thunk)]))
  ;; The same with a part that there is, on a surface with a marking.
  (define (draw-as! g p thunk)
    ;; what these have in them is parts, and nothing that is drawn, which is then decoration
    (define (draw) (if (memq (part-kind p) '(L LI Table TR)) (draw-decoration! g thunk) (thunk)))
    (record-group! g (lambda (inner) (unless (blank? inner) (set-part-empty?! p #f)) (vector 'part p inner)) (lambda () (call-in-part (gfx-marking g) p draw))))
  ;; What thunk draws is decoration, but for the parts in it: a ground, a line, a header that stands on every page.
  (define (draw-decoration! g thunk)
    (if (gfx-marking g) (record-group! g (lambda (inner) (vector 'part 'decoration inner)) thunk) (thunk)))
  ;; Of the text that thunk draws the letters from each place on, a character of the shaped text, belong to the part beside it, or for #f to the
  ;; one around: for a link in a paragraph. The places rise.
  (define (draw-in-parts! g parts thunk)
    (if (and (gfx-marking g) (pair? parts)) (record-group! g (lambda (inner) (vector 'letters parts inner)) thunk) (thunk)))
  ;; The box goes to an address, which belongs to the part that is drawn now.
  (define (draw-link! g x y w h address) (when (gfx-marking g) (record! g (vector 'link x y w h address))))
  ;; The parts that a list draws something of, in its order; one may be there more than once.
  (define (parts-drawn ops)
    (append* (for/list ([op (in-list ops)])
               (case (vector-ref op 0)
                 [(part) (define more (parts-drawn (vector-ref op 2)))
                         (if (eq? (vector-ref op 1) 'decoration) more (cons (vector-ref op 1) more))]
                 [(letters) (append (filter values (map cdr (vector-ref op 1))) (parts-drawn (vector-ref op 2)))]
                 [else (parts-drawn (inside op))]))))
  ;; Whether nothing is drawn by a list, though it may tell of parts that stand elsewhere too, or are empty.
  (define (blank? ops)
    (for/and ([op (in-list ops)])
      (case (vector-ref op 0) [(smoothing) #t] [(text) (andmap (lambda (r) (string=? (styled-run-text r) "")) (shaped-text-runs (vector-ref op 1)))] [(clip translate transform clip-path opacity mask blend corners part letters) (blank? (inside op))] [else #f])))
  ;; Whether a list draws text and has no part.
  (define (bare-text? ops) (and (draws-text? ops) (null? (parts-drawn ops))))
  (define (draws-text? ops) (for/or ([op (in-list ops)]) (or (eq? (vector-ref op 0) 'text) (draws-text? (inside op)))))
  ;; the list in an operation that groups others
  (define (inside op)
    (case (vector-ref op 0)
      [(clip translate transform clip-path opacity mask blend corners layer part letters) (vector-ref op (sub1 (vector-length op)))]
      [else '()]))
  ;; Draws a list again with its origin at x, y. The list is shared, not copied.
  (define (draw-list! g ops x y) (record! g (vector 'translate x y ops)))
  ;; Draws shaped text with its top left at x, y, or one line of it, by its number, with the left end of its baseline
  ;; there. ink: the colour of its runs that have none of their own.
  (define (draw-shaped-text! g text line x y ink) (record! g (vector 'text text line x y ink)))
  ;; What is under the rounded box so far, blurred (sigma, in units) with its colours stronger or weaker (saturation, 1 for as
  ;; they are), and tint over it. A backend without the feature blur lays only the tint.
  ;; What ops draw, all of it in the box, as one picture: filters (effect.rkt's that change a picture) are laid on it, and matrix,
  ;; #f for none, moves it. keeper: #f, or what stands for this picture from frame to frame, so that a backend may keep it
  ;; and draw ops again only when the version is another. The backend lets go of the picture when nothing holds the keeper.
  (define (draw-layer! g keeper version filters matrix x y w h ops)
    (record! g (vector 'layer keeper version filters matrix x y w h ops)))
  (struct layer-keeper ([version #:mutable] [ops #:mutable] [box #:mutable]))
  ;; Makes the box transparent, whatever was drawn there: for what the system lays behind the window. Only a backend with the
  ;; feature clear can do it in a frame that is not transparent.
  (define (draw-clear! g x y w h) (record! g (vector 'clear x y w h)))
  (define (draw-glass! g x y w h radius sigma saturation tint) (record! g (vector 'glass x y w h radius sigma saturation tint))))

(module+ test
  (require rackunit)
  ;; #:size scales the image to fill the rectangle: a 2x2 red image drawn into 8x8 covers the corner pixels
  (define red (render-picture 2 2 (lambda (g) (fill-rect! g "red" 0 0 2 2))))
  ;; the pixel at x, y of 10 x 10 white ones that draw has drawn on
  (define (pixel x y draw)
    (define-values (w h bs) (picture-pixels (render-picture 10 10 (lambda (g) (fill-rect! g "white" 0 0 10 10) (draw g)))))
    (define i (* 4 (+ x (* y w))))
    (list (bytes-ref bs i) (bytes-ref bs (+ i 1)) (bytes-ref bs (+ i 2))))
  (define (stretched g) (draw-image! g red 1 1 #:size (cons 8 8)))
  ;; smoothing blends the edges; the inside is the image's color, well past its own 2x2
  (check-equal? (pixel 5 5 stretched) '(255 0 0))
  (check-true (< (cadr (pixel 3 6 stretched)) 128))
  (check-true (> (cadr (pixel 9 9 stretched)) 128))
  ;; a colour in digits is that colour, and one that lets the ground through is mixed with it
  (check-equal? (pixel 5 5 (lambda (g) (fill-rect! g "#204060" 0 0 10 10))) '(32 64 96))
  (check-true (< 120 (car (pixel 5 5 (lambda (g) (fill-rect! g "#80000000" 0 0 10 10)))) 135))
  (check-equal? (pixel 6 5 (lambda (g) (stroke-rect! g "#FF0000" 4 5 5 10 10))) '(255 0 0))
  ;; a picture is what was drawn, comes back from a file as it was, and is not mistaken for another kind of file
  (define-values (w h pixels) (picture-pixels red))
  (check-equal? (list w h (subbytes pixels 0 4)) (list 2 2 (bytes 255 0 0 255)))
  (check-equal? (read-picture (write-picture red)) red)
  (define half (render-picture 3 2 #:scale 2 (lambda (g) (fill-rect! g "#80204060" 0 0 1 2))))
  (check-equal? (read-picture (write-picture half) #:scale 2) half)
  (check-false (read-picture #"not a picture")))
