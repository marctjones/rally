#lang racket/base
;; What a window or a popup shows (layer 3, Linux only): its last frame as strips across it, one above another, each a node of what GTK draws (rally #709).
;;
;; GTK compares what a widget draws now with what it drew before, and draws again what differs. All of a drawing area's own drawing counts as one
;; thing, so for a letter GTK drew the whole window again: 10 ms in a large one. Here a frame changes only the strips that its damage touches. The others
;; are the nodes that GTK had before, so it leaves them. They are of Cairo's kind, for that is what draws here (docs/DESIGN.md): of a texture GTK would make
;; another copy each time it draws anything, whether or not it is in the part that changed.
;;
;;   (new-strips opaque?)               of a drawing area of our own, which GTK is told to draw when a frame comes; strips-area is that widget
;;   (show-frame! st frame damage)      keeps the part of the frame that damage touches, in points, and all of it when its size is new
;;   (drop-strips! st)                  lets go of them, and draws no more
;;   (strips-wide st) (strips-high st) (strips-scale st)   of the last frame, in pixels; 0, 0 and 1 before the first
;;   (strips-draw-times st)             ms that GTK's calls for the drawing took, newest first, the last 240
;;   (strip-points scale)               how many points high a strip is
(require ffi/unsafe ffi/unsafe/atomic racket/list racket/math "ffi.rkt" "../native/callback.rkt" "../../base/geom.rkt"
         (only-in "../../drawing/drawing-backend.rkt" frame-wide frame-high frame-scale frame-pointer frame-stride))
(provide new-strips strips? strips-area show-frame! drop-strips! strips-wide strips-high strips-scale strips-draw-times strips-nodes strip-points)

;; opaque?: whether nothing shows through, which Cairo then need not mix. nodes: a vector, first the uppermost; each is ours, and GTK's too for as long as it shows it
(struct strips (area opaque? [nodes #:mutable] [wide #:mutable] [high #:mutable] [scale #:mutable] [draw-times #:mutable]) #:authentic)

(define (new-strips opaque?)
  (define area (g_object_new (area-type)))
  (define st (strips area opaque? (vector) 0 0 1 '()))
  (hash-set! by-area (address area) st)
  st)
(define (drop-strips! st)
  (hash-remove! by-area (address (strips-area st)))
  (vector-for-each* gsk_render_node_unref (strips-nodes st))
  (set-strips-nodes! st (vector)))
(define (vector-for-each* proc v) (for ([x (in-vector v)]) (proc x)))

;; A strip's edge lies on a whole point and on a whole pixel, so that two meet without a seam at any scale: a desktop's are 120ths (Wayland's
;; fractional scales). At least 64 pixels: a line of text touches one or two.
(define (strip-points scale)
  (define whole (denominator (/ (exact-round (* scale 120)) 120)))
  (* whole (exact-ceiling (/ 64 scale whole))))
(define (strip-pixels scale) (max 1 (exact-round (* scale (strip-points scale)))))

(define (show-frame! st f damage)
  (define s (frame-scale f)) (define wide (frame-wide f)) (define high (frame-high f))
  (define each (strip-pixels s))
  (start-atomic)
  (define whole? (not (and (= wide (strips-wide st)) (= high (strips-high st)) (= s (strips-scale st)) (positive? (vector-length (strips-nodes st))))))
  (when whole?
    (vector-for-each* gsk_render_node_unref (strips-nodes st))
    (set-strips-nodes! st (make-vector (exact-ceiling (/ high each)) #f))
    (set-strips-wide! st wide) (set-strips-high! st high) (set-strips-scale! st s))
  (define nodes (strips-nodes st))
  (define rows (for/list ([d (in-list damage)]) (cons (exact-floor (* (rect-y d) s)) (exact-ceiling (* (rect-bottom d) s)))))
  (for ([old (in-vector nodes)] [i (in-naturals)])
    (define from (* i each)) (define to (min high (+ from each)))
    (when (or whole? (for/or ([r (in-list rows)]) (and (< (car r) to) (> (cdr r) from))))
      (vector-set! nodes i (node-of f from to (strips-opaque? st)))
      (when old (gsk_render_node_unref old))))
  (gtk_widget_queue_draw (strips-area st))
  (end-atomic))
;; The rows of the frame, as pixels of Cairo's own that the node has and nobody writes to again. The frame's address is given for the one call that copies
;; from it: before Racket 9.4 a collection moves memory of 2 MB and more (#696).
(define (node-of f from to opaque?)
  (define s (frame-scale f)) (define wide (frame-wide f)) (define high (- to from))
  (define pixels (cairo_image_surface_create (if opaque? CAIRO_FORMAT_RGB24 CAIRO_FORMAT_ARGB32) wide high))
  (define stride (frame-stride f)) (define row (cairo_image_surface_get_stride pixels))
  (cairo_surface_flush pixels)
  (define to-pixels (cairo_image_surface_get_data pixels))
  (if (= stride row)
      (memcpy to-pixels 0 (frame-pointer f) (* from stride) (* high row))
      (for ([y (in-range high)]) (memcpy to-pixels (* y row) (frame-pointer f) (* (+ from y) stride) (* 4 wide))))
  (cairo_surface_mark_dirty pixels)
  (define node (gsk_cairo_node_new (map real->double-flonum (list 0 (/ from s) (/ wide s) (/ high s)))))
  (define cr (gsk_cairo_node_get_draw_context node))
  (cairo_scale cr (/ 1.0 s) (/ 1.0 s))
  (cairo_set_source_surface cr pixels 0.0 (real->double-flonum from))
  (cairo_paint cr)
  (cairo_destroy cr)
  (cairo_surface_destroy pixels)
  node)

;; ---- the widget -------------------------------------------------------------------------------------------

;; GTK has no signal for this: a widget draws itself by its class's snapshot function. So the areas are of a class of our own, a GtkDrawingArea in all else.
(define by-area (make-hasheqv))        ; address -> strips
(define (address p) (cast p _pointer _intptr))
(define (draw! area snapshot)
  (define st (hash-ref by-area (address area) #f))
  (when st
    (define t0 (current-inexact-milliseconds))
    (for ([n (in-vector (strips-nodes st))]) (gtk_snapshot_append_node snapshot n))
    (define times (cons (- (current-inexact-milliseconds) t0) (strips-draw-times st)))
    (set-strips-draw-times! st (if (> (length times) 240) (take times 240) times))))

(define draw-pointer (foreign-callback draw! (callback-type (_fun _pointer _pointer -> _void) (void))))
(define set-up-pointer
  (foreign-callback (lambda (class _data) (ptr-set! class _fpointer 'abs snapshot-at draw-pointer)) (callback-type (_fun _pointer _pointer -> _void) (void))))
;; Where GtkWidgetClass has it, which holds for all of GTK 4: after GObjectClass, 17 words, it is the 24th function.
(define snapshot-at (* (+ 17 23) (ctype-sizeof _pointer)))
(define made-type #f)
(define (area-type)
  (unless made-type
    (define parent (gtk_drawing_area_get_type))
    (define-values (class-size instance-size) (g_type_query parent))
    ;; a name is taken for as long as the process runs, and another instance of this module may have made its own
    (define name (for/first ([i (in-naturals 1)] #:when (zero? (g_type_from_name (format "RallyArea~a" i)))) (format "RallyArea~a" i)))
    (set! made-type (g_type_register_static_simple parent name class-size set-up-pointer instance-size #f 0)))
  made-type)
