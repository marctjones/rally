#lang racket/base
;; What a window or a popup shows (layer 3, Linux only): its last frame as strips across it, one above another, each a node of what GTK draws (rally #709).
;;
;; GTK compares what a widget draws now with what it drew before, and draws again what differs. All of a drawing area's own drawing counts as one
;; thing, so for a letter GTK drew the whole window again: 10 ms in a large one. Here a frame changes only the strips that its damage touches. The others
;; are the nodes that GTK had before, so it leaves them. They are of Cairo's kind, for that is what draws here (docs/DESIGN.md): of a texture GTK would make
;; another copy each time it draws anything, whether or not it is in the part that changed.
;;
;; The driver draws on the memory that the strips are read from (rally #765), so a frame is not copied. A node reads its pixels when GTK draws it. GTK draws
;; on the thread that draws the frames, and a part that no frame has shown yet is not drawn by GTK before that frame's strips are there, for nothing asks for it.
;;
;;   (new-strips opaque?)               of a drawing area of our own, which GTK is told to draw when a frame comes; strips-area is that widget
;;   (strips-pixels! st wide high)      memory for a frame of that many pixels to be drawn on: (cons pointer stride). It takes the place of what was given before,
;;                                      which nobody may use again; what GTK shows stays as it was until the next show-frame!
;;   (show-frame! st frame damage)      shows the part of the frame that damage touches, in points, and all of it when its size is new. A frame on other memory is copied
;;   (drop-strips! st)                  lets go of them, and draws no more. -> a procedure that frees the memory, once nobody draws on a frame there. Without
;;                                      it, that goes when no frame has it
;; A frame on the graphics card (gl.rkt) is no strips: it is one texture, and GTK is told what of it is new (GdkGLTextureBuilder). show-frame! then answers #f when
;; the card was lost.
;;
;;   (strips-wide st) (strips-high st) (strips-scale st)   of the last frame, in pixels; 0, 0 and 1 before the first
;;   (strips-draw-times st)             ms that GTK's calls for the drawing took, newest first, the last 240
;;   (strip-points scale)               how many points high a strip is
(require ffi/unsafe ffi/unsafe/alloc ffi/unsafe/atomic racket/list racket/math "ffi.rkt" "../native/callback.rkt" "../../base/geom.rkt"
         (only-in "../../drawing/drawing-backend.rkt" frame-wide frame-high frame-scale frame-pointer frame-stride)
         (only-in "../../drawing/card.rkt" card-texture offered-card card-own texture-name texture-fence texture-done texture-held))
(provide new-strips strips? strips-area strips-pixels! show-frame! drop-strips! strips-wide strips-high strips-scale strips-draw-times strips-nodes strip-points)

;; opaque?: whether nothing shows through, which Cairo then need not mix. memory: what frames are drawn on, a pointer, or #f, and room: its bytes. surface: Cairo's name for
;; the frame that is on it, or #f before it was shown. nodes: a vector, first the uppermost; each is ours, and GTK's too for as long as it shows it
(struct strips (area opaque? [memory #:mutable] [room #:mutable] [surface #:mutable] [nodes #:mutable] [wide #:mutable] [high #:mutable] [scale #:mutable] [draw-times #:mutable]
                [texture #:auto #:mutable])   ; GTK's, of the last frame when that was on the graphics card, or #f. Ours, and GTK's too for as long as it shows it
  #:auto-value #f #:authentic)

(define (new-strips opaque?)
  (define area (g_object_new (area-type)))
  (define st (strips area opaque? #f 0 #f (vector) 0 0 1 '()))
  (hash-set! by-area (address area) st)
  st)
(define (drop-strips! st)
  (hash-remove! by-area (address (strips-area st)))
  (vector-for-each* gsk_render_node_unref (strips-nodes st))
  (set-strips-nodes! st (vector))
  (drop-texture! st)
  (drop-surface! st)
  (define memory (strips-memory st))
  (set-strips-memory! st #f)
  (set-strips-room! st 0)
  (lambda () (when memory (free-memory memory))))
;; Before anything else is written there: nodes that GTK still has are given a copy by Cairo as the surface goes.
(define (drop-surface! st)
  (when (strips-surface st)
    (cairo_surface_destroy (strips-surface st))
    (set-strips-surface! st #f)))
(define (vector-for-each* proc v) (for ([x (in-vector v)]) (proc x)))

;; A strip's edge lies on a whole point and on a whole pixel, so that two meet without a seam at any scale: a desktop's are 120ths (Wayland's
;; fractional scales). At least 64 pixels: a line of text touches one or two.
(define (strip-points scale)
  (define whole (denominator (/ (exact-round (* scale 120)) 120)))
  (* whole (exact-ceiling (/ 64 scale whole))))
(define (strip-pixels scale) (max 1 (exact-round (* scale (strip-points scale)))))

;; Memory outside of Racket's, which no collection moves (#696). It goes with the last that holds its pointer, a frame perhaps, and at once when other memory takes its place.
(define free-memory ((deallocator) free))
(define make-memory ((allocator free-memory) (lambda (size) (malloc size 'raw))))
(define (strips-pixels! st wide high)
  (define stride (* 4 wide)) (define size (* stride high)) (define room (strips-room st))
  (start-atomic)
  (drop-surface! st)
  (unless (<= size room (* 2 size))
    ;; one that follows another may be followed by a larger one, as when a window's edge is dragged
    (define more (if (zero? room) size (+ size (quotient size 8))))
    (when (strips-memory st) (free-memory (strips-memory st)))
    (set-strips-memory! st #f)
    (set-strips-room! st 0)
    (set-strips-memory! st (make-memory more))
    (set-strips-room! st more))
  (end-atomic)
  (cons (strips-memory st) stride))

(define (show-frame! st f damage)
  (cond [(frame-stride f)
         (drop-texture! st)
         (show-pixels! st f damage)
         #t]
        [else (show-texture! st f damage)]))

(define (drop-texture! st)
  (when (strips-texture st)
    (g_object_unref (strips-texture st))
    (set-strips-texture! st #f)))
;; The texture goes to GTK with what has changed since the one before, so GTK draws only that part of the window again.
(define (show-texture! st f damage)
  (define s (frame-scale f)) (define wide (frame-wide f)) (define high (frame-high f))
  (define old (and (= wide (strips-wide st)) (= high (strips-high st)) (= s (strips-scale st)) (strips-texture st)))
  (define rects
    (if old
        (for*/list ([d (in-list damage)]
                    [r (in-value (vector (max 0 (exact-floor (* s (rect-x d)))) (max 0 (exact-floor (* s (rect-y d))))
                                         (min wide (exact-ceiling (* s (rect-right d)))) (min high (exact-ceiling (* s (rect-bottom d))))))]
                    #:when (and (< (vector-ref r 0) (vector-ref r 2)) (< (vector-ref r 1) (vector-ref r 3))))
          r)
        (list (vector 0 0 wide high))))
  (call-as-atomic
   (lambda ()
     (define t (card-texture f rects))
     (define new (and t (gtk-texture t wide high old rects)))
     (when new
       ;; what was shown from memory is not needed any more
       (vector-for-each* gsk_render_node_unref (strips-nodes st))
       (set-strips-nodes! st (vector))
       (drop-surface! st)
       (drop-texture! st)
       (set-strips-texture! st new)
       (set-strips-wide! st wide) (set-strips-high! st high) (set-strips-scale! st s)
       (gtk_widget_queue_draw (strips-area st)))
     (and new #t))))
(define (gtk-texture t wide high old rects)
  (define b (gdk_gl_texture_builder_new))
  (gdk_gl_texture_builder_set_context b (card-own (offered-card)))
  (gdk_gl_texture_builder_set_id b (texture-name t))
  (gdk_gl_texture_builder_set_width b wide)
  (gdk_gl_texture_builder_set_height b high)
  (gdk_gl_texture_builder_set_sync b (texture-fence t))
  (when old
    (define region (cairo_region_create))
    (define box (malloc 4 _int 'atomic-interior))
    (for ([r (in-list rects)])
      (define-values (left top right bottom) (vector->values r))
      (for ([v (in-list (list left top (- right left) (- bottom top)))] [i (in-naturals)]) (ptr-set! box _int i v))
      (cairo_region_union_rectangle region box))
    (gdk_gl_texture_builder_set_update_texture b old)
    (gdk_gl_texture_builder_set_update_region b region)
    (cairo_region_destroy region))
  (begin0 (gdk_gl_texture_builder_build b (texture-done t) (texture-held t))
          (g_object_unref b)))

(define (show-pixels! st f damage)
  (define s (frame-scale f)) (define wide (frame-wide f)) (define high (frame-high f))
  (define each (strip-pixels s))
  (start-atomic)
  (define theirs? (not (eq? (frame-pointer f) (strips-memory st))))
  (when (and theirs? (not (and (strips-surface st) (= wide (strips-wide st)) (= high (strips-high st))))) (strips-pixels! st wide high))
  (define whole? (not (and (strips-surface st) (= wide (strips-wide st)) (= high (strips-high st)) (= s (strips-scale st)))))
  (when whole?
    (drop-surface! st)
    (set-strips-surface! st (cairo_image_surface_create_for_data (strips-memory st) (if (strips-opaque? st) CAIRO_FORMAT_RGB24 CAIRO_FORMAT_ARGB32) wide high (* 4 wide)))
    (vector-for-each* gsk_render_node_unref (strips-nodes st))
    (set-strips-nodes! st (make-vector (exact-ceiling (/ high each)) #f))
    (set-strips-wide! st wide) (set-strips-high! st high) (set-strips-scale! st s))
  (define nodes (strips-nodes st))
  (define rows (for/list ([d (in-list damage)]) (cons (exact-floor (* (rect-y d) s)) (exact-ceiling (* (rect-bottom d) s)))))
  (for ([old (in-vector nodes)] [i (in-naturals)])
    (define from (* i each)) (define to (min high (+ from each)))
    (when (or whole? (for/or ([r (in-list rows)]) (and (< (car r) to) (> (cdr r) from))))
      (when theirs? (copy-rows! f (strips-memory st) from to))
      (vector-set! nodes i (node-of (strips-surface st) wide from to s))
      (when old (gsk_render_node_unref old))))
  (gtk_widget_queue_draw (strips-area st))
  (end-atomic))
;; The frame's address is given for the one call that copies from it: before Racket 9.4 a collection moves memory of 2 MB and more (#696).
(define (copy-rows! f to-pixels from to)
  (define row (* 4 (frame-wide f))) (define stride (frame-stride f))
  (if (= stride row)
      (memcpy to-pixels (* from row) (frame-pointer f) (* from row) (* (- to from) row))
      (for ([y (in-range from to)]) (memcpy to-pixels (* y row) (frame-pointer f) (* y stride) row))))
;; Rows of the surface. The node reads them when it is drawn. Cairo must not be told that they change: it would first make a copy of the whole surface for the nodes.
(define (node-of surface wide from to s)
  (define node (gsk_cairo_node_new (map real->double-flonum (list 0 (/ from s) (/ wide s) (/ (- to from) s)))))
  (define cr (gsk_cairo_node_get_draw_context node))
  (cairo_scale cr (/ 1.0 s) (/ 1.0 s))
  (cairo_set_source_surface cr surface 0.0 0.0)
  (cairo_paint cr)
  (cairo_destroy cr)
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
    (when (strips-texture st)
      (define s (strips-scale st))
      (gtk_snapshot_append_texture snapshot (strips-texture st) (map real->double-flonum (list 0 0 (/ (strips-wide st) s) (/ (strips-high st) s)))))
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
