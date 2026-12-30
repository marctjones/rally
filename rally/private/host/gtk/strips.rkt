#lang racket/base
;; What a window or a popup shows (layer 3, Linux only): its last frame as strips across it, each a texture, one above another (rally #709).
;;
;; GTK compares what a widget draws now with what it drew before, and draws again what differs. All of a drawing area's own drawing counts as one
;; thing, so for a letter GTK drew the whole window again: 10 ms in a large one. Here a frame changes only the strips that its damage touches. The others
;; are the textures that GTK had before, so it leaves them.
;;
;;   (new-strips)                       of a drawing area of our own, which GTK is told to draw when a frame comes; strips-area is that widget
;;   (show-frame! st frame damage)      keeps the part of the frame that damage touches, in points, and all of it when its size is new
;;   (drop-strips! st)                  lets go of them, and draws no more
;;   (strips-wide st) (strips-high st) (strips-scale st)   of the last frame, in pixels; 0, 0 and 1 before the first
;;   (strips-draw-times st)             ms that GTK's calls for the drawing took, newest first, the last 240
;;   (strip-points scale)               how many points high a strip is
(require ffi/unsafe ffi/unsafe/atomic racket/list racket/math "ffi.rkt" "../native/callback.rkt" "../../base/geom.rkt"
         (only-in "../../drawing/drawing-backend.rkt" frame-wide frame-high frame-scale frame-pointer frame-stride))
(provide new-strips strips? strips-area show-frame! drop-strips! strips-wide strips-high strips-scale strips-draw-times strips-textures strip-points)

;; textures: a vector, first the uppermost; each is ours, and GTK's too for as long as it shows it
(struct strips (area [textures #:mutable] [wide #:mutable] [high #:mutable] [scale #:mutable] [draw-times #:mutable]) #:authentic)

(define (new-strips)
  (define area (g_object_new (area-type)))
  (define st (strips area (vector) 0 0 1 '()))
  (hash-set! by-area (address area) st)
  st)
(define (drop-strips! st)
  (hash-remove! by-area (address (strips-area st)))
  (vector-for-each* g_object_unref (strips-textures st))
  (set-strips-textures! st (vector)))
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
  (define whole? (not (and (= wide (strips-wide st)) (= high (strips-high st)) (= s (strips-scale st)) (positive? (vector-length (strips-textures st))))))
  (when whole?
    (vector-for-each* g_object_unref (strips-textures st))
    (set-strips-textures! st (make-vector (exact-ceiling (/ high each)) #f))
    (set-strips-wide! st wide) (set-strips-high! st high) (set-strips-scale! st s))
  (define textures (strips-textures st))
  (define rows (for/list ([d (in-list damage)]) (cons (exact-floor (* (rect-y d) s)) (exact-ceiling (* (rect-bottom d) s)))))
  (for ([old (in-vector textures)] [i (in-naturals)])
    (define from (* i each)) (define to (min high (+ from each)))
    (when (or whole? (for/or ([r (in-list rows)]) (and (< (car r) to) (> (cdr r) from))))
      (vector-set! textures i (texture-of f from to))
      (when old (g_object_unref old))))
  (gtk_widget_queue_draw (strips-area st))
  (end-atomic))
;; The frame's address is given for the one call that copies from it: before Racket 9.4 a collection moves memory of 2 MB and more (#696).
(define (texture-of f from to)
  (define stride (frame-stride f))
  (define bytes (g_bytes_new (ptr-add (frame-pointer f) (* from stride)) (* (- to from) stride)))
  (begin0 (gdk_memory_texture_new (frame-wide f) (- to from) GDK_MEMORY_DEFAULT bytes stride)
          (g_bytes_unref bytes)))

;; ---- the widget -------------------------------------------------------------------------------------------

;; GTK has no signal for this: a widget draws itself by its class's snapshot function. So the areas are of a class of our own, a GtkDrawingArea in all else.
(define by-area (make-hasheqv))        ; address -> strips
(define (address p) (cast p _pointer _intptr))
(define (draw! area snapshot)
  (define st (hash-ref by-area (address area) #f))
  (when st
    (define t0 (current-inexact-milliseconds))
    (define s (strips-scale st))
    (define wide (/ (strips-wide st) s)) (define each (strip-pixels s))
    (for ([t (in-vector (strips-textures st))] [i (in-naturals)])
      (define y (* i each))
      (gtk_snapshot_append_texture snapshot t (map real->double-flonum (list 0 (/ y s) wide (/ (min each (- (strips-high st) y)) s)))))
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
