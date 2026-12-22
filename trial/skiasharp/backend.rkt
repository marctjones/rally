#lang racket/base
;; TRIAL: a drawing backend for Rally (private/drawing-backend.rkt) that is SkiaSharp's native library: each drawing step is one or
;; more calls from Racket into C. What native/rally-skia/src/frame.rs does in Rust, this does in Racket, step for step.
;;   sharp-backend
;;   (play-list c ops scale)            the same list on any canvas: one that only counts, a recording, a texture
;;   (record ops w h)  (paint-picture f p)   the list as a recorded picture, and that on a frame in one call
;;   (open-metal! device queue)  (paint-texture! t w h scale draw wait?)   (draw canvas) on a MTLTexture
;; Left out: layers that are kept from frame to frame (operation 17 draws its content every time).
(require racket/list racket/string "ffi.rkt" "text.rkt" "../../color.rkt" "../../effect.rkt" "../../geom.rkt" "../../paint.rkt" "../../path.rkt" "../../picture.rkt" (submod "../../picture.rkt" stored)
         "../../private/drawing-backend.rkt" "../../private/shaped-text.rkt")
(provide sharp-backend play-list record paint-picture open-metal! paint-texture!)

(define box (raw 16)) (define box2 (raw 16)) (define info (raw 24)) (define matrix (raw 64)) (define round-box (sk_rrect_new)) (define irect (raw 16)) (define rec (raw 32))
(define linear (raw 24)) (memset linear 0 24) (ptr-set! linear _int32 4 1)       ; max aniso, use cubic, B, C, linear filter, no mipmaps
(define-syntax-rule (fl v) (real->double-flonum v))
(define (box! p x y w h) (put-floats! p (fl x) (fl y) (fl (+ x (max 0 w))) (fl (+ y (max 0 h)))) p)

;; One paint for everything; what it is set to is remembered, so that a call that would change nothing is not made.
(define paint (sk_paint_new))
(define now-color #xFF000000) (define now-aa #f) (define now-style 0) (define now-width 0.0)
(define (plain! color aa) (style! 0) (color! color) (aa! aa))
(define (color! c) (unless (eqv? c now-color) (sk_paint_set_color paint c) (set! now-color c)))
(define (aa! on) (unless (eq? on now-aa) (sk_paint_set_antialias paint on) (set! now-aa on)))
(define (style! s) (unless (eq? s now-style) (sk_paint_set_style paint s) (set! now-style s)))
(define (pen! w) (style! 1) (unless (eqv? w now-width) (sk_paint_set_stroke_width paint (fl w)) (set! now-width w)))
;; Draws with a paint value, a colour or a gradient over the box; a gradient's shader is let go of after it
(define (with-paint p x y w h draw)
  (cond
    [(or (linear-gradient? p) (radial-gradient? p))
     (define stops (gradient-stops p)) (define n (length stops))
     (define colors (malloc (* 4 n) 'atomic-interior)) (define places (malloc (* 4 n) 'atomic-interior))
     (for ([s (in-list stops)] [i (in-naturals)]) (ptr-set! colors _uint32 i (color-word (cdr s))) (ptr-set! places _float i (fl (car s))))
     (define shader
       (cond
         [(linear-gradient? p)
          (define from (linear-gradient-from p))
          (define-values (x0 dx) (case from [(left top-left bottom-left) (values x w)] [(right top-right bottom-right) (values (+ x w) (- w))] [else (values x 0)]))
          (define-values (y0 dy) (case from [(top top-left top-right) (values y h)] [(bottom bottom-left bottom-right) (values (+ y h) (- h))] [else (values y 0)]))
          (define across (sqrt (+ (* dx dx) (* dy dy))))
          (define part (if (and (linear-gradient-length p) (> across 0)) (/ (linear-gradient-length p) across) 1))
          (put-floats! box2 (fl x0) (fl y0) (fl (+ x0 (* part dx))) (fl (+ y0 (* part dy))))
          (sk_shader_new_linear_gradient box2 colors places n 0 #f)]
         [else
          (define center (radial-gradient-center p))
          (put-floats! box2 (fl (+ x (* w (car center)))) (fl (+ y (* h (cdr center)))))
          (sk_shader_new_radial_gradient box2 (fl (* (max w h) (radial-gradient-radius p))) colors places n 0 #f)]))
     (color! (if shader #xFF000000 (color-word (cdr (last stops)))))
     (when shader (sk_paint_set_shader paint shader))
     (draw)
     (when shader (sk_paint_set_shader paint #f) (sk_shader_unref shader))]
    [else (color! (color-word p)) (draw)]))

(define (corner radius w h) (if (negative? radius) (* (- radius) (min w h)) radius))
;; paper?: a page of a PDF. gpu?: blur at full size. surface: what c draws on, for glass in memory
(struct target (canvas scale paper? gpu? surface))

(define (play-list c ops scale #:paper? [paper? #f] #:gpu? [gpu? #f] #:surface [surface #f])
  (sk_canvas_save c)
  (sk_canvas_scale c (fl scale) (fl scale))
  (play (target c (fl scale) paper? gpu? surface) ops 0.0 0.0 (if paper? 'smooth 'whole))
  (sk_canvas_restore c))
(define (play t ops tx ty edges0)
  (define c (target-canvas t)) (define s (target-scale t))
  (define edges edges0)
  (define (soft) (not (eq? edges 'hard)))
  ;; outlines on whole pixels, as the Rust library's Snap has them
  (define (half w) (if (odd? (max 1 (inexact->exact (floor (+ (* s w) 1e-3))))) 0.5 0.0))
  (define (snap v off by) (/ (- (+ (floor (+ (* v s) (* off s) 1e-3)) by) (* off s)) s))
  (define (snapped! w x y wide high)
    (define h (half w)) (define (far v by) (+ v (max 0.0 (- by (/ 1.0 s)))))
    (if (eq? edges 'smooth) (box! box x y wide high)
        (begin (put-floats! box (fl (snap x tx h)) (fl (snap y ty h)) (fl (snap (far x wide) tx h)) (fl (snap (far y high) ty h))) box)))
  (for ([op (in-list ops)])
    (define-syntax-rule (at i) (vector-ref op i))
    (case (at 0)
      [(fill-rect)
       (style! 0) (aa! (eq? edges 'smooth))
       (with-paint (at 1) (at 2) (at 3) (at 4) (at 5) (lambda () (sk_canvas_draw_rect c (box! box (at 2) (at 3) (at 4) (at 5)) paint)))]
      [(fill-rounded-rect)
       (define r (fl (corner (at 6) (at 4) (at 5))))
       (style! 0) (aa! (soft))
       (with-paint (at 1) (at 2) (at 3) (at 4) (at 5) (lambda () (sk_canvas_draw_round_rect c (box! box (at 2) (at 3) (at 4) (at 5)) r r paint)))]
      [(stroke-line)
       (define w (at 2)) (pen! w) (aa! (soft)) (color! (color-word (at 1)))
       (if (eq? edges 'smooth)
           (sk_canvas_draw_line c (fl (at 3)) (fl (at 4)) (fl (at 5)) (fl (at 6)) paint)
           (let ([h (half w)]) (sk_canvas_draw_line c (fl (snap (at 3) tx h)) (fl (snap (at 4) ty h)) (fl (snap (at 5) tx h)) (fl (snap (at 6) ty h)) paint)))]
      [(stroke-rect stroke-rounded-rect)
       (define w (at 2)) (define o (/ w 2))
       (define r (if (eq? (at 0) 'stroke-rect) 0.0 (fl (corner (at 7) (at 5) (at 6)))))
       (pen! w) (aa! (soft))
       (with-paint (at 1) (- (at 3) o) (- (at 4) o) (+ (at 5) w) (+ (at 6) w)
                   (lambda () (define b (snapped! w (at 3) (at 4) (at 5) (at 6))) (if (> r 0.0) (sk_canvas_draw_round_rect c b r r paint) (sk_canvas_draw_rect c b paint))))]
      [(fill-path)
       (define o (outline-of (at 2))) (define dx (at 3)) (define dy (at 4))
       (style! 0) (aa! (soft))
       (sk_canvas_save c) (sk_canvas_translate c (fl dx) (fl dy))
       (with-paint (at 1) (outline-x o) (outline-y o) (outline-w o) (outline-h o) (lambda () (sk_canvas_draw_path c (outline-path o) paint)))
       (sk_canvas_restore c)]
      [(text)
       (define h (shaped-text-handle (at 1))) (define line (at 2)) (define ink (if (at 5) (color-word (at 5)) #xFF000000))
       (define-values (x y)
         (if line (let ([l (list-ref (shaped-lines h) line)]) (values (- (at 3) (car l)) (- (at 4) (cdr l)))) (values (at 3) (at 4))))
       (style! 0) (aa! #t)
       (for ([p (in-list (pieces h))] #:when (or (not line) (eqv? line (piece-line p))))
         (color! (or (piece-ink p) ink))
         (if (piece-blob p)
             (sk_canvas_draw_text_blob c (piece-blob p) (fl x) (fl y) paint)
             (let ([b (piece-bar p)])
               (put-floats! box (fl (+ x (first b))) (fl (+ y (second b))) (fl (+ x (third b))) (fl (+ y (fourth b))))
               (sk_canvas_draw_rect c box paint))))]
      [(image image-scaled)
       (define p (at 1)) (define-values (w h) (picture-size p)) (define k (picture-scale p))
       (define part (or (and (eq? (at 0) 'image) (at 4)) (list 0 0 w h)))
       (define-values (dw dh) (if (eq? (at 0) 'image) (let ([z (or (at 5) (cons (third part) (fourth part)))]) (values (car z) (cdr z))) (values (at 4) (at 5))))
       (box! box2 (* k (first part)) (* k (second part)) (* k (third part)) (* k (fourth part)))
       (plain! #xFF000000 #f)
       (sk_canvas_draw_image_rect c (image-of p) box2 (box! box (at 2) (at 3) dw dh) linear paint)]
      [(smoothing) (unless (target-paper? t) (set! edges (case (at 1) [(aligned) 'whole] [(smoothed) 'smooth] [else 'hard])))]
      [(shadow)
       (when (and (> (at 4) 0) (> (at 5) 0))
         (style! 0) (aa! #t)
         (for ([w (in-list (reverse (at 1)))])
           (define spread (shadow-spread w)) (define r (if (> (at 6) 0) (fl (max 0 (+ (at 6) spread))) 0.0))
           (define f (and (> (shadow-blur w) 0) (sk_maskfilter_new_blur 0 (fl (/ (shadow-blur w) 2)))))
           (color! (color-word (shadow-color w)))
           (when f (sk_paint_set_maskfilter paint f))
           (sk_canvas_draw_round_rect c (box! box (- (+ (at 2) (shadow-x w)) spread) (- (+ (at 3) (shadow-y w)) spread) (+ (at 4) spread spread) (+ (at 5) spread spread)) r r paint)
           (when f (sk_paint_set_maskfilter paint #f) (sk_maskfilter_unref f))))]
      [(glass) (glass t tx ty (at 1) (at 2) (at 3) (at 4) (fl (at 5)) (fl (at 6)) (at 7) (color-word (at 8)))]
      [(clear)
       (plain! #xFF000000 #f)
       (sk_paint_set_blendmode paint 0) (sk_canvas_draw_rect c (box! box (at 1) (at 2) (at 3) (at 4)) paint) (sk_paint_set_blendmode paint 3)]
      [(clip) (sk_canvas_save c) (sk_canvas_clip_rect_with_operation c (box! box (at 1) (at 2) (at 3) (at 4)) 1 #f) (play t (at 5) tx ty edges) (sk_canvas_restore c)]
      [(translate) (sk_canvas_save c) (sk_canvas_translate c (fl (at 1)) (fl (at 2))) (play t (at 3) (+ tx (at 1)) (+ ty (at 2)) edges) (sk_canvas_restore c)]
      [(opacity)
       (cond [(zero? (at 1)) (void)]
             [(= (at 1) 1) (play t (at 6) tx ty edges)]
             [else
              (plain! (* 16777216 (inexact->exact (round (* 255 (at 1))))) #f)
              (sk_canvas_save_layer c (box! box (at 2) (at 3) (at 4) (at 5)) paint)
              (play (struct-copy target t [gpu? #t]) (at 6) tx ty edges)
              (sk_canvas_restore c)])]
      [(layer)
       (define m (at 4)) (define f (filtered (at 3)))
       (sk_canvas_save c)
       (when m
         (define (v i) (fl (vector-ref m i)))
         (put-floats! matrix (v 0) (v 2) 0.0 (v 4) (v 1) (v 3) 0.0 (v 5) 0.0 0.0 1.0 0.0 0.0 0.0 0.0 1.0)
         (sk_canvas_concat c matrix))
       (plain! #xFF000000 #f)
       (when f (sk_paint_set_imagefilter paint f))
       (sk_canvas_save_layer c (box! box (at 5) (at 6) (at 7) (at 8)) paint)
       (when f (sk_paint_set_imagefilter paint #f) (sk_imagefilter_unref f))
       (play (struct-copy target t [gpu? #t]) (at 9) tx ty 'whole)
       (sk_canvas_restore c) (sk_canvas_restore c)]
      [else (error 'sharp "no such operation: ~a" (at 0))])))

;; ---- filters and glass --------------------------------------------------------------------------------
(define (matrix-filter vs inner)
  (define m (malloc 80 'atomic-interior))
  (for ([v (in-list vs)] [i (in-naturals)]) (ptr-set! m _float i (fl v)))
  (define cf (sk_colorfilter_new_color_matrix m))
  (begin0 (sk_imagefilter_new_color_filter cf inner #f) (sk_colorfilter_unref cf)))
(define (saturation s inner)
  (define r (* 0.213 (- 1 s))) (define g (* 0.715 (- 1 s))) (define b (* 0.072 (- 1 s)))
  (matrix-filter (list (+ r s) g b 0 0  r (+ g s) b 0 0  r g (+ b s) 0 0  0 0 0 1 0) inner))
(define (filtered fs)
  (for/fold ([inner #f]) ([f (in-list fs)])
    (define next
      (cond [(blur-filter? f) (if (> (blur-filter-sigma f) 0) (sk_imagefilter_new_blur (fl (blur-filter-sigma f)) (fl (blur-filter-sigma f)) 3 inner #f) inner)]
            [(saturate-filter? f) (saturation (saturate-filter-amount f) inner)]
            [(tint-filter? f)
             (define c (parse-color (tint-filter-color f)))
             (define cf (sk_colorfilter_new_mode (color-word (rgba (rgba-red c) (rgba-green c) (rgba-blue c) (* (tint-filter-amount f) (rgba-alpha c)))) 9))
             (begin0 (sk_imagefilter_new_color_filter cf inner #f) (sk_colorfilter_unref cf))]
            [else (matrix-filter (list 1 0 0 0 0  0 1 0 0 0  0 0 1 0 0  0 0 0 (fade-filter-opacity f) 0) inner)]))
    (when (and inner (not (eq? next inner))) (sk_imagefilter_unref inner))
    next))
(define (glass t tx ty x y w h radius sigma sat tint)
  (define c (target-canvas t))
  (define (stronger f) (if (< (abs (- sat 1)) 1e-3) f (begin0 (saturation sat f) (sk_imagefilter_unref f))))
  (sk_canvas_save c)
  (sk_rrect_set_rect_xy round-box (box! box x y w h) radius radius)
  (sk_canvas_clip_rrect_with_operation c round-box 1 #t)
  (cond
    [(target-paper? t) (void)]
    [(or (target-gpu? t) (not (target-surface t)))
     (define f (stronger (sk_imagefilter_new_blur sigma sigma 2 #f #f)))
     (ptr-set! rec _pointer 0 (box! box x y w h)) (ptr-set! rec _pointer 1 #f) (ptr-set! rec _pointer 2 f) (ptr-set! rec _int32 6 0)
     (sk_canvas_save_layer_rec c rec) (sk_canvas_restore c) (sk_imagefilter_unref f)]
    [else (reduced t tx ty x y w h sigma stronger)])
  (sk_canvas_draw_color c tint 3)
  (sk_canvas_restore c))
;; In memory: what is under the glass, blurred at half or a quarter of the size, as the Rust library does it
(define (reduced t tx ty x y w h sigma stronger)
  (define c (target-canvas t)) (define s (target-scale t))
  (define wide (* sigma s)) (define halvings (cond [(>= wide 8.0) 2] [(>= wide 4.0) 1] [else 0])) (define step (expt 2 halvings))
  (sk_canvas_get_device_clip_bounds c irect)
  (define (whole v) (inexact->exact (round v)))
  (define l (max (ptr-ref irect _int32 0) (whole (* s (+ x tx))))) (define u (max (ptr-ref irect _int32 1) (whole (* s (+ y ty)))))
  (define r (min (ptr-ref irect _int32 2) (whole (* s (+ x w tx))))) (define d (min (ptr-ref irect _int32 3) (whole (* s (+ y h ty)))))
  (when (and (< l r) (< u d))
    (define reach (+ step (whole (ceiling (* 3 wide)))))
    (define-values (all-w all-h) (let ([z (target-surface t)]) (values (cadr z) (caddr z))))
    (define (down v) (* step (quotient (max 0 v) step))) (define (up v most) (min most (* step (quotient (+ v step -1) step))))
    (define x0 (down (- l reach))) (define y0 (down (- u reach))) (define x1 (up (+ r reach) all-w)) (define y1 (up (+ d reach) all-h))
    (for ([v (list x0 y0 x1 y1)] [i 4]) (ptr-set! irect _int32 i v))
    (define-values (small sw sh)
      (for/fold ([im (sk_surface_new_image_snapshot_with_crop (car (target-surface t)) irect)] [iw (- x1 x0)] [ih (- y1 y0)]) ([_ (in-range halvings)])
        (define nw (quotient (add1 iw) 2)) (define nh (quotient (add1 ih) 2))
        (define z (sk_surface_new_raster (image-info! info nw nh) 0 #f))
        (plain! #xFF000000 #f)
        (sk_canvas_draw_image_rect (sk_surface_get_canvas z) im #f (box! box 0 0 (/ iw 2) (/ ih 2)) linear paint)
        (define half (sk_surface_new_image_snapshot z))
        (sk_image_unref im) (sk_surface_unref z)
        (values half nw nh)))
    (define k (/ wide step))
    (define f (stronger (sk_imagefilter_new_blur k k 2 #f #f)))
    (define z (sk_surface_new_raster (image-info! info sw sh) 0 #f))
    (plain! #xFF000000 #f)
    (sk_paint_set_imagefilter paint f)
    (sk_canvas_draw_image (sk_surface_get_canvas z) small 0.0 0.0 linear paint)
    (sk_paint_set_imagefilter paint #f) (sk_imagefilter_unref f)
    (define blurred (sk_surface_new_image_snapshot z))
    (sk_canvas_save c) (sk_canvas_reset_matrix c)
    (sk_canvas_draw_image_rect c blurred #f (box! box x0 y0 (* sw step) (* sh step)) linear paint)
    (sk_canvas_restore c)
    (sk_image_unref blurred) (sk_image_unref small) (sk_surface_unref z)))

;; ---- what is kept while Rally keeps its value ----------------------------------------------------------
(define dropped (make-will-executor))
(define (let-go!) (when (will-try-execute dropped #f) (let-go!)))
(define (keeping table key make free)
  (or (hash-ref table key #f)
      (let ([v (make)]) (let-go!) (hash-set! table key v) (will-register dropped key (lambda (k) (free v) #t)) v)))
(struct outline (path x y w h))
(define outlines (make-weak-hasheq))
(define (outline-of p)
  (keeping outlines p
           (lambda ()
             (define b (sk_pathbuilder_new)) (define-values (l t r d) (values +inf.0 +inf.0 -inf.0 -inf.0))
             (define (point! x y) (set! l (min l x)) (set! t (min t y)) (set! r (max r x)) (set! d (max d y)))
             (for ([s (in-list (path-steps p))])
               (define v (map (lambda (v) (fl v)) (cdr s)))
               (let loop ([v v]) (unless (null? v) (point! (car v) (cadr v)) (loop (cddr v))))
               (case (car s)
                 [(move) (sk_pathbuilder_move_to b (car v) (cadr v))] [(line) (sk_pathbuilder_line_to b (car v) (cadr v))]
                 [(curve) (sk_pathbuilder_cubic_to b (first v) (second v) (third v) (fourth v) (fifth v) (sixth v))] [else (sk_pathbuilder_close b)]))
             (define path (sk_pathbuilder_detach_path b))
             (sk_pathbuilder_delete b)
             (if (= l +inf.0) (outline path 0 0 0 0) (outline path l t (- r l) (- d t))))
           (lambda (o) (sk_path_delete (outline-path o)))))
(define images (make-weak-hasheq))
(define (image-of p)
  (keeping images p (lambda () (sk_image_new_raster_copy (image-info! info (picture-wide p) (picture-high p)) (picture-stored p) (* 4 (picture-wide p)))) sk_image_unref))

;; ---- the backend ----------------------------------------------------------------------------------------
(define (make-frame wide high scale transparent? kinds [before #f])
  (define stride (* 4 wide)) (define pixels (malloc (* stride high) 'atomic-interior))
  (memset pixels (if transparent? 0 255) (* stride high))
  (define surface (sk_surface_new_raster_direct (image-info! info wide high) pixels stride #f #f #f))
  (define f (frame sharp-backend wide high scale transparent? 'pixels pixels stride (list surface wide high)))
  (will-register dropped f (lambda (f) (sk_surface_unref surface) #t))
  f)
(define (canvas-of f) (sk_surface_get_canvas (car (frame-own f))))
(define (paint-frame f ops clear)
  (define c (canvas-of f))
  (play-list c (append (for/list ([r (in-list clear)]) (vector 'clear (rect-x r) (rect-y r) (rect-w r) (rect-h r))) ops) (frame-scale f) #:surface (frame-own f))
  (void/reference-sink ops f)
  #t)
(define recorder (sk_picture_recorder_new))
(define (record ops w h)
  (define c (sk_picture_recorder_begin_recording recorder (box! box 0 0 w h)))
  (play-list c ops 1)
  (sk_picture_recorder_end_recording recorder))
(define (paint-picture c p scale)
  (sk_canvas_save c) (sk_canvas_scale c (fl scale) (fl scale)) (sk_canvas_draw_picture c p #f #f) (sk_canvas_restore c))

(define metal #f)
(define (open-metal! device queue) (set! metal (gr_direct_context_make_metal device queue)) (and metal #t))
(define texture-info (raw 8))
(define (paint-texture! texture w h draw wait?)
  (ptr-set! texture-info _pointer texture)
  (define target (gr_backendrendertarget_new_metal w h texture-info))
  (define z (sk_surface_new_backend_render_target metal target 0 6 #f #f))
  (unless z (error 'sharp "cannot draw into this texture"))
  (draw (sk_surface_get_canvas z))
  (gr_direct_context_flush_and_submit metal wait?)
  (sk_surface_unref z) (gr_backendrendertarget_delete target))

(define (read-picture bs)
  (define d (sk_data_new_with_copy bs (bytes-length bs)))
  (define im (sk_image_new_from_encoded d))
  (sk_data_unref d)
  (and im
       (let* ([w (sk_image_get_width im)] [h (sk_image_get_height im)] [px (make-bytes (* 4 w h))])
         (define ok (sk_image_read_pixels im (image-info! info w h) px (* 4 w) 0 0 1))
         (sk_image_unref im)
         (and ok (stored->picture w h 1 px)))))
(define (write-pdf pages title)
  (define s (sk_dynamicmemorywstream_new)) (define doc (sk_document_create_pdf_from_stream s))
  (for ([p (in-list pages)])
    (play-list (sk_document_begin_page doc (fl (pdf-page-width p)) (fl (pdf-page-height p)) #f) (pdf-page-ops p) 1 #:paper? #t)
    (sk_document_end_page doc))
  (sk_document_close doc) (sk_document_unref doc)
  (define d (sk_dynamicmemorywstream_detach_as_data s))
  (define bs (make-bytes (sk_data_get_size d)))
  (memcpy bs (sk_data_get_data d) (bytes-length bs)) (sk_data_unref d) (sk_dynamicmemorywstream_destroy s)
  bs)
(define sharp-backend
  (drawing-backend engine '(blur clear font-features system-font) families add-font! shape read-picture
                   (lambda (p format) (error 'sharp "writing picture files is not in the trial")) make-frame paint-frame pixel-frame->picture write-pdf))
