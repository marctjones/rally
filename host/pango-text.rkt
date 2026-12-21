#lang racket/base
;; Text shaping and drawing by Pango, which racket/draw already loads on every system: Rally's text-shaper
;; (text-layout.rkt) today, and the only module that calls Pango. It places the glyph clusters of a paragraph, joined
;; as Arabic needs and ordered by the Unicode bidirectional algorithm, and draws the same layout it measured.
;;
;;   pango-shaper            the shaper
;;   (current-text-shaper)   the shaper elements lay text out with; a parameter, so that another host's shaper, or
;;                           a test's, can take its place
;;
;; racket/draw's own drawing is not used for this text. It lays characters out one at a time, or, combined, chooses
;; other substitute fonts than Pango does and does not say where the glyphs went; a caret placed by one and glyphs
;; drawn by the other would not meet. Widths here do not follow the screen's scale (no hinting of metrics).
(require (for-syntax racket/base) ffi/unsafe racket/class (only-in racket/contract/base contract-out parameter/c) racket/draw racket/list racket/runtime-path
         racket/draw/unsafe/cairo racket/draw/unsafe/pango
         "../color.rkt" "../gfx.rkt" "../text-layout.rkt")
(provide (contract-out [pango-shaper text-shaper?]
                       [current-text-shaper (parameter/c text-shaper?)]))

;; ---- what racket/draw/unsafe/pango does not bind ----------------------------------------------------

;; the library racket/draw itself loaded, by the name it uses; a runtime path, so raco exe carries it
(define-runtime-path-list pango-files

  (case (system-type)
    [(macosx) (list '(so "libpango-1.0.0.dylib"))]
    [(windows) (list '(so "libpango-1.0-0.dll"))]
    [else '()]))
(define pango-lib (if (null? pango-files) (ffi-lib "libpango-1.0" '("0" "")) (ffi-lib (car pango-files))))
(define-syntax-rule (define-pango id type) (define id (get-ffi-obj 'id pango-lib type)))
;; Pango is not safe across places: the lock racket/draw takes for its own calls
(define-syntax-rule (_locked part ...) (_fun #:lock-name "cairo-lock" part ...))

(define-pango pango_layout_set_width (_locked _pointer _int -> _void))
(define-pango pango_layout_set_wrap (_locked _pointer _int -> _void))
(define-pango pango_layout_set_alignment (_locked _pointer _int -> _void))
(define-pango pango_layout_set_indent (_locked _pointer _int -> _void))
(define-pango pango_layout_set_auto_dir (_locked _pointer _bool -> _void))
(define-pango pango_context_set_base_dir (_locked _pointer _int -> _void))
(define-pango pango_layout_iter_get_index (_locked _pointer -> _int))
(define-pango pango_layout_iter_next_cluster (_locked _pointer -> _bool))
(define-pango pango_layout_iter_next_line (_locked _pointer -> _bool))
(define-pango pango_layout_iter_get_line_readonly (_locked _pointer -> _pointer))
(define-pango pango_layout_iter_get_cluster_extents (_locked _pointer _pointer _pointer -> _void))
(define-pango pango_layout_iter_get_line_extents (_locked _pointer _pointer _pointer -> _void))
(define-pango pango_attr_font_desc_new (_locked _pointer -> _pointer))
(define-pango pango_attr_family_new (_locked _string -> _pointer))
;; pango_layout_set_text with a length in bytes: the binding racket/draw has takes a string and stops at a NUL
(define set-text (get-ffi-obj 'pango_layout_set_text pango-lib (_locked _pointer _bytes _int -> _void)))
;; list_insert takes the attribute over, so attributes are not registered for release as racket/draw's are
(define insert-attribute! (get-ffi-obj 'pango_attr_list_insert pango-lib (_locked _pointer _pointer -> _void)))
(define new-foreground (get-ffi-obj 'pango_attr_foreground_new pango-lib (_locked _uint16 _uint16 _uint16 -> _pointer)))
(define new-alpha (get-ffi-obj 'pango_attr_foreground_alpha_new pango-lib (_locked _uint16 -> _pointer)))
(define new-underline (get-ffi-obj 'pango_attr_underline_new pango-lib (_locked _int -> _pointer)))

;; The heads of two C structs, whose layout Pango's headers make public.
(define-cstruct _attribute ([class _pointer] [start _uint] [end _uint]))
(define-cstruct _line ([layout _pointer] [start _int] [length _int] [runs _pointer] [bits _uint]))
(define (line-rtl? ln) (= 1 (bitwise-bit-field (line-bits ln) 1 4)))   ; resolved_dir: 0 left to right, 1 right to left

(define word-char-wrap 2)
(define units 1024)   ; PANGO_SCALE
(define (points v) (/ (exact->inexact v) units))

;; ---- fonts ----------------------------------------------------------------------------------------

(define weights (hasheq 'thin 100 'ultralight 200 'light 300 'semilight 350 'book 380 'normal 400 'medium 500 'semibold 600
                        'bold 700 'ultrabold 800 'heavy 900 'ultraheavy 1000))
;; A font% as Pango names it, by its public fields, as racket/draw does.
(define descriptions (make-weak-hasheq))
(define (description-of font)
  (or (hash-ref descriptions font #f)
      (let ()
        (define weight (send font get-weight)) (define style (send font get-style))
        (define name (send the-font-name-directory get-screen-name (send font get-font-id) weight style))
        (define d (if (regexp-match? #rx"," name)
                      (pango_font_description_from_string name)
                      (let ([d (pango_font_description_new)]) (pango_font_description_set_family d name) d)))
        (pango_font_description_set_style d (case style [(slant) 1] [(italic) 2] [else 0]))
        (pango_font_description_set_weight d (if (symbol? weight) (hash-ref weights weight 400) weight))
        (pango_font_description_set_absolute_size d (* units (exact->inexact (send font get-size #t))))
        (hash-set! descriptions font d)
        d)))

;; ---- shaping --------------------------------------------------------------------------------------

;; One context for each direction a paragraph may be given. A layout lays itself out again, when it is next read or
;; drawn, if its context has changed since, so a context is never changed once a layout is made in it.
(define contexts (make-hasheqv))
(define (context rtl?)
  (hash-ref! contexts rtl? (lambda ()
    (define cr (cairo_create (cairo_image_surface_create CAIRO_FORMAT_ARGB32 1 1)))
    (define c (pango_cairo_create_context cr))
    (define options (cairo_font_options_create))
    (cairo_font_options_set_hint_metrics options CAIRO_HINT_METRICS_OFF)
    (cairo_font_options_set_antialias options CAIRO_ANTIALIAS_GRAY)
    (pango_cairo_context_set_font_options c options)
    (pango_context_set_base_dir c (if rtl? 1 0))
    c)))

;; Characters Pango would stop at or refuse, each replaced by one other, so positions stay.
(define (clean s) (regexp-replace* #rx"[\u0000\uFFFE\uFFFF]" s "\uFFFD"))

;; The character position of each byte that starts one, and the end's; identity for ASCII.
(define (byte->char s n-bytes)
  (cond
    [(= n-bytes (string-length s)) values]
    [else
     (define v (make-vector (add1 n-bytes) 0))
     (for/fold ([b 0]) ([c (in-string s)] [i (in-naturals)]) (vector-set! v b i) (+ b (char-utf-8-length c)))
     (vector-set! v n-bytes (string-length s))
     (lambda (b) (vector-ref v b))]))

(define (attributes runs)
  (define all (pango_attr_list_new))
  (define (add! a from to)
    (define p (cast a _pointer _attribute-pointer))
    (set-attribute-start! p from) (set-attribute-end! p to)
    (insert-attribute! all a))
  ;; runs that differ in colour only share one font attribute: a new one would start a new item, and break a joined word
  (for/fold ([at 0]) ([group (in-list (group-by-neighbour runs))])
    (define end (+ at (for/sum ([r (in-list group)]) (bytes-utf-8-size (clean (styled-run-text r))))))
    (when (< at end) (add! (pango_attr_font_desc_new (description-of (styled-run-font (car group)))) at end))
    end)
  (for/fold ([at 0]) ([r (in-list runs)])
    (define s (clean (styled-run-text r)))
    (define end (+ at (bytes-utf-8-size s)))
    (define ink (parse-color (styled-run-ink r)))
    (define font (styled-run-font r))
    (when (< at end)
      (add! (new-foreground (* 257 (send ink red)) (* 257 (send ink green)) (* 257 (send ink blue))) at end)
      (define alpha (inexact->exact (round (* 65535 (send ink alpha)))))
      (when (< alpha 65535) (add! (new-alpha (max 1 alpha)) at end))
      (when (send font get-underlined) (add! (new-underline 1) at end))
      (when emoji-family
        (for ([m (in-list (regexp-match-positions* emoji-rx s))])
          (define from (+ at (bytes-utf-8-size (substring s 0 (car m)))))
          (add! (pango_attr_family_new emoji-family) from (+ from (bytes-utf-8-size (substring s (car m) (cdr m))))))))
    end)
  all)
;; runs in lists of neighbours with one font
(define (group-by-neighbour runs)
  (for/foldr ([out '()]) ([r (in-list runs)])
    (if (and (pair? out) (eq? (styled-run-font r) (styled-run-font (caar out)))) (cons (cons r (car out)) (cdr out)) (cons (list r) out))))
(define (bytes-utf-8-size s) (string-utf-8-length s))
;; A character followed by U+FE0F asks for its colour form. On macOS Pango's choice of font does not follow it (a red
;; heart came out as a small outline), so the colour font is named.
(define emoji-family (and (eq? (system-type) 'macosx) "Apple Color Emoji"))
(define emoji-rx #rx".\uFE0F\u20E3?")

(define (shape runs width direction indent)
  (define text (apply string-append (map (lambda (r) (clean (styled-run-text r))) runs)))
  (define bs (string->bytes/utf-8 text))
  (define c (context (eq? direction 'rtl)))
  (define layout (pango_layout_new c))
  (pango_layout_set_auto_dir layout (eq? direction 'auto))
  ;; Pango turns left into right for a right-to-left paragraph only where it found the direction itself
  (when (eq? direction 'rtl) (pango_layout_set_alignment layout 2))
  (pango_layout_set_font_description layout (description-of (styled-run-font (car runs))))   ; an empty line's height
  (unless (zero? indent) (pango_layout_set_indent layout (inexact->exact (round (* units indent)))))
  (when width
    (pango_layout_set_width layout (inexact->exact (round (* units width))))
    (pango_layout_set_wrap layout word-char-wrap))
  (set-text layout bs (bytes-length bs))
  (pango_layout_set_attributes layout (attributes runs))
  (define at (byte->char text (bytes-length bs)))
  (define iter (pango_layout_get_iter layout))
  (define box (make-PangoRectangle 0 0 0 0))
  (define-values (lines rtl?) (read-lines iter box at))
  (pango_layout_iter_free iter)
  (values rtl? lines layout))

;; Every line, with its clusters in the order they are drawn. A cluster ends where the next one in the line's text
;; starts, or at the line's end.
(define (read-lines iter box at)
  (let loop ([out '()] [rtl? #f])
    (define ln (cast (pango_layout_iter_get_line_readonly iter) _pointer _line-pointer))
    (define start (line-start ln)) (define end (+ start (line-length ln)))
    (define this-rtl? (line-rtl? ln))
    (pango_layout_iter_get_line_extents iter #f box)
    (define x (points (PangoRectangle-x box))) (define top (points (PangoRectangle-y box)))
    (define height (points (PangoRectangle-height box)))
    (define baseline (points (pango_layout_iter_get_baseline iter)))
    (define-values (raw more?) (read-clusters iter box start end))
    (define starts (sort (map car raw) <))
    (define ends (for/hasheqv ([s (in-list starts)] [e (in-list (append (if (null? starts) '() (cdr starts)) (list end)))]) (values s e)))
    (define clusters
      (for/vector ([r (in-list raw)])
        (cluster (at (first r)) (at (hash-ref ends (first r))) (second r) (third r) (fourth r))))
    (define line (layout-line (at start) (at end) x top height baseline clusters))
    (define all (cons line out))
    (if more? (loop all (if (null? out) this-rtl? rtl?)) (values (reverse all) (if (null? out) this-rtl? rtl?)))))

;; The clusters of the line the iterator is on, each (list byte x width rtl?), and whether another line follows. The
;; iterator is left on that next line, which it reaches without a stop: only the index says so. A run that is #f
;; (an empty line's) holds no cluster.
(define (read-clusters iter box start end)
  (let loop ([out '()])
    (define run (pango_layout_iter_get_run_readonly iter))
    (define index (pango_layout_iter_get_index iter))
    (cond
      [(and run (or (< index start) (>= index end))) (values (reverse out) #t)]   ; the next line's first
      [run
       (pango_layout_iter_get_cluster_extents iter #f box)
       (define c (list index (points (PangoRectangle-x box)) (max 0 (points (PangoRectangle-width box)))
                       (odd? (PangoItem-level (PangoGlyphItem-item run)))))
       (if (pango_layout_iter_next_cluster iter) (loop (cons c out)) (values (reverse (cons c out)) #f))]
      [(pango_layout_iter_next_cluster iter) (loop out)]
      [else (values (reverse out) #f)])))

;; ---- drawing --------------------------------------------------------------------------------------

;; On an image, straight onto its Cairo surface, at the origin and in the clip the surface has. The text's place is
;; rounded to a device pixel, so a line drawn again after a scroll has the same pixels.
(define (draw g layout line x y)
  (define-values (image ox oy clip) (gfx-bitmap-target g))
  (unless image
    (raise-arguments-error 'draw-text-layout! "text layouts draw on an image only" "surface" g))
  (define scale (send image get-backing-scale))
  (define (snap v) (/ (round (* v scale)) scale))
  (define cr (cairo_create (send image get-handle)))
  (cairo_scale cr (exact->inexact scale) (exact->inexact scale))
  (when clip
    (cairo_rectangle cr (exact->inexact (first clip)) (exact->inexact (second clip)) (exact->inexact (third clip)) (exact->inexact (fourth clip)))
    (cairo_clip cr))
  (cairo_move_to cr (exact->inexact (snap (+ x ox))) (exact->inexact (snap (+ y oy))))
  (if line
      (pango_cairo_show_layout_line cr (pango_layout_get_line_readonly layout line))
      (pango_cairo_show_layout cr layout))
  (cairo_destroy cr))

(define pango-shaper (text-shaper 'pango shape draw))
(define current-text-shaper (make-parameter pango-shaper))
