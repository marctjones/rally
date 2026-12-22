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
(require (for-syntax racket/base) ffi/unsafe racket/class (only-in racket/contract/base contract-out parameter/c) racket/draw racket/list racket/promise racket/runtime-path racket/string
         racket/draw/unsafe/cairo racket/draw/unsafe/pango
         "color.rkt" "font.rkt" "gfx.rkt" "path.rkt" "private/draw-objects.rkt" "text-layout.rkt")
(provide (contract-out [pango-shaper text-shaper?]
                       [current-text-shaper (parameter/c text-shaper?)]))

;; ---- what racket/draw/unsafe/pango does not bind ----------------------------------------------------

;; the library racket/draw itself loaded, by the name it uses; a runtime path, so raco exe carries it
(define-runtime-path-list pango-files
  (case (system-type)
    [(macosx) (list '(so "libpango-1.0.0.dylib") '(so "libpangocairo-1.0.0.dylib"))]
    [(windows) (list '(so "libpango-1.0-0.dll") '(so "libpangocairo-1.0-0.dll"))]
    [else '()]))
(define pango-lib (if (null? pango-files) (ffi-lib "libpango-1.0" '("0" "")) (ffi-lib (first pango-files))))
(define pangocairo-lib (if (null? pango-files) (ffi-lib "libpangocairo-1.0" '("0" "")) (ffi-lib (second pango-files))))
(define-syntax-rule (define-pango id type) (define id (get-ffi-obj 'id pango-lib type)))
;; Pango is not safe across places: the lock racket/draw takes for its own calls
(define-syntax-rule (_locked part ...) (_fun #:lock-name "cairo-lock" part ...))

(define-pango pango_layout_set_width (_locked _pointer _int -> _void))
(define-pango pango_layout_set_wrap (_locked _pointer _int -> _void))
(define-pango pango_layout_set_alignment (_locked _pointer _int -> _void))
(define-pango pango_layout_set_indent (_locked _pointer _int -> _void))
(define-pango pango_layout_set_auto_dir (_locked _pointer _bool -> _void))
(define-pango pango_context_set_base_dir (_locked _pointer _int -> _void))
;; Pango 1.44 and later puts each glyph on a whole unit unless told not to, so a word there was a pixel or two narrower
;; or wider than its font says, and than on a system with an older one (rally #45). #f where Pango never rounds.
(define round-positions!
  (get-ffi-obj 'pango_context_set_round_glyph_positions pango-lib (_locked _pointer _bool -> _void) (lambda () #f)))
(define-pango pango_layout_iter_get_index (_locked _pointer -> _int))
(define-pango pango_layout_iter_next_cluster (_locked _pointer -> _bool))
(define-pango pango_layout_iter_next_line (_locked _pointer -> _bool))
(define-pango pango_layout_iter_get_line_readonly (_locked _pointer -> _pointer))
(define-pango pango_layout_iter_get_cluster_extents (_locked _pointer _pointer _pointer -> _void))
(define-pango pango_layout_iter_get_line_extents (_locked _pointer _pointer _pointer -> _void))
(define-pango pango_layout_line_get_extents (_locked _pointer _pointer _pointer -> _void))
(define layout-extents (get-ffi-obj 'pango_layout_get_extents pango-lib (_locked _pointer _pointer _pointer -> _void)))
(define-pango pango_attr_font_desc_new (_locked _pointer -> _pointer))
(define-pango pango_attr_family_new (_locked _string -> _pointer))
;; pango_layout_set_text with a length in bytes: the binding racket/draw has takes a string and stops at a NUL
(define set-text (get-ffi-obj 'pango_layout_set_text pango-lib (_locked _pointer _bytes _int -> _void)))
;; list_insert takes the attribute over, so attributes are not registered for release as racket/draw's are
(define insert-attribute! (get-ffi-obj 'pango_attr_list_insert pango-lib (_locked _pointer _pointer -> _void)))
(define new-foreground (get-ffi-obj 'pango_attr_foreground_new pango-lib (_locked _uint16 _uint16 _uint16 -> _pointer)))
(define new-alpha (get-ffi-obj 'pango_attr_foreground_alpha_new pango-lib (_locked _uint16 -> _pointer)))
(define new-features (get-ffi-obj 'pango_attr_font_features_new pango-lib (_locked _string -> _pointer)))
(define new-underline (get-ffi-obj 'pango_attr_underline_new pango-lib (_locked _int -> _pointer)))

;; for drawing in outlines
(define-pango pango_layout_iter_get_run_extents (_locked _pointer _pointer _pointer -> _void))
(define-pango pango_glyph_string_extents (_locked _pointer _pointer _pointer _pointer -> _void))
(define-pango pango_font_metrics_get_underline_position (_locked _pointer -> _int))
(define-pango pango_font_metrics_get_underline_thickness (_locked _pointer -> _int))
(define glyph-string-path (get-ffi-obj 'pango_cairo_glyph_string_path pangocairo-lib (_locked _pointer _pointer _pointer -> _void)))

;; the place a character takes in the stead of its glyph; Pango copies the two rectangles, of ink and of place
(define new-shape (get-ffi-obj 'pango_attr_shape_new pango-lib (_locked _pointer _pointer -> _pointer)))

;; The heads of two C structs, whose layout Pango's headers make public.
(define-cstruct _attribute ([class _pointer] [start _uint] [end _uint]))
(define-cstruct _line ([layout _pointer] [start _int] [length _int] [runs _pointer] [bits _uint]))
(define (line-rtl? ln) (= 1 (bitwise-bit-field (line-bits ln) 1 4)))   ; resolved_dir: 0 left to right, 1 right to left

(define word-char-wrap 2)
(define units 1024)   ; PANGO_SCALE
(define (points v) (/ (exact->inexact v) units))

;; ---- fonts ----------------------------------------------------------------------------------------

;; A font as Pango names it, by those of its families that this system has. A character the first has not is looked for in
;; the next and then in the system's fonts; on macOS, where Pango takes a list for the name of one family, in the system's
;; at once.
(define (family-of font)
  (define names (font-family-names font))
  (cond
    [(null? (cdr names)) (car names)]
    [else
     (define faces (for/hash ([face (in-list (get-face-list))]) (values (string-foldcase face) #t)))
     (define here (filter (lambda (name) (hash-ref faces (string-foldcase name) #f)) names))
     (cond [(null? here) (car names)]
           [(eq? (system-type) 'macosx) (car here)]
           [else (string-join here ",")])]))
(define descriptions (make-weak-hash))
(define (description-of font)
  (or (hash-ref descriptions font #f)
      (let ([d (pango_font_description_new)])
        (pango_font_description_set_family d (family-of font))
        (pango_font_description_set_style d (case (font-slant font) [(slant) 1] [(italic) 2] [else 0]))
        (pango_font_description_set_weight d (font-weight font))
        (pango_font_description_set_absolute_size d (* units (font-size font)))
        (hash-set! descriptions font d)
        d)))
;; A font's OpenType features as Pango reads them, or #f when it asks for none.
(define (features-of font)
  (define features (font-features font))
  (and (positive? (hash-count features))
       (string-join (for/list ([tag (in-list (sort (hash-keys features) string<?))]) (format "~a=~a" tag (hash-ref features tag))) ", ")))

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
    (when round-positions! (round-positions! c #f))
    (pango_context_set_base_dir c (if rtl? 1 0))
    c)))

;; Characters Pango would stop at or refuse, each replaced by one other, so positions stay.
(define (refused? c) (memv c '(#\nul #\uFFFE #\uFFFF)))
(define (clean s) (if (for/or ([c (in-string s)]) (refused? c)) (replace-refused s) s))
(define (replace-refused s) (build-string (string-length s) (lambda (i) (let ([c (string-ref s i)]) (if (refused? c) #\uFFFD c)))))

;; The character position of each byte that starts one, and the end's; identity for ASCII.
(define (byte->char s n-bytes)
  (cond
    [(= n-bytes (string-length s)) values]
    [else
     (define v (make-vector (add1 n-bytes) 0))
     (for/fold ([b 0]) ([c (in-string s)] [i (in-naturals)]) (vector-set! v b i) (+ b (char-utf-8-length c)))
     (vector-set! v n-bytes (string-length s))
     (lambda (b) (vector-ref v b))]))


;; What differs from the layout's own font, and the inks when they are not one shared ink; #f when nothing does.
(define (attributes runs texts one-ink?)
  (define all #f)
  (define (add! a from to)
    (unless all (set! all (pango_attr_list_new)))
    (define p (cast a _pointer _attribute-pointer))
    (set-attribute-start! p from) (set-attribute-end! p to)
    (insert-attribute! all a))
  (define ends (byte-ends texts))
  (define starts (cons 0 ends))
  ;; runs that differ in colour only share one font attribute: a new one would start a new item, and break a joined word
  (define groups (group-by-neighbour runs))
  (when (pair? (cdr groups))
    (for/fold ([starts starts] [ends ends] #:result (void)) ([group (in-list groups)])
      (define k (length group))
      (define from (car starts)) (define to (list-ref ends (sub1 k)))
      (when (< from to) (add! (pango_attr_font_desc_new (description-of (styled-run-font (car group)))) from to))
      (values (drop starts k) (drop ends k))))
  (for ([r (in-list runs)] [s (in-list texts)] [at (in-list starts)] [end (in-list ends)] #:when (< at end))
    (unless one-ink?
      (define ink (parse-color (styled-run-ink r)))
      (add! (new-foreground (* 257 (rgba-red ink)) (* 257 (rgba-green ink)) (* 257 (rgba-blue ink))) at end)
      (define alpha (inexact->exact (round (* 65535 (rgba-alpha ink)))))
      (when (< alpha 65535) (add! (new-alpha (max 1 alpha)) at end)))
    (when (box-run? r)
      (define (whole v) (inexact->exact (round (* units v))))
      (define place (make-PangoRectangle 0 (- (whole (box-run-ascent r))) (whole (box-run-width r)) (whole (+ (box-run-ascent r) (box-run-descent r)))))
      (add! (new-shape place place) at end))
    (define features (features-of (styled-run-font r)))
    (when features (add! (new-features features) at end))
    (when (styled-run-underline? r) (add! (new-underline 1) at end))
    (when (and emoji-family (for/or ([c (in-string s)]) (char=? c #\uFE0F)))
      (for ([m (in-list (regexp-match-positions* emoji-rx s))])
        (define from (+ at (string-utf-8-length s 0 (car m))))
        (add! (pango_attr_family_new emoji-family) from (+ from (string-utf-8-length s (car m) (cdr m)))))))
  all)
;; runs in lists of neighbours with one font
(define (group-by-neighbour runs)
  (for/foldr ([out '()]) ([r (in-list runs)])
    (if (and (pair? out) (equal? (styled-run-font r) (styled-run-font (caar out)))) (cons (cons r (car out)) (cdr out)) (cons (list r) out))))
;; A character followed by U+FE0F asks for its colour form. On macOS Pango's choice of font does not follow it (a red
;; heart came out as a small outline), so the colour font is named.
(define emoji-family (and (eq? (system-type) 'macosx) "Apple Color Emoji"))
(define emoji-rx #rx".\uFE0F\u20E3?")

;; The shaper's handle: Pango's layout, and the runs it was made of with the byte each ends at, for drawing in outlines.
(struct shaped (layout runs ends))
(define (byte-ends texts)
  (define-values (end ends) (for/fold ([at 0] [ends '()]) ([t (in-list texts)]) (let ([end (+ at (string-utf-8-length t))]) (values end (cons end ends)))))
  (reverse ends))
;; the styled run that holds the byte at i
(define (run-at s i) (for/first ([r (in-list (shaped-runs s))] [end (in-list (shaped-ends s))] #:when (< i end)) r))

(define (shape runs width direction indent one-ink?)
  (define texts (map (lambda (r) (clean (styled-run-text r))) runs))
  (define text (apply string-append texts))
  (define bs (string->bytes/utf-8 text))
  (define layout (pango_layout_new (context (eq? direction 'rtl))))
  (unless (eq? direction 'auto) (pango_layout_set_auto_dir layout #f))   ; Pango's own default is to find it
  ;; Pango turns left into right for a right-to-left paragraph only where it found the direction itself
  (when (eq? direction 'rtl) (pango_layout_set_alignment layout 2))
  (pango_layout_set_font_description layout (description-of (styled-run-font (car runs))))
  (unless (zero? indent) (pango_layout_set_indent layout (inexact->exact (round (* units indent)))))
  (when width
    (pango_layout_set_width layout (inexact->exact (round (* units width))))
    (pango_layout_set_wrap layout word-char-wrap))
  (set-text layout bs (bytes-length bs))
  (define attrs (attributes runs texts one-ink?))
  (when attrs (pango_layout_set_attributes layout attrs))
  (define at (byte->char text (bytes-length bs)))
  (define-values (rtl? lines) (read-lines layout at))
  (values rtl? lines (shaped layout runs (byte-ends texts))))

;; Whether the paragraph is right to left, and every line. The clusters of all lines are read together, when those of
;; one are first asked for.
(define (read-lines layout at)
  (define iter (pango_layout_get_iter layout))
  (define box (make-PangoRectangle 0 0 0 0))
  (define rtl? (line-rtl? (line-at iter)))
  (define clusters (delay (read-all-clusters layout at)))
  (define lines
    (let loop ([i 0])
      (define ln (line-at iter))
      (define start (line-start ln))
      (pango_layout_iter_get_line_extents iter #f box)
      (define line
        (make-layout-line (at start) (at (+ start (line-length ln))) (points (PangoRectangle-x box)) (points (PangoRectangle-y box))
                          (max 0 (points (PangoRectangle-width box))) (points (PangoRectangle-height box))
                          (points (pango_layout_iter_get_baseline iter)) (delay (vector-ref (force clusters) i))))
      (cons line (if (pango_layout_iter_next_line iter) (loop (add1 i)) '()))))
  (pango_layout_iter_free iter)
  (values rtl? lines))
(define (line-at iter) (cast (pango_layout_iter_get_line_readonly iter) _pointer _line-pointer))

;; For each line, a vector of its clusters in the order they are drawn. A cluster ends where the next one in the line's
;; text starts, or at the line's end.
(define (read-all-clusters layout at)
  (define iter (pango_layout_get_iter layout))
  (define box (make-PangoRectangle 0 0 0 0))
  (define all
    (let loop ()
      (define ln (line-at iter))
      (define start (line-start ln)) (define end (+ start (line-length ln)))
      (define-values (raw more?) (read-clusters iter box start end))
      (define starts (sort (map car raw) <))
      (define ends (for/hasheqv ([s (in-list starts)] [e (in-list (append (if (null? starts) '() (cdr starts)) (list end)))]) (values s e)))
      (define clusters
        (for/vector ([r (in-list raw)])
          (cluster (at (first r)) (at (hash-ref ends (first r))) (second r) (third r) (fourth r))))
      (cons clusters (if more? (loop) '()))))
  (pango_layout_iter_free iter)
  (list->vector all))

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

;; On an image, straight onto its Cairo surface; on any other surface, a printer's or a PDF's, whose Cairo context
;; racket/draw keeps to itself, in outlines (rally #165).
;; ink: the colour of runs that share one, which the layout does not hold.
(define (draw g s line x y ink)
  (define-values (image ox oy clip) (gfx-bitmap-target g))
  (if image
      (draw-on-image image ox oy clip (shaped-layout s) line x y ink)
      (draw-in-outlines g s line x y ink)))

;; At the origin and in the clip the surface has. The text's place is
;; rounded to a device pixel, so a line drawn again after a scroll has the same pixels.
;; Cairo is never given a line that is cut. It holds such a line to the extents its font reports, and on macOS at scale 1
;; those leave out the faint pixels at the letters' edges, so the line would lose them all along, and Rally repaints
;; through clips that cut lines (rally #188). A line that the clip cuts is drawn whole on a scratch image that starts as
;; what is under it, and the clip's pixels are copied back.
(define (draw-on-image image ox oy clip layout line x y ink)
  (define scale (send image get-backing-scale))
  (define (pixels v) (inexact->exact (round (* v scale))))
  (define px (pixels (+ x ox))) (define py (pixels (+ y oy)))
  (define target (send image get-handle))
  (define the-line (and line (pango_layout_get_line_readonly layout line)))
  ;; what is shown of the image, and what the text takes, each as left, top, right and bottom in device pixels
  (define wide (cairo_image_surface_get_width target)) (define high (cairo_image_surface_get_height target))
  (define-values (cl ct cr cb)
    (if clip
        (values (max 0 (pixels (first clip))) (max 0 (pixels (second clip)))
                (min wide (pixels (+ (first clip) (third clip)))) (min high (pixels (+ (second clip) (fourth clip)))))
        (values 0 0 wide high)))
  (define-values (il it ir ib) (ink-box layout the-line px py scale))
  ;; where both are
  (define left (max cl il)) (define top (max ct it)) (define right (min cr ir)) (define bottom (min cb ib))
  (cond
    [(or (>= left right) (>= top bottom)) (void)]
    [(and (= left il) (= top it) (= right ir) (= bottom ib)) (show target layout the-line px py scale ink)]
    [else
     (define scratch (cairo_image_surface_create (cairo_image_surface_get_format target) (- ir il) (- ib it)))
     (define (corner surface l t)
       (define stride (cairo_image_surface_get_stride surface))
       (cons (ptr-add (cairo_image_surface_get_data* surface) (+ (* (- top t) stride) (* 4 (- left l)))) stride))
     (cairo_surface_flush target)
     (copy-pixels! (corner scratch il it) (corner target 0 0) (- right left) (- bottom top))
     (cairo_surface_mark_dirty scratch)
     (show scratch layout the-line (- px il) (- py it) scale ink)
     (cairo_surface_flush scratch)
     (copy-pixels! (corner target 0 0) (corner scratch il it) (- right left) (- bottom top))
     (cairo_surface_mark_dirty target)
     (cairo_surface_destroy scratch)]))

;; What the text can put ink on when it is drawn at px, py, with room for edges fainter than the font tells of.
(define ink-room 3)
(define (ink-box layout line px py scale)
  (define box (make-PangoRectangle 0 0 0 0))
  (if line (pango_layout_line_get_extents line box #f) (layout-extents layout box #f))
  (define (low v) (- (exact-floor* (* scale (points v))) ink-room))
  (define (high v) (+ (exact-floor* (* scale (points v))) 1 ink-room))
  (define x (PangoRectangle-x box)) (define y (PangoRectangle-y box))
  (values (+ px (low x)) (+ py (low y)) (+ px (high (+ x (PangoRectangle-width box)))) (+ py (high (+ y (PangoRectangle-height box))))))
(define (exact-floor* v) (inexact->exact (floor v)))
;; w x h pixels of 4 bytes; to and from: where each starts, and the bytes from one row to the next
(define (copy-pixels! to from w h)
  (for ([i (in-range h)])
    (memcpy (ptr-add (car to) (* i (cdr to))) (ptr-add (car from) (* i (cdr from))) (* 4 w))))
(define (set-ink! cr ink)
  (define (part v) (/ v 255.0))
  (cairo_set_source_rgba cr (part (rgba-red ink)) (part (rgba-green ink)) (part (rgba-blue ink)) (exact->inexact (rgba-alpha ink))))
(define (show surface layout line px py scale ink)
  (define cr (cairo_create surface))
  (cairo_translate cr (exact->inexact px) (exact->inexact py))
  (cairo_scale cr (exact->inexact scale) (exact->inexact scale))
  (cairo_move_to cr 0.0 0.0)
  (when ink (set-ink! cr ink))
  (if line (pango_cairo_show_layout_line cr line) (pango_cairo_show_layout cr layout))
  (cairo_destroy cr))

;; In outlines: each of Pango's runs, the glyphs of one font in one colour, as a path the surface fills. The glyphs and
;; their places are the layout's own, so what is printed is what was on the screen. A run in colour glyphs has no
;; outlines to fill, and is drawn as an image.
(define (draw-in-outlines g s line x y ink)
  (define iter (pango_layout_get_iter (shaped-layout s)))
  (define box (make-PangoRectangle 0 0 0 0))
  ;; a whole layout is drawn from its top left corner, a line from the left end of its baseline
  (when line (for ([_ (in-range line)]) (pango_layout_iter_next_line iter)))
  (define the-line (pango_layout_iter_get_line_readonly iter))
  (define-values (dx dy)
    (cond [line (pango_layout_iter_get_line_extents iter #f box)
                (values (- (points (PangoRectangle-x box))) (- (points (pango_layout_iter_get_baseline iter))))]
          [else (values 0 0)]))
  (define (draw-run)
    (define item (pango_layout_iter_get_run_readonly iter))
    (define run (and item (run-at s (PangoItem-offset (PangoGlyphItem-item item)))))
    (when (and run (not (box-run? run)))
      (pango_layout_iter_get_run_extents iter #f box)
      (define left (+ dx (points (PangoRectangle-x box))))
      (define baseline (+ dy (points (pango_layout_iter_get_baseline iter))))
      (define font (PangoItem-font (PangoGlyphItem-item item)))
      (define glyphs (PangoGlyphItem-glyphs item))
      (define color (or ink (parse-color (styled-run-ink run))))
      (if (colour-glyphs? font glyphs)
          (let-values ([(image il it) (picture font glyphs color picture-scale)])
            (when image (draw-image! g (bitmap->picture image) (+ left il) (+ baseline it))))
          (fill-path! g color (outlines font glyphs) left baseline))
      (when (styled-run-underline? run)
        (define metrics (pango_font_get_metrics font #f))
        (fill-rect! g color left (- baseline (points (pango_font_metrics_get_underline_position metrics)))
                    (points (PangoRectangle-width box)) (points (pango_font_metrics_get_underline_thickness metrics))))))
  (call-with-translation g x y
    (lambda ()
      (gfx-set-smoothing! g 'smoothed)   ; until the translation ends; 'aligned would move the outlines' points
      (let loop ()
        (draw-run)
        (when (and (pango_layout_iter_next_run iter)
                   (or (not line) (ptr-equal? the-line (pango_layout_iter_get_line_readonly iter))))
          (loop)))))
  (pango_layout_iter_free iter))

;; Glyphs as a path, from the left end of their baseline. Cairo keeps a path in 256ths of a device pixel; at this scale
;; that is finer than any printer.
(define path-scale 16.0)
(define (outlines font glyphs)
  (define cr (cairo_create (cairo_image_surface_create CAIRO_FORMAT_ARGB32 1 1)))
  (cairo_scale cr path-scale path-scale)
  (cairo_move_to cr 0.0 0.0)
  (glyph-string-path cr font glyphs)
  (define steps (cairo-path->list (cairo_copy_path cr)))
  (cairo_destroy cr)
  (path steps))

;; Glyphs as an image, in an ink, and where its left and top go from the left end of their baseline; #f when they show
;; nothing.
(define picture-scale 4)   ; 288 dots to the inch on paper, where a unit is a point
(define (picture font glyphs ink scale #:at-most [widest +inf.0])
  (define box (make-PangoRectangle 0 0 0 0))
  (pango_glyph_string_extents glyphs font box #f)
  (define left (- (exact-floor* (points (PangoRectangle-x box))) 1))
  (define top (- (exact-floor* (points (PangoRectangle-y box))) 1))
  (define wide (+ 2 (- (exact-floor* (points (+ (PangoRectangle-x box) (PangoRectangle-width box)))) left)))
  (define high (+ 2 (- (exact-floor* (points (+ (PangoRectangle-y box) (PangoRectangle-height box)))) top)))
  (cond
    [(or (zero? (PangoRectangle-width box)) (zero? (PangoRectangle-height box))) (values #f 0 0)]
    [else
     (define image (make-image (inexact->exact (min wide widest)) high #:scale scale))
     (define surface (send image get-handle))
     (define cr (cairo_create surface))
     (cairo_scale cr (exact->inexact scale) (exact->inexact scale))
     (cairo_move_to cr (exact->inexact (- left)) (exact->inexact (- top)))
     (set-ink! cr ink)
     (pango_cairo_show_glyph_string cr font glyphs)
     (cairo_destroy cr)
     (cairo_surface_flush surface)
     (values image left top)]))
;; Whether glyphs bring colours of their own: drawn in black, they are not all black. Cairo gives an outline for these
;; too, traced round their picture, so the outline does not tell. All the glyphs are of one font; the first are enough.
(define (colour-glyphs? font glyphs)
  (define-values (image left top) (picture font glyphs (rgba 0 0 0) 1 #:at-most 200))
  (and image
       (let* ([w (send image get-width)] [h (send image get-height)] [bs (make-bytes (* 4 w h))])
         (send image get-argb-pixels 0 0 w h bs)
         (for*/or ([p (in-range 0 (bytes-length bs) 4)] [part (in-range 1 4)])
           (and (positive? (bytes-ref bs p)) (positive? (bytes-ref bs (+ p part))))))))

(define pango-shaper (text-shaper 'pango shape draw))
(define current-text-shaper (make-parameter pango-shaper))
