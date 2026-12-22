#lang racket/base
;; TRIAL: paragraphs for SkiaSharp. Its C interface draws glyphs that somebody else has chosen and placed, and HarfBuzz chooses
;; and places the glyphs of one piece of text in one font, one script and one direction. All between is here, and in Rally's own
;; library it is Skia's paragraph: the fonts of a family and what stands in for a missing character, cutting text into such
;; pieces, both directions on a line, where lines break, tabs, boxes, line heights, and the clusters a caret stops at.
;;
;; Still missing against rally-skia: break rules of Unicode (UAX 14) beyond spaces, hyphens and East Asian text, so no Thai, Lao
;; or Khmer line breaks; shaping again at a break inside a joined word; explicit direction marks and paired brackets (bidi.rkt);
;; the text behind glyphs in a PDF; a cache of shaped text; the language, which picks Chinese or Japanese forms.
(require racket/list racket/promise racket/fixnum racket/flonum "ffi.rkt" "bidi.rkt" "../../color.rkt" "../../font.rkt" "../../private/shaped-text.rkt")
(provide shape add-font! families engine color-word (struct-out shaped) pieces (struct-out piece))
(define engine 'sharp)
(define (color-word color)
  (define c (parse-color color))
  (+ (* 16777216 (inexact->exact (round (* 255 (rgba-alpha c))))) (* 65536 (rgba-red c)) (* 256 (rgba-green c)) (rgba-blue c)))

;; ---- fonts -------------------------------------------------------------------------------------------
(define manager (sk_fontmgr_create_default))
(struct face (sk hb coords count upem [covers #:mutable]))             ; a typeface, and HarfBuzz's view of it
(struct sized (face sk hb ascent descent leading under-at under-thick))
(define own (make-hash))                                               ; family -> list of (weight . face)
(define (tag s) (for/fold ([n 0]) ([b (in-bytes s)]) (+ (* 256 n) b)))

;; HarfBuzz asks for a font's tables by name, once each. They stay for good, as the faces do.
(define tables (make-hasheqv)) (define next-key 0)
(define (table-of hb-face t key)
  (define d (sk_typeface_copy_table_data (hash-ref tables (cast key _pointer _intptr)) t))
  (if d (hb_blob_create (sk_data_get_data d) (sk_data_get_size d) 1 #f #f) (hb_blob_get_empty)))
(define table-callback (function-ptr table-of (_fun _pointer _uint32 _pointer -> _pointer)))
(define (make-face sk)
  (set! next-key (add1 next-key))
  (hash-set! tables next-key sk)
  (define hb (hb_face_create_for_tables table-callback (cast next-key _intptr _pointer) #f))
  (define upem (sk_typeface_get_units_per_em sk))
  (hb_face_set_upem hb upem)
  (define n (max 0 (sk_typeface_get_variation_design_position sk #f 0)))
  (define coords (raw (max 8 (* 8 n))))      ; a tag and a float, in Skia as in HarfBuzz
  (when (> n 0) (void (sk_typeface_get_variation_design_position sk coords n)))
  (face sk hb coords n upem (make-hasheqv)))
(define (add-font! path family)
  (define bs (call-with-input-file path (lambda (i) (read-bytes (file-size path) i))))
  (define d (sk_data_new_with_copy bs (bytes-length bs)))
  (define t (sk_fontmgr_create_from_data manager d 0))
  (sk_data_unref d)
  (and t (begin (hash-update! own family (lambda (l) (cons (cons (sk_typeface_get_font_weight t) (make-face t)) l)) '()) #t)))
(define (families)
  (define s (sk_string_new_empty))
  (sort (append (hash-keys own) (for/list ([i (in-range (sk_fontmgr_count_families manager))]) (sk_fontmgr_get_family_name manager i s) (c-string s))) string<?))

(define by-pointer (make-hasheqv))           ; one face for a typeface, however it was found
(define (face-of sk) (and sk (hash-ref! by-pointer (cast sk _pointer _intptr) (lambda () (make-face sk)))))
(define (with-style weight slant f)
  (define s (sk_fontstyle_new weight 5 (if (eq? slant 'normal) 0 1)))
  (begin0 (f s) (sk_fontstyle_delete s)))
(define (zero-ended s) (bytes-append (string->bytes/utf-8 s) #"\0"))
(define (kind-name k) (case k [(system) ".AppleSystemUIFont"] [(monospace) "Menlo"] [(serif) "Times"] [else "Helvetica"]))
(define found (make-hash))
(define (find-face family weight slant)
  (hash-ref! found (list family weight slant)
             (lambda ()
               (define mine (hash-ref own family #f))
               (if mine
                   (cdr (argmin (lambda (p) (abs (- weight (car p)))) mine))
                   (face-of (with-style weight slant (lambda (s) (sk_fontmgr_match_family_style manager (zero-ended family) s))))))))
(define (faces-of font)
  (define all (filter-map (lambda (f) (find-face (if (string? f) f (kind-name f)) (font-weight font) (font-slant font))) (font-families font)))
  (if (null? all) (list (find-face "Helvetica" (font-weight font) (font-slant font))) all))
(define one-char (raw 4)) (define one-glyph (raw 2))
(define (covers? f c)
  (hash-ref! (face-covers f) c (lambda () (ptr-set! one-char _int32 c) (sk_typeface_unichars_to_glyphs (face-sk f) one-char 1 one-glyph) (not (zero? (ptr-ref one-glyph _uint16))))))
(define stand-ins (make-hash))
(define (stand-in font c)
  (hash-ref! stand-ins (list c (font-weight font) (font-slant font))
             (lambda () (face-of (with-style (font-weight font) (font-slant font) (lambda (s) (sk_fontmgr_match_family_style_character manager #f s #f 0 c)))))))

(define sizes (make-hasheq))
(define metrics (raw 68))
(define (at-size f size)
  (hash-ref! (hash-ref! sizes f make-hash) size
             (lambda ()
               (define s (sk_font_new_with_values (face-sk f) (real->double-flonum size) 1.0 0.0))
               (sk_font_set_subpixel s #t) (sk_font_set_edging s 1) (sk_font_set_hinting s 1)
               (define h (hb_font_create (face-hb f)))
               (hb_ot_font_set_funcs h)
               (define scale (inexact->exact (round (* 65536 size))))
               (hb_font_set_scale h scale scale)
               (hb_font_set_ptem h (real->double-flonum size))
               (when (> (face-count f) 0) (hb_font_set_variations h (face-coords f) (face-count f)))
               (void (sk_font_get_metrics s metrics))
               (define (m i) (real->double-flonum (ptr-ref metrics _float i)))   ; after the flags: top ascent descent bottom leading ...
               (sized f s h (- (m 2)) (m 3) (m 5) (if (> (m 13) 0.0) (m 13) (/ size 9.0)) (if (> (m 12) 0.0) (m 12) (/ size 14.0))))))

;; ---- cutting text into pieces --------------------------------------------------------------------------
;; A piece of one run, one face, one script and one direction, and its glyphs once shaped: in the order they are drawn
(struct seg (from to run font level script [glyphs #:mutable] [starts #:mutable] [xs #:mutable] [ys #:mutable] [advances #:mutable]))
(define Latn (tag #"Latn")) (define Zyyy (tag #"Zyyy")) (define Zinh (tag #"Zinh"))
(define unicode (hb_unicode_funcs_get_default))
(define scripts (make-hasheqv))
(define (script-of n) (if (< n 128) (if (or (<= 65 n 90) (<= 97 n 122)) Latn Zyyy) (hash-ref! scripts n (lambda () (hb_unicode_script unicode n)))))
(define (joins? n) (or (= n #xFE0F) (= n #x20E3) (= n #x200D) (<= #x1F3FB n #x1F3FF) (<= #x300 n #x36F)))
(define (cut-up text runs lv)
  (define n (string-length text))
  (define ascii? (for/and ([c (in-string text)]) (char<? c #\u0080)))
  (define-values (segs end)
    (for/fold ([out '()] [at 0]) ([r (in-list runs)])
      (define end (+ at (string-length (styled-run-text r))))
      (define font (styled-run-font r)) (define size (font-size font))
      (define faces (if (box-run? r) #f (faces-of font)))
      (values
       (cond
         [(= at end) out]
         [(box-run? r) (cons (seg at end r #f (if lv (fxvector-ref lv at) 0) Zyyy #f #f #f #f #f) out)]
         [ascii? (cons (seg at end r (at-size (car faces) size) (if lv (fxvector-ref lv at) 0) Latn #f #f #f #f #f) out)]
         [else
          (define (choose i before)
            (define c (char->integer (string-ref text i)))
            (cond
              [(and before (or (joins? c) (and (> i at) (char=? (string-ref text (sub1 i)) #\u200D)))) before]
              [(and (< (add1 i) end) (char=? (string-ref text (add1 i)) #\uFE0F)) (or (find-face "Apple Color Emoji" 400 'normal) (car faces))]
              [(< c 33) (car faces)]
              [(for/or ([f (in-list faces)]) (and (covers? f c) f)) => values]
              [else (or (stand-in font c) (car faces))]))
          (let loop ([i at] [start at] [f #f] [script Zyyy] [out out])
            (define (close out) (if (= start i) out (cons (seg start i r (at-size f size) (if lv (fxvector-ref lv start) 0) script #f #f #f #f #f) out)))
            (cond
              [(= i end) (close out)]
              [else
               (define g (choose i f))
               (define s (let ([s (script-of (char->integer (string-ref text i)))]) (if (or (= s Zyyy) (= s Zinh)) script s)))
               (if (or (= start i) (and (eq? g f) (or (= s script) (= script Zyyy)) (or (not lv) (fx= (fxvector-ref lv i) (fxvector-ref lv start)))))
                   (loop (add1 i) start g s out)
                   (loop (add1 i) i g (if (= s script) Zyyy s) (close out)))]))])
       end)))
  (reverse segs))

;; ---- shaping -------------------------------------------------------------------------------------------
(define buffer (hb_buffer_create))
(define count-out (raw 4))
(define letters (raw 4096)) (define letters-room 1024)
(define (features-of font)
  (define fs (font-features font))
  (cond [(zero? (hash-count fs)) (values #f 0)]
        [else
         (define p (malloc (* 16 (hash-count fs)) 'atomic-interior))
         (for ([(t v) (in-hash fs)] [i (in-naturals)])
           (ptr-set! p _uint32 (* 4 i) (tag (string->bytes/utf-8 (format "~a" t)))) (ptr-set! p _uint32 (+ 1 (* 4 i)) (if (number? v) v (if v 1 0)))
           (ptr-set! p _uint32 (+ 2 (* 4 i)) 0) (ptr-set! p _uint32 (+ 3 (* 4 i)) #xFFFFFFFF))
         (values p (hash-count fs))]))
(define (shape-seg! s n)
  (define f (seg-font s))
  (cond
    [(not f)
     (set-seg-glyphs! s (fxvector 0)) (set-seg-starts! s (fxvector (seg-from s))) (set-seg-xs! s (flvector 0.0)) (set-seg-ys! s (flvector 0.0))
     (set-seg-advances! s (flvector (real->double-flonum (box-run-width (seg-run s)))))]
    [else
     (hb_buffer_clear_contents buffer)
     (hb_buffer_add_utf32 buffer letters n (seg-from s) (- (seg-to s) (seg-from s)))
     (hb_buffer_set_direction buffer (if (odd? (seg-level s)) 5 4))
     (hb_buffer_set_script buffer (if (= (seg-script s) Zyyy) Latn (seg-script s)))
     (define-values (fs nfs) (features-of (styled-run-font (seg-run s))))
     (hb_shape (sized-hb f) buffer fs nfs)
     (define count (hb_buffer_get_length buffer))
     (define infos (hb_buffer_get_glyph_infos buffer count-out)) (define places (hb_buffer_get_glyph_positions buffer count-out))
     (define gs (make-fxvector count)) (define cs (make-fxvector count))
     (define xs (make-flvector count)) (define ys (make-flvector count)) (define as (make-flvector count))
     (for ([i (in-range count)])
       (define k (fx* 5 i))
       (fxvector-set! gs i (ptr-ref infos _uint32 k)) (fxvector-set! cs i (ptr-ref infos _uint32 (fx+ k 2)))
       (flvector-set! as i (fl/ (fx->fl (ptr-ref places _int32 k)) 65536.0))
       (flvector-set! xs i (fl/ (fx->fl (ptr-ref places _int32 (fx+ k 2))) 65536.0))
       (flvector-set! ys i (fl/ (fx->fl (ptr-ref places _int32 (fx+ k 3))) -65536.0)))
     ;; the Mac draws its emoji wider than their font's own tables say, which is what HarfBuzz reads
     (when (eq? (sized-face f) (find-face "Apple Color Emoji" 400 'normal))
       (define ids (malloc (* 2 count) 'atomic-interior)) (define ws (malloc (* 4 count) 'atomic-interior))
       (for ([i (in-range count)]) (ptr-set! ids _uint16 i (fxvector-ref gs i)))
       (sk_font_get_widths_bounds (sized-sk f) ids count ws #f #f)
       (for ([i (in-range count)]) (when (fl> (flvector-ref as i) 0.0) (flvector-set! as i (ptr-ref ws _float i)))))
     (set-seg-glyphs! s gs) (set-seg-starts! s cs) (set-seg-xs! s xs) (set-seg-ys! s ys) (set-seg-advances! s as)]))

;; ---- lines ---------------------------------------------------------------------------------------------
(define (ideograph? c) (or (char<=? #\u3040 c #\u30FF) (char<=? #\u3400 c #\u9FFF) (char<=? #\uAC00 c #\uD7A3) (char<=? #\uFF00 c #\uFF60) (char<=? #\U20000 c #\U3FFFF)))
(define (stays-behind? c) (memv c '(#\、 #\。 #\， #\． #\」 #\』 #\） #\】 #\！ #\？ #\ー #\っ #\ゃ #\ゅ #\ょ #\ッ #\ャ #\ュ #\ョ #\・ #\：)))
(define (may-break? text i)     ; before character i
  (define a (string-ref text (sub1 i))) (define b (string-ref text i))
  (cond [(memv b '(#\space #\tab)) #f]
        [(memv a '(#\space #\tab)) #t]
        [(and (memv a '(#\- #\u2010 #\u2013 #\u2014)) (char-alphabetic? b)) #t]
        [(or (ideograph? a) (ideograph? b)) (not (or (stays-behind? b) (memv a '(#\「 #\『 #\（ #\【))))]
        [else #f]))
(define (white? c) (or (char=? c #\space) (char=? c #\tab)))

;; -> a list of (from to), and widths where tabs changed them. advances: of each character that starts a cluster
(define (break-lines text advances width indent tab)
  (define n (string-length text))
  (define (room line) (if width (max 0.0 (- width (if (= line 0) (max 0.0 indent) (max 0.0 (- indent))))) +inf.0))
  (let loop ([i 0] [start 0] [line 0] [pen 0.0] [last-break #f] [out '()])
    (cond
      [(= i n) (reverse (cons (cons start n) out))]
      [else
       (define c (string-ref text i))
       (define breakable (if (and (> i start) (may-break? text i)) i last-break))
       (when (char=? c #\tab) (flvector-set! advances i (- (* tab (add1 (floor (/ (+ pen 0.5) tab)))) pen)))
       (define next (fl+ pen (flvector-ref advances i)))
       (cond
         [(and (fl> next (room line)) (not (white? c)) (> i start))
          (define at (or breakable i))
          (loop at at (add1 line) 0.0 #f (cons (cons start at) out))]
         [else (loop (add1 i) start line next breakable out)])])))

;; What draws a line: glyphs in one font and colour, or a bar under them; places are in the paragraph.
(struct piece (line ink blob bar))
(struct shaped (lines [pieces #:mutable] make))       ; the handle. lines: of (x . baseline)

(define (shape runs width direction indent)
  (define text (if (null? (cdr runs)) (styled-run-text (car runs)) (apply string-append (map styled-run-text runs))))
  (define n (string-length text))
  (cond
    [(= n 0)
     (define f (at-size (car (faces-of (styled-run-font (car runs)))) (font-size (styled-run-font (car runs)))))
     (values (eq? direction 'rtl) (list (make-layout-line 0 0 (if (and width (eq? direction 'rtl)) width 0.0) 0.0 0.0 (+ (sized-ascent f) (sized-descent f) (sized-leading f)) (sized-ascent f) (vector)))
             (shaped (list (cons 0.0 (sized-ascent f))) '() #f))]
    [else
     (define-values (base lv) (if (and (not (eq? direction 'rtl)) (simple? text)) (values 0 #f) (levels text direction)))
     (define segs (cut-up text runs lv))
     (when (> n letters-room) (free letters) (set! letters (raw (* 4 n))) (set! letters-room n))
     (for ([c (in-string text)] [i (in-naturals)]) (ptr-set! letters _uint32 i (if (char=? c #\tab) 32 (char->integer c))))
     (for ([s (in-list segs)]) (shape-seg! s n))
     (define advances (make-flvector n 0.0))
     (for ([s (in-list segs)])
       (for ([c (in-fxvector (seg-starts s))] [a (in-flvector (seg-advances s))]) (flvector-set! advances c (fl+ a (flvector-ref advances c)))))
     (define tabs? (for/or ([c (in-string text)]) (char=? c #\tab)))
     (define tab (if tabs? (* 8.0 (max 1.0 (for/or ([c (in-string text)] [i (in-naturals)]) (and (char=? c #\tab) (flvector-ref advances i))))) 1.0))
     (define spans (if (or width tabs?) (break-lines text advances (and width (real->double-flonum width)) (real->double-flonum indent) tab) (list (cons 0 n))))
     (define last-line (sub1 (length spans)))
     ;; each line: its pieces in the order they are drawn, and its measures
     (define-values (lines placed _)
       (for/fold ([lines '()] [placed '()] [top 0.0]) ([sp (in-list spans)] [line (in-naturals)])
         (define from (car sp)) (define to (cdr sp))
         ;; the last of the white space a line wraps at takes no room
         (when (and (< line last-line) (white? (string-ref text (sub1 to)))) (flvector-set! advances (sub1 to) 0.0))
         (define mine (visual (filter (lambda (s) (and (< (seg-from s) to) (> (seg-to s) from))) segs) lv))
         (define w (for/fold ([w 0.0]) ([i (in-range from to)]) (fl+ w (flvector-ref advances i))))
         (define-values (a d g)
           (for/fold ([a 0.0] [d 0.0] [g 0.0]) ([s (in-list mine)])
             (define f (seg-font s))
             (if f (values (max a (sized-ascent f)) (max d (sized-descent f)) (max g (sized-leading f)))
                 (values (max a (box-run-ascent (seg-run s))) (max d (box-run-descent (seg-run s))) g))))
         (define in (if (= line 0) (max 0.0 indent) (max 0.0 (- indent))))
         (define x (cond [(not width) (if (= base 1) 0.0 in)] [(= base 1) (- width in w)] [else in]))
         (define height (+ (round a) (round d) (round g))) (define baseline (+ top a (/ g 2.0) (- height (+ a d g))))   ; whole units, as Skia's paragraph has them
         (define at (place mine from to x advances))
         (values (cons (make-layout-line from to x top (max 0.0 w) height baseline (delay (clusters-of at from to advances))) lines)
                 (cons (list line baseline at) placed) (+ top height))))
     (define ls (reverse lines))
     (values (= base 1) ls
             (shaped (map (lambda (l) (cons (layout-line-x l) (layout-line-baseline l))) ls) #f (lambda () (append-map (lambda (p) (make-pieces p advances)) (reverse placed)))))]))
;; Pieces from left to right (L2)
(define (visual segs lv)
  (if (not lv) segs
      (for/fold ([ss segs]) ([level (in-range (apply max 0 (map seg-level segs)) 0 -1)])
        (let loop ([ss ss])
          (cond [(null? ss) '()]
                [(>= (seg-level (car ss)) level) (let-values ([(high rest) (splitf-at ss (lambda (s) (>= (seg-level s) level)))]) (append (reverse high) (loop rest)))]
                [else (cons (car ss) (loop (cdr ss)))])))))
;; -> of each piece: (seg first last x), its glyphs that are on this line and where the first of them is
(define (place segs from to x advances)
  (define-values (out _)
    (for/fold ([out '()] [x x]) ([s (in-list segs)])
      (define cs (seg-starts s)) (define n (fxvector-length cs))
      (define (in? i) (let ([c (fxvector-ref cs i)]) (and (fx>= c from) (fx< c to))))
      (define a (let loop ([i 0]) (if (or (fx= i n) (in? i)) i (loop (fx+ i 1)))))
      (define b (let loop ([i n]) (if (or (fx= i a) (in? (fx- i 1))) i (loop (fx- i 1)))))
      (define w (for/fold ([w 0.0]) ([i (in-range (max from (seg-from s)) (min to (seg-to s)))]) (fl+ w (flvector-ref advances i))))
      (values (cons (vector s a b x) out) (fl+ x w))))
  (reverse out))
;; f gets a glyph's index, the pen's x, the cluster, and whether the cluster starts here
(define (walk p advances f)
  (define s (vector-ref p 0)) (define cs (seg-starts s)) (define b (vector-ref p 2))
  (let loop ([i (vector-ref p 1)] [x (vector-ref p 3)] [before -1] [gone 0.0])
    (when (< i b)
      (define c (fxvector-ref cs i))
      (define new? (not (fx= c before)))
      (define start (if (and new? (fx>= before 0)) (fl+ x (flvector-ref advances before)) x))
      (define pen (if new? 0.0 gone))
      (f i (fl+ start pen) c new?)
      (loop (add1 i) start c (fl+ pen (flvector-ref (seg-advances s) i))))))
(define (clusters-of placed from to advances)
  (define all '())
  (for ([p (in-list placed)])
    (define s (vector-ref p 0))
    (walk p advances (lambda (i x c new?) (when new? (set! all (cons (vector c x (flvector-ref advances c) (odd? (seg-level s))) all))))))
  (define starts (sort (map (lambda (v) (vector-ref v 0)) all) <))
  (define next (for/hasheqv ([a (in-list starts)] [b (in-sequences (in-list (if (null? starts) '() (cdr starts))) (in-value to))]) (values a b)))
  (for/vector #:length (length all) ([v (in-list (reverse all))])
    (cluster (vector-ref v 0) (hash-ref next (vector-ref v 0)) (vector-ref v 1) (max 0.0 (vector-ref v 2)) (vector-ref v 3))))

;; ---- what is drawn --------------------------------------------------------------------------------------
(define builder (sk_textblob_builder_new)) (define run-buffer (raw 32))
(define (make-pieces p advances)
  (define line (car p)) (define baseline (floor (+ 0.5 (cadr p))))     ; whole units here too
  (append*
   (for/list ([q (in-list (caddr p))] #:when (seg-font (vector-ref q 0)))
     (define s (vector-ref q 0)) (define a (vector-ref q 1)) (define n (- (vector-ref q 2) a))
     (define r (seg-run s)) (define ink (and (styled-run-ink r) (color-word (styled-run-ink r))))
     (cond
       [(<= n 0) '()]
       [else
        (sk_textblob_builder_alloc_run_pos builder (sized-sk (seg-font s)) n #f run-buffer)
        (define gs (ptr-ref run-buffer _pointer 0)) (define ps (ptr-ref run-buffer _pointer 1))
        (define last-x 0.0)
        (walk q advances
              (lambda (i x c new?)
                (define k (fx- i a))
                (ptr-set! gs _uint16 k (fxvector-ref (seg-glyphs s) i))
                (ptr-set! ps _float (fx* 2 k) (fl+ x (flvector-ref (seg-xs s) i)))
                (ptr-set! ps _float (fx+ 1 (fx* 2 k)) (fl+ baseline (flvector-ref (seg-ys s) i)))
                (set! last-x (fl+ x (flvector-ref (seg-advances s) i)))))
        (define blob (sk_textblob_builder_make builder))
        (define f (seg-font s))
        (cons (piece line ink blob #f)
              (if (styled-run-underline? r)
                  (let ([y (+ baseline (sized-under-at f))]) (list (piece line ink #f (list (vector-ref q 3) (- y (/ (sized-under-thick f) 2)) last-x (+ y (/ (sized-under-thick f) 2))))))
                  '()))]))))
(define dropped (make-will-executor))
(define (let-go!) (when (will-try-execute dropped #f) (let-go!)))
(define (pieces h)
  (or (shaped-pieces h)
      (let ([ps ((shaped-make h))])
        (let-go!)
        (set-shaped-pieces! h ps)
        (define blobs (filter values (map piece-blob ps)))
        (will-register dropped h (lambda (h) (for ([b (in-list blobs)]) (sk_textblob_unref b)) #t))
        ps)))
