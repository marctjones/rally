#lang racket/base
;; What the controls share when they draw: text measured, shortened to fit and drawn on one line, a theme's colour by
;; name, and the metrics of the focus ring and of text in a box. Pure: every function draws on a gfx surface (or a dc<%>)
;; it is handed, through gfx.rkt only, so tests render to a bitmap. racket/draw only. The painters of a box and of the
;; focus ring are in controls/base.rkt.
;;
;; Text is a text layout (text-layout.rkt), shaped by the current shaper, in every control (below).
;; Text that is too wide is shortened with "…" (`fit-text`) and not left to a clip to cut. At text
;; sizes like 15 px the ink runs a few pixels below the font's extent, so every box leaves at least
;; `text-pad-y` below its text.
(require racket/class racket/draw racket/contract/base "gfx.rkt" "theme.rkt"
         "color.rkt" "text-layout.rkt" "pango-text.rkt")
(define dim/c (and/c real? (not/c negative?)))
(define surface/c (or/c gfx? (is-a?/c dc<%>)))
(define font/c (is-a?/c font%))
(provide
 (contract-out
  [focus-width dim/c]
  [focus-margin dim/c]
  [text-pad-y dim/c]
  [box-pad-x dim/c]
  [text-size (->* (string?) (font/c) (values real? real?))]
  [fit-text (->* (string? real?) (font/c) string?)]
  [label-layout (-> string? font/c color/c text-layout?)]
  [draw-label! (-> surface/c string? real? real? font/c color/c void?)]
  [label-layouts-made (-> exact-nonnegative-integer?)]
  [ink (-> symbol? any/c)]))

(define focus-width 2)              ; the keyboard focus ring, lists and segments alike

;; How far a control's focus ring reaches outside its box: the ring is `focus-width` (2 px) wide, one pixel outside it.
;; A control's size is its box's, and it says this as its #:overflow while the ring shows (controls/base.rkt, #272).
(define focus-margin (+ focus-width 1))
(define text-pad-y 3)               ; the least space below text inside a box (the ink runs below the extent)
(define box-pad-x 8)                ; text's inset inside a field or a pop-up

;; ---- text ------------------------------------------------------------------------------------------
;;
;; Every label is a text layout (text-layout.rkt), shaped by the current shaper: letters are joined and
;; ordered as their script asks, in a button as in a text field. A layout costs about as much as four
;; of the old measurements, so layouts are kept: a label is laid out once for its size and its
;; drawing, and a list's rows are not laid out again when the list is drawn again.

;; One line of s. A line break in a label is drawn as a space.
(define (one-line s) (if (regexp-match? #rx"[\n\r\u2028\u2029]" s) (regexp-replace* #rx"[\n\r\u2028\u2029]" s " ") s))

;; The layouts kept, by text, font and shaper, and the places a text may be cut at.
;; Two generations: when the young one is full it becomes the old one, and what was not asked for
;; since the last turn goes. A cache at the edge: it changes no answer, only when the work is done.
(define keep-limit 4096)
(define young (make-hash))
(define old (make-hash))
(define made 0)
;; How many layouts were made since the program began: what a benchmark counts.
(define (label-layouts-made) made)
(define (kept key make)
  (cond [(hash-ref young key #f)]
        [else
         (define v (or (hash-ref old key #f) (make)))
         (when (>= (hash-count young) keep-limit)
           (set! old young)
           (set! young (make-hash)))
         (hash-set! young key v)
         v]))

;; What a font is, as data: two themes make their fonts apart, and text in two fonts that are alike is
;; laid out once.
(define font-keys (make-weak-hasheq))
(define (font-key f)
  (hash-ref! font-keys f
             (lambda ()
               (list (send f get-face) (send f get-family) (send f get-size #t) (send f get-weight) (send f get-style)
                     (send f get-underlined) (send f get-feature-settings)))))

;; s as one line in font and ink (a colour or a colour's name), laid out and kept.
(define (label-layout s font ink)
  (text-layout-in-ink (measured s font) ink))
;; The same before its colour is known, which is all a measurement asks. One layout serves every colour, so a label
;; is laid out once, and not again in a new theme.
(define (measured s font)
  (define shaper (current-text-shaper))
  (kept (vector s (font-key font) shaper)
        (lambda ()
          (set! made (add1 made))
          (lay-out-text shaper (list (styled-run (one-line s) font "black"))))))
(define (label-width s font) (text-layout-width (measured s font)))

;; The line every label in a font is placed by: a label whose script needs a taller font keeps the
;; baseline of the plain text beside it, and a row of labels has one height.
(define (plain-line font)
  (kept (vector 'line (font-key font) (current-text-shaper))
        (lambda () (car (text-layout-lines (measured "Xg" font))))))

;; s's width, and the height of a line of `font`, as two values. No surface is asked: a layout
;; measures the same at every scale.
(define (text-size s [font (theme-font (current-theme))])
  (values (label-width s font) (layout-line-height (plain-line font))))

;; s with its top left at (x, y), where the top is that of a plain line of `font` (text-size's height).
(define (draw-label! g0 s x y font color)
  (define l (label-layout s font color))
  (draw-text-layout! (->gfx g0) l x (+ y (- (layout-line-baseline (plain-line font))
                                            (layout-line-baseline (car (text-layout-lines l)))))))

;; s, or the longest beginning of it with "…" that fits in w, never drawn under a clip. The cut is
;; between two characters as the reader sees them (never inside an emoji or between a letter and its
;; accent), and at the end of the text as it is read, which in right-to-left text is drawn on the left.
;; Nothing is kept by width: the places s may be cut at are kept, and the width of each beginning once
;; it was asked for, so a column dragged a pixel wider lays nothing out.
(define (fit-text s w [font (theme-font (current-theme))])
  (cond
    ;; a box is placed on whole device pixels, which at a scale of 1.5 can take a third of a pixel
    ;; from the width its text asked for: text is whole when it is over by less than a pixel
    [(< (- (label-width s font) w) 1) s]
    [(<= w 0) ""]
    [else
     (define room (- w (label-width "…" font)))
     (define (with-dots end) (string-append (substring s 0 end) "…"))
     ;; from the longest beginning the first guess allows, the first that fits when laid out with its "…"
     (or (for/first ([cut (in-list (cuts s font))]
                     #:when (<= (cdr cut) room)
                     #:when (<= (label-width (with-dots (car cut)) font) w))
           (with-dots (car cut)))
         "…")]))
;; Where s may be cut, the longest beginning first: each the end of a character as the reader sees it,
;; with the width of the text up to there in the whole layout. That width is a first guess: the
;; letters before a cut may be shaped otherwise once the rest is gone.
(define (cuts s font)
  (kept (vector 'cuts s (font-key font) (current-text-shaper))
        (lambda ()
          (define l (measured s font))
          (for/fold ([so-far 0] [out '()] #:result out)
                    ([c (in-list (sort (for*/list ([ln (in-list (text-layout-lines l))] [c (in-vector (layout-line-clusters ln))]) c)
                                       < #:key cluster-from))])
            (define upto (+ so-far (cluster-w c)))
            (values upto (cons (cons (cluster-to c) upto) out))))))

;; A role's color now (light or dark, as the app is).
(define (ink role) (theme-color (current-theme) role))
