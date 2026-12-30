#lang racket/base
;; What the controls share when they draw: text measured, shortened to fit and drawn on one line, a theme's colour by
;; name, and the metrics of the focus ring and of text in a box. Pure: every function draws on a gfx surface
;; it is handed, through gfx.rkt only. The painters of a box and of the
;; focus ring are in paint-kit/base.rkt.
;;
;; Text is a text layout (text-layout.rkt), shaped by the drawing backend, in every control (below).
;; Text that is too wide is shortened with "…" (`fit-text`) and not left to a clip to cut. At text
;; sizes like 15 px the ink runs a few pixels below the font's extent, so every box leaves at least
;; `text-pad-y` below its text.
(require "../base/contract.rkt" "font.rkt" "gfx.rkt" "theme.rkt"
         "color.rkt" "text-layout.rkt" (only-in "../base/text-lib.rkt" grapheme-floor) (only-in "../base/geom.rkt" rect-x rect-w))
(define dim/c (and/c real? (not/c negative?)))
(provide
 (contract-out
  [text-pad-y dim/c]
  [box-pad-x dim/c]
  [box-top (-> real? real? real?)]
  [text-size (->* (string?) (font?) (values real? real?))]
  [text-width (->* (string? real?) (font?) real?)]
  [fit-text (->* (string? real?) (font?) string?)]
  [label-layout (-> string? font? color/c text-layout?)]
  [draw-label! (-> gfx? string? real? real? font? color/c void?)]
  [draw-label-mark! (-> gfx? string? exact-nonnegative-integer? real? real? font? color/c void?)]
  [label-layouts-made (-> exact-nonnegative-integer?)]
  [ink (-> symbol? any/c)]))

(define text-pad-y 3)               ; the least space below text inside a box (the ink runs below the extent)
(define box-pad-x 8)                ; text's inset inside a field or a pop-up
;; Where a box as high as `inner` starts in a height of h, in its middle. An element's edges are on whole pixels, so at a scale
;; such as 1.75 one made for the box may be up to half a unit less high than it; the box still starts at its top.
(define (box-top h inner) (floor (+ (/ (- h inner) 2) 9/20)))

;; ---- text ------------------------------------------------------------------------------------------
;;
;; Every label is a text layout (text-layout.rkt), shaped by the drawing backend: letters are joined and
;; ordered as their script asks, in a button as in a text field. A layout costs about as much as four
;; of the old measurements, so layouts are kept: a label is laid out once for its size and its
;; drawing, and a list's rows are not laid out again when the list is drawn again.

;; One line of s. A line break in a label is drawn as a space.
(define (one-line s)
  (if (for/or ([c (in-string s)]) (memv c '(#\newline #\return #\u2028 #\u2029))) (regexp-replace* #rx"[\n\r\u2028\u2029]" s " ") s))

;; The layouts kept, by text and font, and the places a text may be cut at.
;; Two generations: when the young one is full it becomes the old one, and what was not asked for
;; since the last turn goes. A cache at the edge: it changes no answer, only when the work is done.
(define keep-limit 4096)
(define young (make-hash))
(define old (make-hash))
;; A font as a number, the same for all that are equal, in place of it in a key: to hash a font takes longer than all the rest of a look-up,
;; and each cell of a table is asked for half a dozen times a frame.
(define numbers (make-weak-hasheq))
(define numbers-of-equal (make-weak-hash))
(define next-number 0)
(define (font-number font)
  (or (hash-ref numbers font #f)
      (let ([n (hash-ref! numbers-of-equal font (lambda () (set! next-number (add1 next-number)) next-number))])
        (hash-set! numbers font n)
        n)))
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

;; s as one line in font and ink (a colour or a colour's name), laid out and kept.
(define (label-layout s font ink)
  (text-layout-in-ink (measured s font) ink))
;; The same before its colour is known, which is all a measurement asks. One layout serves every colour, so a label
;; is laid out once, and not again in a new theme.
(define (measured s font)
  (define last last-measured)
  (cond [(and last (eq? font (car last)) (string=? s (text-layout-text (cdr last)))) (cdr last)]
        [else
         (define l
           (kept (cons s (font-number font))
                 (lambda ()
                   (set! made (add1 made))
                   (lay-out-text (list (styled-run (one-line s) font "black"))))))
         (set! last-measured (cons font l))
         l]))
;; The font and the layout asked for last: a label is measured to fit, then to be placed, and then drawn.
(define last-measured #f)
(define (label-width s font) (text-layout-width (measured s font)))

;; The line every label in a font is placed by: a label whose script needs a taller font keeps the
;; baseline of the plain text beside it, and a row of labels has one height.
(define (plain-line font)
  (or (hash-ref plain-lines font #f)
      (let ([line (car (text-layout-lines (measured "Xg" font)))])
        (hash-set! plain-lines font line)
        line)))
(define plain-lines (make-ephemeron-hasheq))     ; a line holds its font

;; s's width, and the height of a line of `font`, as two values. No surface is asked: a layout
;; measures the same at every scale.
(define (text-size s [font (theme-font (current-theme))])
  (values (label-width s font) (layout-line-height (plain-line font))))

;; s, or where it is long a beginning of it that is wider than w: what is asked of a text in so much room costs what the room
;; does, and not what the whole of a long text would (#512).
(define short 256)
(define (enough-of s w font)
  (let loop ([n short])
    (cond [(>= n (string-length s)) s]
          [else (define beginning (substring s 0 (grapheme-floor s n)))
                (if (>= (- (label-width beginning font) w) 1) beginning (loop (* 2 n)))])))
;; s's width where that is at most w, and else some width that is more than w.
(define (text-width s w [font (theme-font (current-theme))]) (label-width (enough-of s w font) font))

;; s with its top left at (x, y), where the top is that of a plain line of `font` (text-size's height).
(define (draw-label! g s x y font color)
  (define l (label-layout s font color))
  (draw-text-layout! g l x (+ y (- (layout-line-baseline (plain-line font))
                                            (layout-line-baseline (car (text-layout-lines l)))))))

;; The line under the letter at place i of s, where draw-label! drew s at (x, y): it is where the layout put the letter,
;; which in joined or right-to-left text no width of a beginning of s gives.
(define (draw-label-mark! g s i x y font color)
  (define-values (w h) (text-size s font))
  (for ([span (in-list (text-layout-selection (label-layout s font color) i (add1 i)))])
    (fill-rect! g color (+ x (rect-x span)) (+ y h -2) (max 1 (rect-w span)) 1)))

;; s, or the longest beginning of it with "…" that fits in w, never drawn under a clip. The cut is
;; between two characters as the reader sees them (never inside an emoji or between a letter and its
;; accent), and at the end of the text as it is read, which in right-to-left text is drawn on the left.
;; Nothing is kept by width: the places s may be cut at are kept, and the width of each beginning once
;; it was asked for, so a column dragged a pixel wider lays nothing out.
(define (fit-text whole w [font (theme-font (current-theme))])
  (define s (if (<= w 0) whole (enough-of whole w font)))
  (cond
    ;; a box is placed on whole device pixels, which at a scale of 1.5 can take a third of a pixel
    ;; from the width its text asked for: text is whole when it is over by less than a pixel
    [(and (<= w 0) (> (string-length s) short)) ""]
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
  (kept (vector 'cuts s (font-number font))
        (lambda ()
          (define l (measured s font))
          (for/fold ([so-far 0] [out '()] #:result out)
                    ([c (in-list (sort (for*/list ([ln (in-list (text-layout-lines l))] [c (in-vector (layout-line-clusters ln))]) c)
                                       < #:key cluster-from))])
            (define upto (+ so-far (cluster-w c)))
            (values upto (cons (cons (cluster-to c) upto) out))))))

;; A role's color now (light or dark, as the app is).
(define (ink role) (theme-color (current-theme) role))
