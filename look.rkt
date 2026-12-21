#lang racket/base
;; The look every control shares: the font, the metrics, the state a control is drawn in, and the
;; parts several controls draw (the box, the focus ring, text that fits). Pure: every function draws
;; on a gfx surface (or a dc<%>) it is handed, through gfx.rkt only, so tests render any state to a
;; bitmap. racket/draw only.
;;
;; The rules: square by default, radius-sm on inputs, radius-md on buttons, 1 px rules, no shadows,
;; one accent, and keyboard focus a 2 px accent ring -- a change of shape, not only of color.
;; Colors, the fonts and the radii and list metrics come from the theme (theme.rkt) when a control
;; is drawn, so light and dark follow the app's theme with no restyling step. `control-font`, the
;; radii and the list metrics name the current theme's: they are read each time they are used.
;;
;; Text is a text layout (text-layout.rkt), shaped by the current shaper, in every control (below).
;; Text that is too wide is shortened with "…" (`fit-text`) and not left to a clip to cut. At text
;; sizes like 15 px the ink runs a few pixels below the font's extent, so every box leaves at least
;; `text-pad-y` below its text.
(require racket/class racket/draw racket/contract/base (for-syntax racket/base) "gfx.rkt" "theme.rkt"
         "color.rkt" "text-layout.rkt" "pango-text.rkt")
;; control-font, the radii and the list metrics are syntax (below), so a contract
;; cannot wrap them; theme.rkt's accessors, which they call, are contracted.
(define dim/c (and/c real? (not/c negative?)))
(define surface/c (or/c gfx? (is-a?/c dc<%>)))
(define font/c (is-a?/c font%))
(provide
 control-font radius-sm radius-md list-pad list-inset list-indent list-marker
 (contract-out
  [struct cstate ([hover? any/c] [pressed? any/c] [focused? any/c] [enabled? any/c])]
  [plain-state cstate?]
  [focus-width dim/c]
  [focus-margin dim/c]
  [box-height dim/c]
  [text-pad-y dim/c]
  [box-pad-x dim/c]
  [list-row-pad (-> real?)]
  [text-size (->* (string?) (font/c) (values real? real?))]
  [fit-text (->* (string? real?) (font/c) string?)]
  [label-layout (-> string? font/c color/c text-layout?)]
  [draw-label! (-> surface/c string? real? real? font/c color/c void?)]
  [label-layouts-made (-> exact-nonnegative-integer?)]
  [draw-box! (->* (surface/c real? real? real? real?)
                  (#:fill (or/c #f symbol?) #:line (or/c #f symbol?) #:radius real?) any)]
  [draw-focus-ring! (->* (surface/c real? real? real? real?) (#:radius real?) any)]
  [ground! (-> surface/c real? real? symbol? any)]
  [ink (-> symbol? any/c)]
  [text-ink (->* (cstate?) (symbol?) any/c)]))

;; The state a control is drawn in. focused?: it has the keyboard focus (the ring shows).
(struct cstate (hover? pressed? focused? enabled?) #:transparent)
(define plain-state (cstate #f #f #f #t))

;; Names that read the current theme each time they are used (theme.rkt's current-theme).
(define-syntax-rule (define-theme-name name expr)
  (define-syntax name
    (make-set!-transformer
     (lambda (stx)
       (syntax-case stx ()
         [(_ . args) #'(expr . args)]
         [_ (identifier? stx) #'expr])))))
(define-theme-name control-font (theme-font (current-theme)))
(define-theme-name radius-sm (theme-metric (current-theme) 'radius-sm))
(define-theme-name radius-md (theme-metric (current-theme) 'radius-md))
(define-theme-name list-pad (theme-metric (current-theme) 'list-pad))
(define-theme-name list-inset (theme-metric (current-theme) 'list-inset))
(define-theme-name list-indent (theme-metric (current-theme) 'list-indent))
(define-theme-name list-marker (theme-metric (current-theme) 'list-marker))
(define (list-row-pad) (theme-metric (current-theme) 'list-row-pad))
(define focus-width 2)              ; the keyboard focus ring, lists and segments alike

;; Room around a control's box for its focus ring: the ring is `focus-width` (2 px) wide, one
;; pixel outside the box, so a control's canvas is its box plus this much on every side.
(define focus-margin (+ focus-width 1))
(define box-height 22)              ; a push button's, a field's and a pop-up's box: macOS's regular size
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

;; The layouts kept, by text, font, colour and shaper; the widths by text and font; the places a text
;; may be cut at.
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
  (or (hash-ref font-keys f #f)
      (let ([k (list (send f get-face) (send f get-family) (send f get-size #t) (send f get-weight) (send f get-style)
                     (send f get-underlined) (send f get-feature-settings))])
        (hash-set! font-keys f k)
        k)))

;; s as one line in font and ink (a colour or a colour's name), laid out and kept.
(define (label-layout s font ink)
  (define c (if (string? ink) (or (send the-color-database find-color ink) (make-color 0 0 0)) ink))
  (define shaper (current-text-shaper))
  (kept (vector s (font-key font) (send c red) (send c green) (send c blue) (send c alpha) shaper)
        (lambda ()
          (set! made (add1 made))
          (define l (lay-out-text shaper (list (styled-run (one-line s) font c))))
          (kept (vector 'width s (font-key font) shaper) (lambda () (text-layout-width l)))
          l)))
;; s's width in font, whatever its colour: a label is measured before its colour is known, and a new
;; theme changes colours and no width.
(define (label-width s font)
  (define shaper (current-text-shaper))
  (kept (vector 'width s (font-key font) shaper) (lambda () (text-layout-width (label-layout s font (ink 'text))))))

;; The line every label in a font is placed by: a label whose script needs a taller font keeps the
;; baseline of the plain text beside it, and a row of labels has one height.
(define (plain-line font)
  (kept (vector 'line (font-key font) (current-text-shaper))
        (lambda () (car (text-layout-lines (label-layout "Xg" font (ink 'text)))))))

;; s's width, and the height of a line of `font`, as two values. No surface is asked: a layout
;; measures the same at every scale.
(define (text-size s [font control-font])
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
(define (fit-text s w [font control-font])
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
          (define l (label-layout s font (ink 'text)))
          (for/fold ([so-far 0] [out '()] #:result out)
                    ([c (in-list (sort (for*/list ([ln (in-list (text-layout-lines l))] [c (in-vector (layout-line-clusters ln))]) c)
                                       < #:key cluster-from))])
            (define upto (+ so-far (cluster-w c)))
            (values upto (cons (cons (cluster-to c) upto) out))))))

;; A role's color now (light or dark, as the app is).
(define (ink role) (theme-color (current-theme) role))
;; The text color for a control in state st: `role` when enabled, else the disabled ink.
(define (text-ink st [role 'text]) (if (cstate-enabled? st) (ink role) (ink 'text-disabled)))

;; Fills the whole surface with `role` (a test's ground; a control on a window draws none and
;; lets the window's own ground show through its transparent canvas).
(define (ground! g w h role) (fill-rect! (->gfx g) (ink role) 0 0 w h))

;; A box with a 1 px outline: fill `fill` (a role or #f), outline `line` (a role), corners `radius`.
;; The outline sits on half pixels so it is one device row crisp at 1x.
(define (draw-box! g0 x y w0 h0 #:fill [fill 'surface] #:line [line 'stroke] #:radius [radius radius-sm])
  (define g (->gfx g0))
  (define w (max 0 w0)) (define h (max 0 h0))
  (gfx-set-smoothing! g 'smoothed)
  (when fill (fill-rounded-rect! g (ink fill) x y w h radius))
  (when line (stroke-rounded-rect! g (ink line) 1 (+ x 0.5) (+ y 0.5) (max 0 (- w 1)) (max 0 (- h 1)) radius))
  (gfx-set-smoothing! g 'aligned))

;; The keyboard focus ring around the box (x y w h): 2 px of accent, one pixel outside it.
(define (draw-focus-ring! g0 x y w h #:radius [radius radius-sm])
  (define g (->gfx g0))
  (define off (+ 1 (/ focus-width 2)))
  (gfx-set-smoothing! g 'smoothed)
  (stroke-rounded-rect! g (ink 'accent) focus-width (- x off) (- y off) (+ w (* 2 off)) (+ h (* 2 off))
                        (+ radius off))
  (gfx-set-smoothing! g 'aligned))
