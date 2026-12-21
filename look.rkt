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
;; Two racket/draw facts from Phase 2 shape the drawing:
;; - text that a clip cuts is drawn differently from text drawn whole, so no control draws text
;;   under a clip: text that is too wide is shortened with "…" (`fit-text`), and the text field
;;   and the list scroll by whole characters and whole rows, drawing only what fits;
;; - at text sizes like 15 px the ink runs a few pixels below the font's extent, so every box
;;   leaves at least `text-pad-y` below its text.
(require racket/class racket/draw racket/contract/base (for-syntax racket/base) "gfx.rkt" "theme.rkt")
;; control-font, control-bold-font, the radii and the list metrics are syntax (below), so a contract
;; cannot wrap them; theme.rkt's accessors, which they call, are contracted.
(define dim/c (and/c real? (not/c negative?)))
(define surface/c (or/c gfx? (is-a?/c dc<%>)))
(define font/c (is-a?/c font%))
(provide
 control-font control-bold-font radius-sm radius-md list-pad list-inset list-indent list-marker
 (contract-out
  [struct cstate ([hover? any/c] [pressed? any/c] [focused? any/c] [enabled? any/c])]
  [plain-state cstate?]
  [focus-width dim/c]
  [focus-margin dim/c]
  [box-height dim/c]
  [text-pad-y dim/c]
  [box-pad-x dim/c]
  [list-row-pad (-> real?)]
  [text-size (->* (surface/c string?) (font/c) (values real? real?))]
  [text-height (->* () (font/c) real?)]
  [fit-text (->* (surface/c string? real?) (font/c) string?)]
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
(define-theme-name control-bold-font (theme-bold-font (current-theme)))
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

;; s's width and height in `font`, as two values.
(define (text-size g s [font control-font])
  (define-values (w h d a) (text-extent (->gfx g) s font))
  (values w h))
(define (text-height [font control-font])
  (define-values (w h) (text-size (measure-gfx) "Xg" font))
  h)

;; s, or the longest prefix of it with "…" that fits in w, never drawn under a clip.
(define (fit-text g0 s w [font control-font])
  (define g (->gfx g0))
  (cond
    [(<= (text-width g s font) w) s]
    [(<= w 0) ""]
    [else
     ;; the longest n with (prefix n)+"…" inside w, by bisection
     (let loop ([lo 0] [hi (string-length s)])
       (if (>= lo hi)
           (if (zero? lo) "…" (string-append (substring s 0 lo) "…"))
           (let ([mid (quotient (+ lo hi 1) 2)])
             (if (<= (text-width g (string-append (substring s 0 mid) "…") font) w)
                 (loop mid hi)
                 (loop lo (sub1 mid))))))]))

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
