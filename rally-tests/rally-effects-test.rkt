#lang racket/base
;; Paints, shadows and opacity (docs/DESIGN.md §6; rally #21, #260, #261): the values and what lies between two of them,
;; what the drawing surface makes of them, and that a window shows after each change what painting all of it would.
(require rackunit "pixels.rkt" racket/list racket/math
         "../rally/private/drawing/color.rkt" (except-in "../rally/private/drawing/paint.rkt" linear-gradient shadow) (only-in (submod "../rally/private/drawing/paint.rkt" checked) linear-gradient shadow) "../rally/private/drawing/effect.rkt" "../rally/private/drawing/motion.rkt" "../rally/private/base/geom.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/mechanisms/style.rkt" "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording)
         "../rally/private/drawing/display-difference.rkt" "../rally/private/tree/element.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/elements/button.rkt" "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/popup.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/controls/text-area.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt"
         (only-in "../rally/private/mechanisms/input.rkt" event-type pointer-event-x pointer-event-y))

(define black (parse-color "black"))
(define (alpha-of c) (rgba-alpha c))

;; ---- values -----------------------------------------------------------------------------------------

(test-case "between two values: numbers, colours, gradients and shadows"
  (check-equal? (interpolate 2 4 1/2) 3)
  (check-equal? (interpolate "black" "white" 0) "black")
  (check-equal? (interpolate "black" "white" 1) "white")
  (check-equal? (color->hex (interpolate "#000000" "#FFFFFF" 1/5)) "#333333")
  (define red-out (interpolate "#FF0000" #f 1/2))
  (check-equal? (list (rgba-red red-out) (rgba-green red-out) (alpha-of red-out)) '(255 0 0.5) "to nothing keeps the hue")
  (define g (linear-gradient (list (cons 0 "black") (cons 1 "white")) #:from 'left))
  (define h (linear-gradient (list (cons 0 "white") (cons 1 "white")) #:from 'left))
  (check-equal? (gradient-stops (interpolate g h 1/5)) (list (cons 0 (parse-color "#333333")) (cons 1 (parse-color "white"))))
  (check-equal? (gradient-stops (interpolate "white" g 0.999999)) (gradient-stops g) "a colour becomes a gradient")
  (check-equal? (map car (gradient-stops (interpolate g (linear-gradient (list (cons 0 "red") (cons 1/2 "red") (cons 1 "red")) #:from 'left) 1/2)))
                '(0 1/2 1) "each has the other's stops")
  (define round (radial-gradient (gradient-stops g)))
  (check-false (mixable? g round))
  (check-eq? (interpolate g round 1/4) round "two that run otherwise change at once")
  (define low (shadow #:y 2 #:blur 4 #:color "black")) (define high (shadow #:y 8 #:blur 16 #:color "black"))
  (define mid (interpolate low (list high low) 1/2))
  (check-equal? (map shadow-y mid) '(5 2))
  (check-equal? (map (lambda (s) (alpha-of (shadow-color s))) mid) '(1.0 0.5) "one with no partner fades")
  (check-equal? (shadow-y (interpolate low high 1/2)) 5)
  (check-equal? (shadow-blur (interpolate high (shadow #:color "black") 3/2)) 0 "a curve that goes past the end")
  (check-equal? (map (lambda (p) (mixable? (car p) (cdr p))) (list (cons low #f) (cons '() low) (cons low "red") (cons g #f) (cons g 1)))
                '(#t #t #f #t #f)))

(test-case "how far shadows reach, and what is refused"
  (define-values (l t r b) (shadow-reach (list (shadow #:y 8 #:blur 16) (shadow #:x -30 #:blur 2))))
  (check-equal? (list l t r b) (list 34 17 25 33))
  (check-exn exn:fail:contract? (lambda () (linear-gradient '())))
  (check-exn exn:fail:contract? (lambda () (linear-gradient (list (cons 1 "red") (cons 0 "blue")))))
  (check-exn exn:fail:contract? (lambda () (shadow #:blur -1)))
  (check-false (paint/c (linear-gradient (list (cons 0 'accent)))) "a surface takes colours, not roles"))

;; ---- drawing ----------------------------------------------------------------------------------------

(define (bytes-of bm)
  (define s (inexact->exact (image-scale bm)))
  (define-values (w h) (values (* s (image-width bm)) (* s (image-height bm))))
  (define bs (make-bytes (* 4 w h)))
  (get-argb-pixels bm 0 0 w h bs #:unscaled? #t)
  bs)
;; Where two pictures differ, as their number of bytes, the first and the largest difference; #f: nowhere.
(define (differ a b)
  (define ds (for/list ([x (in-bytes a)] [y (in-bytes b)] [i (in-naturals)] #:unless (= x y)) (cons i (abs (- x y)))))
  (and (pair? ds) (list (length ds) (caar ds) (apply max (map cdr ds)))))
(define (picture draw #:scale [scale 1] #:size [n 60])
  (define bm (make-image n n #:scale scale #:opaque? #t))
  (define g (image-gfx bm))
  (fill-rect! g "white" 0 0 n n)
  (draw g)
  bm)
(define (grey bm x y) (let ([px (make-bytes 4)]) (get-argb-pixels bm x y 1 1 px) (bytes-ref px 1)))

(define (everything g)
  (draw-shadow! g (list (shadow #:y 3 #:blur 8 #:color "#80000000")) 12 12 30 24 5)
  (fill-rounded-rect! g (linear-gradient (list (cons 0 "red") (cons 1 "blue")) #:from 'top-left) 12 12 30 24 5)
  (stroke-rounded-rect! g (linear-gradient (list (cons 0 "black") (cons 1 "white")) #:from 'bottom #:length 3) 1 12.5 12.5 29 23 5)
  (call-with-opacity g 1/2 5 30 40 25 (lambda () (fill-rect! g "green" 5 30 20 20) (fill-rect! g "green" 15 35 30 20))))

(test-case "a recording draws what was drawn, whole and in parts"
  (for ([scale '(1 2)])
    (define whole (bytes-of (picture everything #:scale scale)))
    (define ops (let ([g (recording-gfx (measure-gfx))]) (everything g) (recorded g)))
    (check-false (differ (bytes-of (picture (lambda (g) (draw-list! g ops 0 0)) #:scale scale)) whole))
    ;; a pixel of a gradient that runs across may be 1 of 255 off
    (define parts (differ (bytes-of (picture #:scale scale
                                     (lambda (g)
                                       (for* ([x '(0 20 40)] [y '(0 30)])
                                         (call-with-clip g x y 20 30 (lambda () (draw-list! g ops 0 0)))))))
                          whole))
    (check-true (or (not parts) (= (third parts) 1)) (format "in parts at ~ax: ~a" scale parts))))

(test-case "a colour may be written \"#RRGGBB\", as its contract says"
  (check-equal? (grey (picture (lambda (g) (fill-rect! g "#C0C0C0" 0 0 60 60))) 30 30) 192)
  (check-equal? (grey (picture (lambda (g) (stroke-line! g "#C0C0C0" 10 0 30 60 30))) 30 30) 192))

(test-case "a shadow is dark at its box, fades outside it, and stays within its reach"
  (define s (list (shadow #:blur 12 #:color "black")))
  (define bm (picture (lambda (g) (draw-shadow! g s 20 20 20 20 0))))
  (check-true (< (grey bm 30 30) (grey bm 30 18) (grey bm 30 12) 255))
  (define-values (l t r b) (shadow-reach s))
  (define reach (rect (- 20 l) (- 20 t) (+ 20 l r) (+ 20 t b)))
  (for* ([x 60] [y 60] #:unless (rect-contains? reach x y)) (check-equal? (grey bm x y) 255))
  (check-true (<= 118 (grey bm 30 20) 140) "half as strong at the edge")
  (define hard (picture (lambda (g) (draw-shadow! g (list (shadow #:x 5 #:color "black")) 20 20 20 20 0))))
  (check-equal? (list (grey hard 24 30) (grey hard 25 30) (grey hard 44 30) (grey hard 45 30)) '(255 0 0 255) "one with no blur is the box"))

(test-case "a large box's shadow is that of a small one, stretched between the corners"
  (define s (list (shadow #:blur 6 #:color "black")))
  (define (across w) (define bm (picture #:size 200 (lambda (g) (draw-shadow! g s 20 20 w 100 4)))) (for/list ([x 40]) (grey bm x 70)))
  (check-equal? (across 60) (across 150)))

(test-case "a group is one picture: what overlaps in it does not show through"
  (define bm (picture (lambda (g)
                        (call-with-opacity g 1/2 0 0 60 60
                          (lambda () (fill-rect! g "black" 0 0 40 40) (fill-rect! g "black" 20 20 40 40))))))
  (check-equal? (grey bm 30 30) (grey bm 10 10))
  (check-true (<= 126 (grey bm 30 30) 129))
  (check-equal? (grey (picture (lambda (g) (call-with-opacity g 0 0 0 60 60 (lambda () (fill-rect! g "black" 0 0 60 60))))) 5 5) 255))

(test-case "lists that differ in a shadow or in a group differ where those show"
  (define (record draw) (let ([g (recording-gfx (measure-gfx))]) (draw g) (recorded g)))
  (define area (rect 0 0 100 100))
  (define ((lifted y) g) (draw-shadow! g (list (shadow #:y y #:blur 4 #:color "black")) 40 40 20 20 0))
  (define d (display-difference (record (lifted 0)) (record (lifted 2)) area))
  (check-true (and (pair? d) (andmap (lambda (r) (equal? r (rect-intersect r (rect 32 32 36 38)))) d)) (format "~a" d))
  (define ((group alpha color) g)
    (call-with-opacity g alpha 10 10 50 50 (lambda () (fill-rect! g "red" 10 10 5 5) (fill-rect! g color 40 40 5 5))))
  (for ([r (in-list (display-difference (record (group 1/2 "red")) (record (group 1/2 "blue")) area))])
    (check-true (> (rect-x r) 30) "only the box in it that changed"))
  (check-equal? (display-difference (record (group 1/2 "red")) (record (group 1/3 "red")) area) (list (rect 9 9 52 52))))

;; ---- in a window --------------------------------------------------------------------------------------

;; After a frame, the window shows what painting all of it gives.
;; off: how far of 255 a pixel may be off.
(define (check-whole hl [what ""] #:off [off 0])
  (headless-frame! hl)
  (define parts (bytes-of (headless-picture hl)))
  (headless-paint-all! hl)
  (define d (differ parts (bytes-of (headless-picture hl))))
  (check-false (and d (> (third d) off) d) what))
(define (covers? damage r) (for/or ([d (in-list damage)]) (let ([both (rect-intersect d r)]) (and (= (rect-w both) (rect-w r)) (= (rect-h both) (rect-h r))))))
(define lift (shadow #:y 4 #:blur 8 #:color "black"))
(define (box key #:shadow [s #f] . kids)
  (apply column #:key key #:width 40 #:height 20 #:shadow s #:backdrop (lambda (el g w h) (fill-rect! g "#8899AA" 0 0 w h)) kids))

(test-case "a shadow is repainted outside its element when it changes, and nothing else is for a change within"
  (define b (box 'b #:shadow lift))
  (define hl (make-headless (column #:padding 50 #:align 'start b) #:width 200 #:height 120))
  (define reach (rect 37 41 66 46))        ; the box at 50 50, by shadow-reach
  (set-property! b 'shadow #f)
  (check-true (covers? (headless-frame! hl) reach) "gone")
  (check-whole hl)
  (set-property! b 'shadow (list lift))
  (check-true (covers? (headless-frame! hl) reach) "there again")
  (check-whole hl)
  (invalidate! b '(paint))
  (check-equal? (headless-frame! hl) (list (rect 50 50 40 20)) "a new picture in the box is damage in the box")
  (set-property! b 'visible? #f)
  (check-true (covers? (headless-frame! hl) reach) "hidden")
  (check-whole hl))

(test-case "a shadow goes with the element that moves, comes or leaves, and with what holds it"
  (define b (box 'b #:shadow lift))
  (define pad (column #:width 20 #:height 20))
  (define inner (row #:padding 5 b))
  (define top (column #:padding 30 #:align 'start pad inner))
  (define hl (make-headless top #:width 200 #:height 160 #:scale 2))
  (set-property! pad 'height 45) (check-whole hl "what holds it moved")
  (set-property! b 'width 70) (check-whole hl "grown")
  (remove-child! inner b) (check-whole hl "taken out")
  (append-child! inner b) (check-whole hl "put back")
  (remove-child! top inner) (check-whole hl "taken out with what holds it")
  (append-child! top inner) (check-whole hl)
  (set-property! inner 'opacity 1/2) (check-whole hl "in a group")
  (set-property! inner 'opacity 0) (check-whole hl "in one that does not show")
  (set-property! inner 'opacity 1) (check-whole hl))

(test-case "what clips an element clips its shadow"
  (define b (box 'b #:shadow (shadow #:blur 20 #:color "black")))
  (define area (scroll-area (column #:padding 5 #:align 'start b (column #:height 300)) #:width 80 #:height 40))
  (define hl (make-headless (column #:padding 40 #:align 'start area) #:width 200 #:height 160 #:theme light-theme))
  (define bm (headless-picture hl))
  (check-equal? (grey bm 38 60) (grey bm 5 5) "outside the area is the window's ground")
  (check-true (< (grey bm 42 60) (grey bm 5 5)))
  (root-pointer! (headless-root hl) 'wheel 60 60 #:dy -1)
  (check-whole hl "scrolled"))

;; A ring 3 px outside what has the focus, whichever way the type is painted.
(define (ring-width el) (if (has-state? el 'focused) 3 0))
(define (paint-ringed el g w h)
  (fill-rect! g (property el 'tint) 0 0 w h)
  (when (has-state? el 'focused) (stroke-rounded-rect! g "black" 2 -2 -2 (+ w 4) (+ h 4) 4)))
(define-element ringed
  #:properties (properties [tint "red" paint])
  #:focusable? #t #:paint paint-ringed #:overflow ring-width)
(define-element ringed-boundary
  #:properties (properties [tint "red" paint])
  #:focusable? #t #:paint paint-ringed #:overflow ring-width #:repaint-boundary? #t)
(define-element ringed-differing
  #:properties (properties [tint "red" paint])
  #:focusable? #t #:paint paint-ringed #:overflow ring-width #:damage-differences? #t)

(test-case "what a painter draws outside its element's bounds, as far as its type says, comes and goes with it"
  (for ([make (in-list (list ringed ringed-boundary ringed-differing))])
    (define a (make #:width 40 #:height 20)) (define b (make #:width 40 #:height 20 #:tint "blue"))
    (define held (row #:padding 10 a))
    (define hl (make-headless (column #:padding 20 #:gap 4 #:align 'start held b) #:width 160 #:height 120))
    (define (dark? x y) (< (grey (headless-picture hl) x y) 60))
    (define before (bytes-of (headless-picture hl)))
    (root-focus! (headless-root hl) a)
    (check-whole hl "focused")
    (check-true (dark? 50 28) "the ring is above the element")
    (set-property! a 'tint "green")
    (check-whole hl "painted again")
    (set-property! held 'padding 14)
    (check-whole hl "moved")
    (set-property! held 'opacity 1/2)
    (check-whole hl "in a group")
    (set-property! held 'clip-children? #t)
    (check-whole hl "clipped")
    (root-focus! (headless-root hl) b)
    (check-whole hl "the focus moved")
    (set-property! b 'visible? #f)
    (check-whole hl "hidden")
    (set-property! b 'visible? #t) (set-property! held 'padding 10) (set-property! held 'opacity 1)
    (set-property! held 'clip-children? #f) (set-property! a 'tint "red")
    (root-focus! (headless-root hl) #f)
    (check-whole hl "unfocused")
    (check-equal? (bytes-of (headless-picture hl)) before "nothing of a ring is left")))

;; A mark over the children, in the way each kind of type is painted.
(define (paint-mark el g w h) (when (property el 'mark) (fill-rect! g "black" 0 (property el 'mark) w 2)))
(define (paint-ground el g w h) (fill-rect! g "white" 0 0 w h))
(define-element marked
  #:properties (properties [mark #f paint]) #:paint paint-ground #:paint-over paint-mark)
(define-element marked-differing
  #:properties (properties [mark #f paint]) #:paint paint-ground #:paint-over paint-mark
  #:damage-differences? #t #:repaint-boundary? #t #:child-boundaries? #t)

(test-case "what a type paints over its children is above them, moves and goes, and is replayed"
  (for ([make (in-list (list marked marked-differing))])
    (define child (column #:width 60 #:height 40 #:backdrop (lambda (el g w h) (fill-rect! g "red" 0 0 w h))))
    (define m (make #:width 60 #:height 40 child))
    (define hl (make-headless (column #:padding 20 #:align 'start m) #:width 120 #:height 90))
    (define (red-at y) (define px (make-bytes 4)) (get-argb-pixels (headless-picture hl) 50 (+ 20 y) 1 1 px) (bytes-ref px 1))
    (define before (bytes-of (headless-picture hl)))
    (set-property! m 'mark 10)
    (check-whole hl "marked")
    (check-equal? (map red-at '(9 10 11 12)) '(255 0 0 255))
    (invalidate! child '(paint))
    (check-whole hl "the child painted again")
    (check-equal? (red-at 10) 0)
    (set-property! m 'mark 30)
    (check-whole hl "moved")
    (check-equal? (map red-at '(10 30)) '(255 0))
    (set-property! m 'mark #f)
    (check-whole hl "gone")
    (check-equal? (bytes-of (headless-picture hl)) before)))

(test-case "random changes to a tree of shadows and groups: the window is always whole"
  (define ((pick . xs)) (list-ref xs (random (length xs))))
  (define shadows (pick #f lift (list lift (shadow #:x -3 #:blur 2 #:color "#80FF0000")) 'shadow-flyout))
  (define opacities (pick 0 1/4 1/2 1 1))
  (define boxes (for/list ([i 6]) (box i #:shadow (shadows) (text (format "~a" i)))))
  (define rows (for/list ([bs (list (take boxes 3) (drop boxes 3))]) (apply row #:gap 12 #:padding 6 bs)))
  (define top (apply column #:gap 8 #:padding 16 #:align 'start rows))
  (define hl (make-headless top #:width 240 #:height 140 #:theme light-theme))
  (for ([i 60])
    (define b (list-ref boxes (random 6)))
    (case (random 7)
      [(0) (set-property! b 'shadow (shadows))]
      [(1) (set-property! b 'opacity (opacities))]
      [(2) (set-property! b 'width (+ 20 (random 50)))]
      [(3) (set-property! (list-ref rows (random 2)) 'opacity (opacities))]
      [(4) (set-property! b 'visible? (zero? (random 2)))]
      [(5) (let ([p (element-parent b)]) (remove-child! p b) (append-child! (list-ref rows (random 2)) b))]
      [(6) (root-set-theme! (headless-root hl) ((pick light-theme dark-theme high-contrast-theme)))])
    (check-whole hl (format "step ~a" i))))

(test-case "an element style gives a shadow and an opacity, by state, and one rule turns a popup's off"
  (define t (theme-refine light-theme 'button (element-style [#:states (hover) shadow 'shadow-card opacity 1/2])))
  (define b (button "OK"))
  (define hl (make-headless (column #:padding 20 #:align 'start b) #:theme t))
  (define before (bytes-of (headless-picture hl)))
  (headless-move! hl 35 32)
  (check-whole hl "hovered")
  (check-false (equal? before (bytes-of (headless-picture hl))))
  (headless-move! hl 300 250)
  (check-whole hl "left")
  (check-equal? (bytes-of (headless-picture hl)) before)
  ;; the shadow follows the button's box, which is in the middle of a taller button
  (define o ((element-type-outline button-type) b 60 40))
  (check-equal? (list (rect-x o) (rect-w o) (* 2 (rect-y o))) (list 0 60 (- 40 (rect-h o)))))

(test-case "a style's transition covers a gradient, a shadow and an opacity, and the window is whole all the way"
  (define line (linear-gradient (list (cons 0 'stroke) (cons 1 'accent))))
  (define t
    (theme-refine light-theme 'button
                  (list (style-rule 'transition (transition 100 #:easing 'linear) 'shadow #f)
                        (style-rule #:states '(hover) 'border line 'opacity 1/2 'shadow (shadow #:y 8 #:blur 12 #:color "black")))))
  (define now 1000)
  (define b (button "OK" #:key 'b))
  (define hl (make-headless (column #:padding 30 #:align 'start b) #:width 140 #:height 100 #:theme t #:clock (lambda () now)))
  (define r (headless-root hl))
  (define (at ms) (set! now (+ 1000 ms)) (check-whole hl (format "at ~a" ms)))
  (define (below) (grey (headless-picture hl) 45 (exact-round (+ 5 (rect-y (element-absolute-bounds b)) (rect-h (element-bounds b))))))
  (define ground (below))
  (check-false (root-needs-frame? r) "a first showing is at once")
  (headless-move! hl 45 42)
  (at 0)
  (check-equal? (below) ground "nothing yet")
  (define darks (for/list ([ms '(25 50 75 100)]) (at ms) (below)))
  (check-true (apply > ground darks) (format "~a" darks))
  (check-false (root-needs-frame? r) "there, and no more frames")
  (headless-move! hl 130 95)
  (at 150)
  (check-true (< (last darks) (below) ground) "half way back")
  (at 200)
  (check-equal? (below) ground)
  (check-false (root-needs-frame? r)))

(test-case "a popup throws a shadow while it is open, unless the theme says not"
  (define (open-with theme)
    (define r (column #:key 'under))
    (define hl (make-headless r #:width 300 #:height 200 #:theme theme))
    (define ground (bytes-of (headless-picture hl)))
    (define p (column #:style 'menu #:width 100 #:height 60 #:backdrop (lambda (el g w h) (fill-rect! g "white" 0 0 w h))))
    (root-open-overlay! (headless-root hl) p #:anchor (rect 80 60 0 0))
    (check-whole hl "open")
    (define beside (grey (headless-picture hl) 130 124))
    (root-close-overlay! (headless-root hl) p)
    (headless-frame! hl)
    (check-true (equal? (bytes-of (headless-picture hl)) ground) "nothing of it is left")
    beside)
  (define plain (open-with (theme-refine light-theme 'menu (element-style [shadow #f]))))
  (check-true (< (open-with light-theme) plain)))

;; ---- a focus ring past the edge of what clips (#319) ----------------------------------------------------

;; The ring in a colour that nothing else has: the theme's own may be that of a text or of a box's edge.
(define ring (parse-color "#ff00ff"))
(define ring-theme
  (for/fold ([t light-theme]) ([type (in-list '(button text-view text-field))])
    (theme-refine t type (element-style [focus ring focus-inner #f]))))
(define (ring-at? hl x y)
  (define bm (headless-picture hl)) (define px (make-bytes 4))
  (get-argb-pixels bm (inexact->exact (floor x)) (inexact->exact (floor y)) 1 1 px)
  (equal? (subbytes px 1) (bytes (rgba-red ring) (rgba-green ring) (rgba-blue ring))))
(define (middle el) (define b (element-absolute-bounds el)) (values b (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))

(test-case "a control at the edge of a scroll area shows its whole ring, and what is scrolled away none"
  (define buttons (for/list ([i 8]) (button (format "Button ~a" i))))
  (define inner (scroll-area #:height 70 (apply column #:align 'stretch buttons)))
  (define outer (scroll-area #:width 160 #:height 110 (column #:align 'stretch inner (text "below"))))
  (define hl (make-headless (column #:padding 20 #:align 'start outer) #:width 220 #:height 160 #:theme ring-theme))
  (headless-frame! hl)
  (define first-button (car buttons))
  (root-focus! (headless-root hl) first-button)
  (check-whole hl "focused")
  (define-values (b mx my) (middle first-button))
  (check-true (ring-at? hl mx (- (rect-y b) 2)) "above, outside both")
  (check-true (ring-at? hl (- (rect-x b) 2) my) "left")
  (check-true (ring-at? hl (+ (rect-right b) 1) my) "right")
  (check-false (eq? (root-hit (headless-root hl) (- (rect-x b) 2) my) first-button) "and no press reaches it there")
  (scroll-area-scroll-to! inner 8)
  (check-whole hl "scrolled partly under the edge")
  (check-false (ring-at? hl mx (- (rect-y (element-absolute-bounds inner)) 2)) "nothing above")
  (check-true (ring-at? hl (- (rect-x b) 2) (- my 8)) "still at the side, beside its middle")
  (scroll-area-scroll-to! inner 60)
  (check-whole hl "out of sight")
  (check-false (ring-at? hl (- (rect-x b) 2) my))
  (scroll-area-scroll-to! inner 0)
  (check-whole hl)
  (set-property! outer 'width 120) (check-whole hl "narrower")
  (set-property! outer 'opacity 1/2) (check-whole hl "in a group")
  (set-property! outer 'opacity 1) (set-property! inner 'opacity 1/2) (check-whole hl "a group inside")
  (set-property! inner 'visible? #f) (check-whole hl "hidden")
  (set-property! inner 'visible? #t) (set-property! inner 'opacity 1) (check-whole hl "shown")
  (set-children! outer (list (text "other"))) (check-whole hl "gone"))

(test-case "random focus, scrolling and sizes in nested scroll areas: the window is always whole"
  (define buttons (for/list ([i 8]) (button (format "Button ~a" i))))
  (define inner (scroll-area #:height 70 (apply column #:align 'stretch buttons)))
  (define outer (scroll-area #:width 160 #:height 100 (column #:align 'stretch inner (button "below"))))
  (define hl (make-headless (column #:padding 20 #:align 'start outer) #:width 220 #:height 160 #:theme light-theme))
  (headless-frame! hl)
  (for ([i 60])
    (case (random 5)
      [(0) (root-focus! (headless-root hl) (list-ref buttons (random 8)))]
      [(1) (scroll-area-scroll-to! inner (random 200))]
      [(2) (scroll-area-scroll-to! outer (random 40))]
      [(3) (set-property! outer 'width (+ 100 (random 60)))]
      [(4) (set-property! inner 'height (+ 40 (random 60)))])
    (check-whole hl (format "step ~a" i))))

(test-case "a text area's box and text line up with a text field's, and its ring is outside (#332)"
  (define field (text-field "Line")) (define area (text-area "Line" #:lines 2))
  (define hl (make-headless (column #:padding 20 #:gap 20 #:align 'stretch field area) #:width 220 #:height 160 #:theme ring-theme))
  (check-whole hl)
  ;; the columns from the element's left where the rows of one line, without the box's top and bottom and its round corners, have something drawn
  (define (columns el)
    (define b (element-absolute-bounds el))
    (for/list ([x (in-range 60)]
               #:when (for/or ([y (in-range 9 15)])
                        (define px (grey (headless-picture hl) (exact-round (+ (rect-x b) x)) (exact-round (+ (rect-y b) y))))
                        (not (= px (grey (headless-picture hl) (exact-round (+ (rect-x b) 100)) (exact-round (+ (rect-y b) y)))))))
      x))
  (check-equal? (car (columns area)) 0 "the box starts at the element's edge")
  (check-equal? (take (columns area) 2) (take (columns field) 2) "and the first letter's stem is where the field's is")
  (define-values (b mx my) (middle area))
  (root-focus! (headless-root hl) area)
  (check-whole hl "focused")
  (check-true (ring-at? hl (- (rect-x b) 2) my))
  (root-focus! (headless-root hl) field)
  (check-whole hl "and not")
  (check-false (ring-at? hl (- (rect-x b) 2) my)))

(test-case "filters: what they make together, and what lies between two lists"
  (check-equal? (filters-opacity (list (fade-filter 1/2) (blur-filter 4) (fade-filter 1/2))) 1/4)
  (check-equal? (filters-reach (list (blur-filter 2) (blur-filter 4))) 18)
  (check-false (filters-matrix (list (blur-filter 2)) (rect 0 0 10 10)))
  (define m (filters-matrix (list (scale-filter 2) (shift-filter 5 0)) (rect 10 10 20 20)))
  (check-equal? (call-with-values (lambda () (matrix-point m 20 20)) list) '(25 20) "the middle stays, and is then moved")
  (check-equal? (call-with-values (lambda () (matrix-point (matrix-inverse m) 25 20)) list) '(20 20))
  (check-equal? (matrix-box m (rect 10 10 20 20)) (rect 5 0 40 40))
  (check-equal? (interpolate (list (blur-filter 2)) (list (blur-filter 6)) 1/2) (list (blur-filter 4)))
  (check-equal? (interpolate '() (list (blur-filter 6) (shift-filter 4 0)) 1/2) (list (blur-filter 3) (shift-filter 2 0)))
  (check-equal? (interpolate (list (blur-filter 2)) (list (shift-filter 4 0)) 1/2) (list (blur-filter 1) (shift-filter 2 0)) "not alike: one goes, the other comes")
  (define t (make-theme #:colors (hasheq 'text "black" 'accent "red") #:effects (hasheq 'sunk (list (tint-filter 'accent 1/2)))))
  (check-equal? (theme-value t 'sunk) (list (tint-filter (parse-color "red") 1/2)))
  (check-exn exn:fail? (lambda () (make-theme #:colors (hasheq 'text "black") #:effects (hasheq 'sunk (list (tint-filter 'accnt 1/2)))))))

(test-case "a turned picture in a faded group is the same when part of the group is painted again (#397)"
  (define turned (box 'turned)) (define over (box 'over))
  (define faded (row #:gap 12 #:padding 6 #:effects (list (fade-filter 1/2)) turned over))
  (define hl (make-headless (column #:padding 16 #:align 'start faded) #:width 160 #:height 80 #:theme light-theme))
  (set-property! turned 'effects (list (rotate-filter 30)))
  (for ([dx (in-range -60 -20 3)])      ; over the turned one, further each time
    (set-property! over 'effects (list (shift-filter dx 0)))
    (check-whole hl (format "~a" dx) #:off 1)))

(test-case "a ring past the edge of a faded element that clips is the same when part of it is painted again (#397)"
  (define a (ringed #:width 40 #:height 20)) (define over (box 'over))
  (define held (row #:clip-children? #t #:opacity 1/2 a))
  (define hl (make-headless (column #:padding 20 #:gap 10 #:align 'start held over) #:width 120 #:height 100 #:theme light-theme))
  (define (ink) (grey (headless-picture hl) 40 17))
  (define ground (ink))
  (root-focus! (headless-root hl) a)
  (check-whole hl "focused")
  (check-true (< (ink) ground) "the ring shows above what clips")
  (for* ([dx '(-33 -11 7 30)] [dy '(-45 -37 -29 -21)])     ; over the ring and beside it
    (set-property! over 'effects (list (shift-filter dx dy)))
    (check-whole hl (format "~a ~a" dx dy))))

;; 60 random steps, the same for the same seed
(define (check-random-filters seed)
  (random-seed seed)
  (define ((pick . xs)) (list-ref xs (random (length xs))))
  (define filters (pick #f #f (list (blur-filter 2)) (list (saturate-filter 0)) (list (tint-filter 'accent 1/2)) (list (fade-filter 1/2)) (list (shift-filter 9 -4)) (list (scale-filter 3/2 1/2))
                        (list (rotate-filter 30)) (list (blur-filter 1) (fade-filter 1/2) (rotate-filter -90 #:origin '(0 . 0)))))
  (define boxes (for/list ([i 6]) (box i (text (format "~a" i)))))
  (define rows (for/list ([bs (list (take boxes 3) (drop boxes 3))]) (apply row #:gap 12 #:padding 6 bs)))
  (define hl (make-headless (apply column #:gap 8 #:padding 16 #:align 'start rows) #:width 240 #:height 140 #:theme light-theme))
  (for ([i 60])
    (define b (list-ref boxes (random 6)))
    (case (random 5)
      [(0) (set-property! b 'effects (filters))]
      [(1) (set-property! (list-ref rows (random 2)) 'effects (filters))]
      [(2) (set-property! b 'width (+ 20 (random 50)))]
      [(3) (set-property! (list-ref rows (random 2)) 'clip-children? (zero? (random 2)))]
      [(4) (let ([p (element-parent b)]) (remove-child! p b) (append-child! (list-ref rows (random 2)) b))])
    ;; a picture that is turned or scaled is sampled in steps from where a row of it starts, so about one frame in 4,000 has
    ;; a pixel 1 of 255 off
    (check-whole hl (format "step ~a, seed ~a" i seed) #:off 1)))
(test-case "random filters: the window is always whole"
  (check-random-filters (random 1000000))   ; the seed is told with a failure, to have the same steps again
  (check-random-filters 35620))             ; a turned box in a faded row (#397)

(test-case "the pointer finds an element where a filter puts it"
  (define b (column #:width 20 #:height 20 #:effects (list (shift-filter 50 0)) #:drag (lambda (x y) #f)))
  (define hl (make-headless (column #:padding 10 #:align 'start b) #:width 120 #:height 60))
  (check-eq? (root-hit (headless-root hl) 70 20) b)
  (check-false (eq? (root-hit (headless-root hl) 20 20) b))
  (check-equal? (element-shown-bounds b) (rect 60 10 20 20)))

;; an element of 40 x 20 at (10, 10), under filters of its own and of what holds it, that says where it was pressed
(define-element target
  #:properties (properties [on-press void])
  #:intrinsic (lambda (el) (size 40 20))
  #:on-event (lambda (el e) (and (eq? (event-type e) 'pointer-down) ((property el 'on-press) (pointer-event-x e) (pointer-event-y e)) #t)))
(define (pressed-at x y #:own [own #f] #:holder [holder #f])
  (define got #f)
  (define t (target #:effects own #:on-press (lambda (x y) (set! got (list x y)))))
  (define hl (make-headless (column #:padding 10 #:align 'start (column #:align 'start #:width 180 #:height 180 #:effects holder t)) #:width 200 #:height 200 #:theme light-theme))
  (headless-click! hl x y)
  (and got (map (lambda (v) (/ (round (* 1000 v)) 1000.0)) got)))

(test-case "a press on an element that filters moved tells it where in itself it was pressed"
  (check-equal? (pressed-at 15 12) '(5.0 2.0))
  (check-equal? (pressed-at 65 12 #:own (list (shift-filter 50 0))) '(5.0 2.0))
  (check-false (pressed-at 15 12 #:own (list (shift-filter 50 0))) "where it was laid out there is nothing")
  ;; twice as large about its middle, (30, 20): it shows from (-10, 0) to (70, 40)
  (check-equal? (pressed-at 50 30 #:own (list (scale-filter 2 2))) '(30.0 15.0))
  ;; a quarter turn about its middle, to the right: its left end is at the top
  (define turned (list (rotate-filter 90)))
  (check-equal? (list (pressed-at 30 13 #:own turned) (pressed-at 30 27 #:own turned)) '((13.0 10.0) (27.0 10.0)))
  (check-false (pressed-at 12 20 #:own turned) "it is narrower now"))

(test-case "and so does a press when what holds the element was moved, or both were"
  (check-equal? (pressed-at 65 42 #:holder (list (shift-filter 50 30))) '(5.0 2.0))
  (check-equal? (pressed-at 68 42 #:holder (list (shift-filter 50 0)) #:own (list (shift-filter 3 30))) '(5.0 2.0)))

(test-case "a window with a hundred shadows is whole when one of them, or a row that holds ten, changes or moves (#496)"
  (define boxes (for/list ([i 100]) (box i #:shadow lift)))
  (define rows (for/list ([i 10]) (apply row #:gap 10 #:padding 4 (take (drop boxes (* 10 i)) 10))))
  (define hl (make-headless (apply column #:padding 20 #:align 'start rows) #:width 560 #:height 360))
  (check-whole hl)
  (set-property! (list-ref boxes 42) 'shadow #f)
  (check-whole hl "one without its shadow")
  (set-property! (list-ref rows 3) 'padding 9)
  (check-whole hl "a row that is higher, and those below it")
  (set-property! (list-ref rows 5) 'effects (list (blur-filter 2)))
  (check-whole hl "a row that is blurred with its shadows")
  (set-property! (list-ref rows 5) 'visible? #f)
  (check-whole hl "a row that is gone"))
