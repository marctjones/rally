#lang racket/base
;; The label, the push button, the checkbox and the pop-up chooser (docs/TEXT-ENGINE-DESIGN.md §8,
;; "The chrome"), the controls that replace racket/gui's message%, button%, check-box% and choice%.
;; Each is a pure drawing function (tests render it in any state) and a control% (control.rkt)
;; that sizes itself from its text and draws with it. Their methods are racket/gui's names for the
;; same things (get-label, get-value, set-selection, command...), so a caller moving from the native
;; control changes the class it makes and little else; callbacks get (control event) with the event
;; types racket/gui uses: 'button, 'check-box, 'choice.
(require racket/class racket/gui/base racket/list racket/math
         "../../gfx.rkt" "../../look.rkt" "control.rkt")
(provide label-control% button-control% checkbox-control% chooser-control%
         draw-label draw-button draw-checkbox draw-chooser
         label-size button-size checkbox-size chooser-layout
         chooser-menu-shower checkbox-box)

(define (ceil x) (exact-ceiling x))

;; ---- label --------------------------------------------------------------------------------------

;; role: 'text, or 'text-2 for quiet text beside a control. Too wide: shortened with "…".
(define (label-size s font)
  (define-values (w h) (text-size (measure-gfx) s font))
  (values (max 1 (ceil w)) (+ (ceil h) 2)))

(define (draw-label g0 w h s st #:font [font control-font] #:role [role 'text])
  (define g (->gfx g0))
  (define shown (fit-text g s w font))
  (define-values (tw th) (text-size g shown font))
  (draw-text! g shown 0 (floor (/ (- h th) 2)) font (text-ink st role)))

(define label-control%
  (class control%
    ;; stretch?: a line that takes the width its parent gives it (a dialog's footer, a status line)
    ;; and shortens with "…" when the text is wider, rather than asking its parent to widen.
    (init [(text label) ""] [font control-font] [role 'text] [stretch? #f] [horiz-margin 0])
    (define s text) (define f font) (define r role) (define stretch stretch?)
    (define-values (w0 h0) (label-size s f))
    (super-new [takes-focus? #f] [min-width (if stretch? 1 w0)] [min-height h0] [stretchable-width stretch?] [horiz-margin horiz-margin])
    (inherit refresh min-width)
    (define/override (get-label) s)
    (define/override (set-label new)
      (set! s new)
      (define-values (w h) (label-size s f))
      (unless stretch (min-width w))
      (refresh))
    (define/override (draw-control g w h st) (draw-label g w h s st #:font f #:role r))))

;; ---- push button --------------------------------------------------------------------------------

(define button-pad-x 14)
(define (button-size s)
  (define-values (tw th) (text-size (measure-gfx) s control-font))
  (values (max 64 (+ (ceil tw) (* 2 button-pad-x) (* 2 focus-margin)))
          (+ box-height (* 2 focus-margin))))

;; default?: the window's default button (Return presses it), drawn in the accent.
(define (draw-button g0 w h s st #:default? [default? #f])
  (define g (->gfx g0))
  (define bx focus-margin) (define bw (- w (* 2 focus-margin)))
  (define by (floor (/ (- h box-height) 2)))
  (define on? (cstate-enabled? st))
  (define pressed? (and on? (cstate-pressed? st)))
  (define hover? (and on? (cstate-hover? st)))
  (define-values (fill line text-role)
    (cond [(and default? on?) (values (if pressed? 'success 'accent) (if pressed? 'success 'accent) 'surface)]
          [(not on?) (values 'line-highlight 'stroke 'text-disabled)]
          [pressed? (values 'stroke 'text-2 'text)]
          [hover? (values 'line-highlight 'text-2 'text)]
          [else (values 'surface 'stroke 'text)]))
  (draw-box! g bx by bw box-height #:fill fill #:line line #:radius radius-md)
  (define shown (fit-text g s (- bw (* 2 button-pad-x)) control-font))
  (define-values (tw th) (text-size g shown control-font))
  (draw-text! g shown (floor (+ bx (/ (- bw tw) 2))) (floor (+ by (/ (- box-height th) 2)))
              control-font (ink text-role))
  (when (and on? (cstate-focused? st)) (draw-focus-ring! g bx by bw box-height #:radius radius-md)))

(define button-control%
  (class control%
    (init [(text label) ""] [default? #f])
    (define s text) (define dflt? default?)
    (define-values (w0 h0) (button-size s))
    (super-new [min-width w0] [min-height h0])
    (inherit refresh fire! min-width)
    (define/override (default-button?) dflt?)
    (define/override (get-label) s)
    (define/override (set-label new) (set! s new) (let-values ([(w h) (button-size s)]) (min-width w)) (refresh))
    (define/override (press!) (fire! 'button))
    (define/override (draw-control g w h st) (draw-button g w h s st #:default? dflt?))))

;; ---- checkbox -----------------------------------------------------------------------------------

(define check-size 14)
(define check-gap 6)
(define (checkbox-size s)
  (define-values (tw th) (text-size (measure-gfx) s control-font))
  (values (+ focus-margin check-size check-gap (ceil tw) 1)
          (max (+ check-size (* 2 focus-margin)) (+ (ceil th) 4))))

;; The box's rectangle in a w x h checkbox, as (values x y size).
(define (checkbox-box w h) (values focus-margin (floor (/ (- h check-size) 2)) check-size))

(define (draw-checkbox g0 w h s checked? st)
  (define g (->gfx g0))
  (define-values (x y size) (checkbox-box w h))
  (define on? (cstate-enabled? st))
  (define pressed? (and on? (cstate-pressed? st)))
  (define hover? (and on? (cstate-hover? st)))
  (cond
    [checked?
     (define fill (cond [(not on?) 'text-disabled] [pressed? 'success] [else 'accent]))
     (draw-box! g x y size size #:fill fill #:line fill #:radius radius-sm)
     ;; the check: two strokes in the box's ground color
     (gfx-set-smoothing! g 'smoothed)
     (stroke-line! g (ink 'surface) 2 (+ x 3) (+ y 7) (+ x 6) (+ y 10))
     (stroke-line! g (ink 'surface) 2 (+ x 6) (+ y 10) (+ x 11) (+ y 4))
     (gfx-set-smoothing! g 'aligned)]
    [else
     (draw-box! g x y size size #:fill (if pressed? 'line-highlight (if on? 'surface 'line-highlight))
                #:line (cond [(not on?) 'stroke] [hover? 'accent] [else 'text-2]) #:radius radius-sm)])
  (define tx (+ x size check-gap))
  (define shown (fit-text g s (- w tx) control-font))
  (define-values (tw th) (text-size g shown control-font))
  (draw-text! g shown tx (floor (/ (- h th) 2)) control-font (text-ink st))
  (when (and on? (cstate-focused? st)) (draw-focus-ring! g x y size size #:radius radius-sm)))

(define checkbox-control%
  (class control%
    (init [(text label) ""] [value #f])
    (define s text) (define checked? (and value #t))
    (define-values (w0 h0) (checkbox-size s))
    (super-new [min-width w0] [min-height h0])
    (inherit refresh fire! min-width)
    (define/public (get-value) checked?)
    ;; As check-box%'s set-value: no callback.
    (define/public (set-value v) (set! checked? (and v #t)) (refresh))
    (define/override (get-label) s)
    (define/override (set-label new) (set! s new) (let-values ([(w h) (checkbox-size s)]) (min-width w)) (refresh))
    ;; A click on the box or its label toggles it, as on both platforms.
    (define/override (press!) (set! checked? (not checked?)) (refresh) (fire! 'check-box))
    (define/override (draw-control g w h st) (draw-checkbox g w h s checked? st))))

;; ---- pop-up chooser -----------------------------------------------------------------------------

(define chevron-room 22)            ; the up-and-down chevrons at the box's right
(define label-gap 8)

;; The chooser's parts for its label and choices: (values label-width box-x box-width width height).
(define (chooser-layout label choices)
  (define g (measure-gfx))
  (define lw (if (and label (positive? (string-length label)))
                 (+ (ceil (let-values ([(w h) (text-size g label)]) w)) label-gap)
                 0))
  (define widest (for/fold ([m 40]) ([c (in-list choices)]) (max m (ceil (let-values ([(w h) (text-size g c)]) w)))))
  (define bw (+ box-pad-x widest chevron-room))
  (values lw (+ lw focus-margin) bw (+ lw bw (* 2 focus-margin)) (+ box-height (* 2 focus-margin))))

(define (draw-chooser g0 w h label choices selection st)
  (define g (->gfx g0))
  (define-values (lw bx bw0 w0 h0) (chooser-layout label choices))
  (define bw (max bw0 (- w bx focus-margin)))
  (define by (floor (/ (- h box-height) 2)))
  (define on? (cstate-enabled? st))
  (define pressed? (and on? (cstate-pressed? st)))
  (define hover? (and on? (cstate-hover? st)))
  (when (positive? lw)
    (define-values (tw th) (text-size g label))
    (draw-text! g label 0 (floor (/ (- h th) 2)) control-font (text-ink st)))
  (draw-box! g bx by bw box-height
             #:fill (cond [(not on?) 'line-highlight] [pressed? 'line-highlight] [else 'surface])
             #:line (if hover? 'text-2 'stroke) #:radius radius-sm)
  (define current (if (and selection (< -1 selection (length choices))) (list-ref choices selection) ""))
  (define shown (fit-text g current (- bw box-pad-x chevron-room) control-font))
  (define-values (tw th) (text-size g shown))
  (draw-text! g shown (+ bx box-pad-x) (floor (+ by (/ (- box-height th) 2))) control-font (text-ink st))
  ;; the chevrons, up over down, in the quiet ink
  (define cx (+ bx bw (- (/ chevron-room 2))))
  (define cy (+ by (/ box-height 2)))
  (define c (text-ink st 'text-2))
  (define up (make-path))
  (path-move-to! up (- cx 3.5) (- cy 1.5)) (path-line-to! up (+ cx 3.5) (- cy 1.5)) (path-line-to! up cx (- cy 5))
  (path-close! up)
  (define down (make-path))
  (path-move-to! down (- cx 3.5) (+ cy 1.5)) (path-line-to! down (+ cx 3.5) (+ cy 1.5)) (path-line-to! down cx (+ cy 5))
  (path-close! down)
  (gfx-set-smoothing! g 'smoothed)
  (fill-path! g c up 0 0)
  (fill-path! g c down 0 0)
  (gfx-set-smoothing! g 'aligned)
  (when (and on? (cstate-focused? st)) (draw-focus-ring! g bx by bw box-height #:radius radius-sm)))

;; How the chooser's list of choices is shown: (lambda (chooser menu x y) ...). The list is a
;; popup-menu%, the one native piece of the chooser: like a right-click menu it floats over the
;; window, which a canvas cannot draw outside itself (§8). A parameter so tests can pick from it.
(define chooser-menu-shower
  (make-parameter (lambda (chooser menu x y) (send chooser popup-menu menu x y))))

(define chooser-control%
  (class control%
    (init [(text label) #f] [choices '()] [selection 0])
    (define label* text)
    (define items choices)
    (define sel (if (null? items) #f (min selection (sub1 (length items)))))
    (define-values (lw bx bw w0 h0) (chooser-layout label* items))
    (super-new [min-width w0] [min-height h0])
    (inherit refresh fire! min-width get-width get-height)

    (define/public (get-selection) sel)
    ;; As choice%'s: no callback.
    (define/public (set-selection i) (set! sel i) (refresh))
    (define/public (get-string-selection) (and sel (list-ref items sel)))
    (define/public (get-number) (length items))
    (define/public (get-string i) (list-ref items i))
    (define/public (find-string s) (index-of items s))
    (define/public (set-choices! new [new-sel 0])
      (set! items new)
      (set! sel (if (null? items) #f (min new-sel (sub1 (length items)))))
      (resize!)
      (refresh))
    (define/override (get-label) label*)
    (define/override (set-label new) (set! label* new) (resize!) (refresh))
    (define (resize!)
      (define-values (a b c w h) (chooser-layout label* items))
      (set! lw a) (set! bx b) (set! bw c)
      (min-width w))

    (define (choose! i)
      (unless (eqv? i sel) (set! sel i) (refresh) (fire! 'choice)))

    (define/override (hit? x y) (>= x bx))
    (define/override (press!)
      (unless (null? items)
        (define m (new popup-menu%))
        (for ([s (in-list items)] [i (in-naturals)])
          (new checkable-menu-item% [label s] [parent m] [checked (eqv? i sel)]
               [callback (lambda (item e) (choose! i))]))
        ((chooser-menu-shower) this m bx (+ (floor (/ (- (get-height) box-height) 2)) box-height))))
    ;; Space opens the list; Up and Down step through the choices without opening it.
    (define/override (handle-key e)
      (case (send e get-key-code)
        [(#\space) (press!) #t]
        [(up) (when (and sel (> sel 0)) (choose! (sub1 sel))) #t]
        [(down) (when (and sel (< sel (sub1(length items)))) (choose! (add1 sel))) #t]
        [else #f]))
    (define/override (draw-control g w h st) (draw-chooser g w h label* items sel st))))
