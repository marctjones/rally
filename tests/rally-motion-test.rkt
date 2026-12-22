#lang racket/base
;; Transitions and animation (#32): the curves and mixes, a look on its way, parts that move, what goes round, and
;; the frames asked for. Headless, with the time set by the test.
(require rackunit racket/class racket/list (only-in "../gfx.rkt" image-gfx)
         "../motion.rkt" "../moving.rkt" "../color.rkt" "../geom.rkt" "../signal.rkt" "../layout.rkt" "../style.rkt" "../theme.rkt" "../root.rkt"
         "../private/element.rkt" "../theme/default.rkt" "../host/headless.rkt"
         "../controls/base.rkt" "../controls/simple.rkt" "../elements/image.rkt" "../elements/progress.rkt" "../elements/reveal.rkt" "../elements/slider.rkt")

;; ---- values -----------------------------------------------------------------------------------------

(test-case "easing: every curve goes from 0 to 1 and never back, as its name says"
  (for ([e (list 'linear 'ease 'accelerate 'decelerate (cubic-bezier 0.25 0.1 0.25 1))])
    (define ys (for/list ([i (in-range 21)]) (ease e (/ i 20))))
    (check-equal? (list (first ys) (last ys)) '(0 1))
    (check-true (apply <= ys) (format "~a" e)))
  (check-equal? (ease 'linear 1/3) 1/3)
  (check-= (ease 'ease 1/2) 1/2 1e-4)
  (check-true (> (ease 'decelerate 0.2) 0.6))
  (check-true (< (ease 'accelerate 0.8) 0.4)))

(test-case "numbers and colours mix; a colour comes out of nothing; a font does not mix"
  (check-equal? (interpolate 10 20 1/4) 25/2)
  (check-equal? (color->hex (interpolate "#000000" "#FF8000" 1/2)) "#804000")
  (check-equal? (color->hex (interpolate #f "#336699" 1/2)) "#80336699")
  (check-equal? (color->hex (interpolate "#336699" #f 1/2)) "#80336699")
  (check-equal? (color->hex (interpolate "#FFFF0000" "#000000FF" 1/2)) "#80FF0000" "one that fades keeps its hue")
  (check-false (interpolate "#336699" #f 1))
  (check-equal? (interpolate 'a 'b 1/2) 'b)
  (check-equal? (map (lambda (p) (mixable? (car p) (cdr p))) '((1 . 2) (#f . "red") (#f . #f) (1 . "red") ("red" . "no colour")))
                '(#t #t #f #f #f)))

(test-case "a rule's transitions: the first that covers a property counts"
  (define a (transition 'motion-fast #:of '(size))) (define b (transition 80 #:easing 'linear))
  (check-eq? (transition-for (list a b) 'size) a)
  (check-eq? (transition-for (list a b) 'background) b)
  (check-false (transition-for a 'background))
  (check-false (transition-for #f 'size)))

;; ---- in a window ------------------------------------------------------------------------------------

;; el in a headless window whose time is (at ms): a frame at that time, which gives its damage.
(define (window el #:theme [theme light-theme])
  (define now 1000)
  (define hl (make-headless (column #:align 'start el) #:width 300 #:height 200 #:theme theme #:clock (lambda () now)))
  (values hl (lambda (ms) (set! now (+ 1000 ms)) (headless-frame! hl))))
(define (moving? hl) (root-needs-frame? (headless-root hl)))

(define fading (element-style [transition (transition 100 #:of '(background) #:easing 'linear)]))
(define fading-theme (theme-refine light-theme 'button fading))
;; A button whose look, as its content draws by it, is (look).
(define (watched-button)
  (define seen #f)
  (values (button (canvas (lambda (g w h look) (set! seen look)) #:look-from 'parent)) (lambda () seen)))
(define (background look) (color->hex (hash-ref look 'background)))
(define (role->hex r) (color->hex (theme-color light-theme r)))
(define (halfway a b) (color->hex (interpolate (theme-color light-theme a) (theme-color light-theme b) 1/2)))

(test-case "a state's colour takes its time, and then no more frames are asked for"
  (define-values (b look) (watched-button))
  (define-values (hl at) (window b #:theme fading-theme))
  (check-false (moving? hl) "it is there from the first frame")
  (headless-move! hl 10 12)
  (check-equal? (background (look)) (role->hex 'control))
  (at 50) (check-equal? (background (look)) (halfway 'control 'control-hover))
  (check-true (moving? hl))
  (at 100) (check-equal? (background (look)) (role->hex 'control-hover))
  (at 116) (check-false (moving? hl))
  (check-equal? (at 132) '()))

(test-case "a turn on the way starts from what is on screen"
  (define-values (b look) (watched-button))
  (define-values (hl at) (window b #:theme fading-theme))
  (headless-move! hl 10 12) (at 50)
  (define half (background (look)))
  (headless-move! hl 290 190)
  (check-equal? (background (look)) half)
  (at 149) (check-true (moving? hl))
  (at 150) (check-equal? (background (look)) (role->hex 'control)))

(test-case "at once: with no clock, with reduced motion whatever the rule says, and for a new theme"
  (define-values (b look) (watched-button))
  (define hl (make-headless b #:theme fading-theme))
  (headless-move! hl 10 12)
  (check-equal? (background (look)) (role->hex 'control-hover))
  (check-false (moving? hl))
  (define calm (theme-refine (fluent-theme #:scheme 'light #:reduced-motion? #t) 'button fading))
  (define-values (b2 look2) (watched-button))
  (define-values (hl2 at) (window b2 #:theme calm))
  (headless-move! hl2 10 12)
  (check-equal? (background (look2)) (role->hex 'control-hover))
  (define-values (b3 look3) (watched-button))
  (define-values (hl3 at3) (window b3 #:theme fading-theme))
  (root-set-theme! (headless-root hl3) (theme-refine dark-theme 'button fading)) (at3 16)
  (check-equal? (background (look3)) (color->hex (theme-color dark-theme 'control))))

(test-case "a property that sizes the element lays it out again on the way"
  (define wide (element-style [transition (transition 100 #:of '(padding-x) #:easing 'linear)] [#:states (hover) padding-x 34]))
  (define b (button "Wide" #:min-width 0))
  (define-values (hl at) (window (row #:gap 0 b (text "after" #:key 'after)) #:theme (theme-refine light-theme 'button wide)))
  (define (w) (rect-w (element-bounds b)))
  (define start (w))
  (headless-move! hl 10 12) (at 50) (check-= (w) (+ start 20) 1)
  (at 100) (check-= (w) (+ start 40) 1)
  (at 116) (check-false (moving? hl)))

(define (new-surface) (image-gfx (headless-bitmap (make-headless (column)))))
(test-case "a frame is asked for while something moves, and not after"
  (define asked 0) (define now 0)
  (define s (switch "Dark"))
  (define r (make-root (column s) #:theme light-theme #:clock (lambda () now) #:request-frame (lambda () (set! asked (add1 asked)))))
  (define (frame! t) (set! now t) (set! asked 0) (root-paint! r (new-surface) (root-frame! r)) asked)
  (for ([t 3]) (frame! t))
  (check-equal? (frame! 10) 0 "still")
  (set-property! s 'checked? #t)
  (check-true (positive? (frame! 20)))
  (check-true (positive? (frame! 100)))
  (for ([t '(400 410)]) (frame! t))
  (check-equal? (frame! 420) 0))

;; ---- the controls -----------------------------------------------------------------------------------

(define (inside? r b) (equal? (rect-intersect r b) r))

(test-case "a switch's knob slides, and only its mark is drawn again"
  (define s (switch "A long label beside it"))
  (define-values (hl at) (window s))
  (define mark (element-absolute-bounds (first (element-children s))))
  (set-property! s 'checked? #t) (at 0)
  (for ([t '(16 50 100)])
    (define damage (at t))
    (check-true (and (pair? damage) (andmap (lambda (d) (inside? d mark)) damage)) (format "~a at ~a in ~a" damage t mark)))
  (at 167) (at 183)
  (check-false (moving? hl)))

;; Where the mark in a list view of what was drawn stands: the last filled shape's x and width.
(define (last-dot el)
  (define op (last (filter (lambda (op) (eq? (vector-ref op 0) 'fill-rounded-rect)) (cdr (element-painted el)))))
  (values (vector-ref op 2) (vector-ref op 4)))
(test-case "the knob is off at the start and on at the end, both ways, and grows under the pointer"
  (for ([direction '(ltr rtl)])
    (define s (switch "Dark" #:direction direction))
    (define-values (hl at) (window s))
    (define mark (first (element-children s)))
    (define (middle) (define-values (x d) (last-dot mark)) (+ x (/ d 2)))
    (define-values (off on) (if (eq? direction 'ltr) (values 8 22) (values 22 8)))
    (check-= (middle) off 0.01)
    (set-property! s 'checked? #t) (at 0) (at 30)
    (check-true (< (min off on) (middle) (max off on)))
    (at 167) (check-= (middle) on 0.01)
    (define b (element-absolute-bounds s))
    (headless-move! hl (+ (rect-x b) 8) (+ (rect-y b) 8)) (at 400)
    (define-values (x d) (last-dot mark))
    (check-= d 9 0.01)))

(test-case "a progress bar goes to its new value"
  (define v (signal 0)) (define p (progress #:name "Work" #:width 200 #:value v))
  (define-values (hl at) (window p))
  (signal-set! v 1) (at 0) (at 30)
  (define-values (x w) (last-dot p))
  (check-true (< 0 w 200))
  (at 200) (define-values (x2 w2) (last-dot p)) (check-= w2 200 0.01))

(test-case "work of unknown length: the bar goes round while it shows, and stands still when nothing may move"
  (define shown? (signal #t))
  (define p (progress #:name "Work" #:width 200 #:value #f))
  (define-values (hl at) (window (column #:visible? shown? p)))
  (define xs (for/list ([t '(700 1000 1300)]) (at t) (define-values (x w) (last-dot p)) x))
  (check-true (apply < xs))
  (at 2700) (let-values ([(x w) (last-dot p)]) (check-= x (first xs) 0.01 "round again"))
  (check-true (moving? hl))
  (signal-set! shown? #f) (at 2716) (at 2732)
  (check-false (moving? hl) "hidden, it asks for nothing")
  (signal-set! shown? #t) (at 2750)
  (check-true (moving? hl))
  (define still (progress #:name "Work" #:width 200 #:value #f))
  (define-values (hl2 at2) (window still #:theme (fluent-theme #:reduced-motion? #t)))
  (at2 700) (define-values (x w) (last-dot still))
  (check-equal? (list x w) '(67 67))
  (check-false (moving? hl2)))

(test-case "a radio button's dot grows, and a slider's under the pointer"
  (define chosen (signal 0))
  (define g (radio-group '("One" "Two") #:name "Which" #:selection chosen))
  (define-values (hl at) (window g))
  (define second-mark (first (element-children (second (element-children g)))))
  (signal-set! chosen 1) (at 0) (at 30)
  (define-values (x d) (last-dot second-mark))
  (check-true (< 0 d 6) (format "~a" d))
  (at 200) (define-values (x2 d2) (last-dot second-mark)) (check-equal? d2 6)
  (define s (slider #:name "Zoom")) (define-values (hl2 at2) (window s))
  (headless-move! hl2 12 10) (at2 200)
  (define-values (x3 d3) (last-dot s)) (check-equal? d3 10))

;; ---- reveal -----------------------------------------------------------------------------------------

(define (expander open?)
  (define inside (button "Inside"))
  (define r (reveal #:open? open? inside))
  (define below (button "Below"))
  (values (column #:gap 0 #:align 'start r below) r inside below))

(test-case "reveal: makes room as it opens, and closed it is out of reach"
  (define open? (signal #f))
  (define-values (all r inside below) (expander open?))
  (define-values (hl at) (window all))
  (define (y) (rect-y (element-absolute-bounds below)))
  (define (reached) (focus-order (headless-root hl)))
  (define top (y))
  (check-equal? (reached) (list below))
  (signal-set! open? #t) (at 0)
  (check-equal? (y) top) (check-equal? (reached) (list inside below))
  (at 40) (define part (- (y) top))
  (define full (rect-h (element-bounds inside)))
  (check-true (< 0 part full))
  (check-= (rect-h (element-bounds r)) part 1)
  (at 250) (check-= (- (y) top) full 1)
  (at 266) (check-false (moving? hl))
  (signal-set! open? #f) (at 300) (at 340)
  (check-true (< 0 (- (y) top) full))
  (at 550) (check-equal? (y) top) (check-equal? (reached) (list below))
  (at 566) (check-false (moving? hl)))

(test-case "reveal: opened again on its way shut, and with no motion at once"
  (define open? (signal #t))
  (define-values (all r inside below) (expander open?))
  (define-values (hl at) (window all))
  (define full (rect-h (element-bounds r)))
  (check-true (> full 20) "open from the first frame")
  (signal-set! open? #f) (at 0) (at 60)
  (signal-set! open? #t) (at 61) (at 400)
  (check-equal? (rect-h (element-bounds r)) full)
  (define-values (all2 r2 inside2 below2) (expander open?))
  (define hl2 (make-headless all2 #:theme light-theme))
  (signal-set! open? #f) (headless-frame! hl2)
  (check-equal? (rect-h (element-bounds r2)) 0)
  (check-false (element-shown? inside2)))

(test-case "what is drawn a part at a time on the way is what drawing it all gives"
  (define open? (signal #f))
  (define-values (all r inside below) (expander open?))
  (define s (switch "Dark")) (define p (progress #:name "Work" #:value #f))
  (define-values (hl at) (window (column #:align 'start s p all)))
  (define (pixels)
    (define b (headless-bitmap hl)) (define bs (make-bytes (* 4 300 200)))
    (send b get-argb-pixels 0 0 300 200 bs) bs)
  (set-property! s 'checked? #t) (signal-set! open? #t)
  (for ([t '(0 20 60 120 200 300)])
    (at t)
    (define parts (pixels))
    (headless-paint-all! hl)
    (check-true (equal? parts (pixels)) (format "at ~a" t))))
