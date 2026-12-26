#lang racket/base
;; Transitions and animation (#32): the curves and mixes, a look on its way, parts that move, what goes round, and
;; the frames asked for. Headless, with the time set by the test.
(require (rename-in (only-in "../rally/private/elements/list/state.rkt" state list-state-hover) [state list-state-of])
         rackunit "pixels.rkt" racket/class racket/list
         "../rally/private/drawing/motion.rkt" "../rally/private/runtime/moving.rkt" "../rally/private/drawing/color.rkt" "../rally/private/base/geom.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/style.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/tree/element.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt"
         "../rally/private/paint-kit/base.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/image.rkt" "../rally/private/elements/progress.rkt" "../rally/private/elements/reveal.rkt" "../rally/private/elements/signal-view.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/mechanisms/item-source.rkt")

;; ---- values -----------------------------------------------------------------------------------------

(test-case "easing: from 0 to 1 and never back, unless a curve of one's own says so"
  (for ([e (list 'linear 'decelerate (cubic-bezier 0.25 0.1 0.25 1))])
    (define ys (for/list ([i (in-range 21)]) (ease e (/ i 20))))
    (check-equal? (list (first ys) (last ys)) '(0 1))
    (check-true (apply <= ys) (format "~a" e)))
  (check-equal? (ease 'linear 1/3) 1/3)
  (check-true (> (ease 'decelerate 0.2) 0.6))
  (check-true (> (ease (cubic-bezier 0.3 1.6 0.6 1) 0.7) 1) "a curve may go past its end"))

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

;; ---- springs, and values of a package's own (rally #359) ------------------------------------------------

(struct angle (degrees) #:transparent
  #:property prop:interpolate (lambda (a b t) (angle (+ (angle-degrees a) (* t (- (angle-degrees b) (angle-degrees a)))))))

(test-case "a spring ends at its end, goes past it only with a bounce, and is equal to its like"
  (define (highest e) (apply max (for/list ([i (in-range 101)]) (ease e (/ i 100)))))
  (check-true (<= (highest (spring)) 1))
  (check-true (> (highest (spring #:bounce 1/2)) 1.1))
  (for ([b '(0 1/5 9/10)]) (check-= (ease (spring #:bounce b) 999/1000) 1 1/500))
  (check-true (> (easing-span (spring #:bounce 1/2)) (easing-span (spring)) 1))
  (check-equal? (spring #:bounce 1/5) (spring #:bounce 1/5))
  (check-equal? (ease (lambda (t) (* t t)) 1/2) 1/4))
(test-case "a struct that says how it mixes does; place, arrive and leave are covered only by name"
  (check-equal? (interpolate (angle 0) (angle 90) 1/3) (angle 30))
  (check-false (mixable? (angle 0) 1))
  (check-false (transition-for (transition 100) 'place))
  (check-true (transition? (transition-for (transition 100 #:of '(place)) 'place))))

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

(define (new-frame) (image-frame (make-image 200 100)))
(test-case "a frame is asked for while something moves, and not after"
  (define asked 0) (define now 0)
  (define s (switch "Dark"))
  (define r (make-root (column s) #:theme light-theme #:clock (lambda () now) #:request-frame (lambda () (set! asked (add1 asked)))))
  (define (frame! t) (set! now t) (set! asked 0) (root-paint! r (new-frame) (root-frame! r)) asked)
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
  (define op (last (filter (lambda (op) (eq? (vector-ref op 0) 'fill-rounded-rect)) (painted-under (element-painted el)))))
  (values (vector-ref op 2) (vector-ref op 4)))
(test-case "the knob is off at the start and on at the end, both ways"
  (for ([direction '(ltr rtl)])
    (define s (switch "Dark" #:direction direction))
    (define-values (hl at) (window s))
    (define mark (first (element-children s)))
    (define (middle) (define-values (x d) (last-dot mark)) (+ x (/ d 2)))
    (define-values (off on) (if (eq? direction 'ltr) (values 8 24) (values 24 8)))
    (check-= (middle) off 0.01)
    (set-property! s 'checked? #t) (at 0) (at 30)
    (check-true (< (min off on) (middle) (max off on)))
    (at 167) (check-= (middle) on 0.01)))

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

;; ---- place, arrive, leave (rally #359) ----------------------------------------------------------------

(define moving-theme
  (theme-refine light-theme 'button (element-style [transition (transition 100 #:of '(place arrive leave) #:easing 'linear)])))
(define (rows-window names #:theme [theme moving-theme])
  (define-values (hl at) (window (keyed-view names (lambda (n) (button n #:key n)) #:key values) #:theme theme))
  (values hl at (lambda () (define b (headless-picture hl)) (define bs (make-bytes (* 4 300 200))) (get-argb-pixels b 0 0 300 200 bs) bs)))

(test-case "rows put in another order are drawn on their way, and are at their new place at once"
  (define names (signal '("One" "Two")))
  (define-values (hl at pixels) (rows-window names))
  (define one (car (focus-order (headless-root hl))))
  (define was (element-bounds one)) (define before (pixels))
  (signal-set! names '("Two" "One")) (at 0)
  (check-false (equal? (element-bounds one) was))
  (check-equal? (element-shown-bounds one) (element-absolute-bounds one))
  (check-true (equal? (pixels) before) "nothing has moved yet")
  (at 50) (define half (pixels))
  (check-false (equal? half before))
  (headless-paint-all! hl) (check-true (equal? half (pixels)))
  (at 100) (at 116) (check-false (moving? hl))
  (define there (pixels))
  (headless-paint-all! hl) (check-true (equal? there (pixels)))
  (check-false (equal? there half)))

(test-case "a row that is taken out fades and is in no tree; one that is put in comes slowly"
  (define names (signal '("One" "Two")))
  (define-values (hl at pixels) (rows-window names))
  (signal-set! names '("One")) (at 0)
  (check-equal? (length (focus-order (headless-root hl))) 1)
  (define full (pixels))
  (at 50) (define half (pixels)) (check-false (equal? half full))
  (headless-paint-all! hl) (check-true (equal? half (pixels)))
  (at 100) (at 116) (check-false (moving? hl))
  (define without (pixels)) (check-false (equal? without half))
  (signal-set! names '("One" "Two")) (at 200)
  (check-true (equal? (pixels) without) "not to be seen yet")
  (at 316) (at 332) (check-false (moving? hl)))

(test-case "with reduced motion all of it is at once"
  (define names (signal '("One" "Two" "Three")))
  (define-values (hl at pixels)
    (rows-window names #:theme (theme-refine (fluent-theme #:reduced-motion? #t) 'button (element-style [transition (transition 'motion-fast #:of '(place arrive leave))]))))
  (signal-set! names '("Three" "One")) (at 0)
  (check-false (moving? hl)))

;; ---- lists (rally #275) ---------------------------------------------------------------------------------

(define (list-window)
  (define l (list-view #:source (list-source (build-list 100 values)) #:height 100 #:width 200))
  (define-values (hl at) (window l))
  (values l hl at))
(test-case "a wheel's notch takes its time, a trackpad's step does not, and a notch back turns at once"
  (define-values (l hl at) (list-window))
  (define (y) (- 4 (rect-y (list-view-row-rect l 0))))
  (define (wheel! dy [phase #f]) (root-pointer! (headless-root hl) 'wheel 50 50 #:dy dy #:phase phase))
  (wheel! 3) (check-equal? (y) 0) (at 0)
  (at 50) (define part (y)) (check-true (< 0 part 48))
  (at 150) (check-equal? (y) 48)
  (at 166) (at 182) (check-false (moving? hl))
  (wheel! 1 'changed) (check-equal? (y) 64)
  (wheel! 3) (at 200) (at 220) (define down (y))
  (wheel! -3) (at 236) (at 260) (check-true (< (y) down)))
(test-case "the mark goes to the row selected next, and with the row when only the data moves it"
  (define-values (l hl at) (list-window))
  (define (pixels) (define bs (make-bytes (* 4 300 200))) (get-argb-pixels (headless-picture hl) 0 0 300 200 bs) bs)
  (set-property! l 'selected 0) (at 0) (at 16) (check-false (moving? hl))
  (set-property! l 'selected 2) (at 20) (at 60) (define half (pixels))
  (check-true (moving? hl))
  (headless-paint-all! hl) (check-true (equal? half (pixels)))
  (at 200) (at 216) (check-false (moving? hl))
  (check-false (equal? half (pixels))))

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
    (define b (headless-picture hl)) (define bs (make-bytes (* 4 300 200)))
    (get-argb-pixels b 0 0 300 200 bs) bs)
  (set-property! s 'checked? #t) (signal-set! open? #t)
  (for ([t '(0 20 60 120 200 300)])
    (at t)
    (define parts (pixels))
    (headless-paint-all! hl)
    (check-true (equal? parts (pixels)) (format "at ~a" t))))

(test-case "the row that is lit is the one under the pointer all the while a list glides (#497)"
  (define-values (l hl at) (list-window))
  (define (lit) (list-state-hover (list-state-of l)))
  (define r (headless-root hl))
  (root-pointer! r 'pointer-move 50 50) (at 0)
  (define first-lit (lit))
  (check-equal? first-lit (list-view-row-at l 50 50))
  (root-pointer! r 'wheel 50 50 #:dy 6)
  (for ([t '(10 40 80 120 160 200)]) (at t) (check-equal? (lit) (list-view-row-at l 50 50) (format "after ~a ms" t)))
  (check-not-equal? (lit) first-lit))
