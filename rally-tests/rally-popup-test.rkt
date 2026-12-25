#lang racket/base
;; Rally MVP 2 (issue #17): popups that stay inside the window, context menus from the pointer and
;; the keyboard, and tooltips. Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/tooltip.rkt"
         "../rally/private/paint-kit/base.rkt" "../rally/private/controls/simple.rkt" "../rally/private/controls/menu.rkt" "../rally/private/controls/choice.rkt" "../rally/private/elements/scroll-area.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

;; An element author's input hook: (handler e) answers whether it took the event.
(define-element catcher
  #:properties (properties [handler #f])
  #:layout (lambda (el constraints)
             (define k (car (element-children el)))
             (begin0 (layout-child! k constraints) (place-child! k 0 0)))
  #:on-event (lambda (el e) (let ([f (property el 'handler)]) (and f (f e)))))

(define win (rect 0 0 400 300))
(define (pos anchor w h #:placement [p 'below] #:direction [d 'ltr])
  (call-with-values (lambda () (popup-position anchor w h win #:placement p #:direction d)) list))

(test-case "placement: below its anchor, flipped above at the bottom edge, shifted in at the right"
  (check-equal? (pos (rect 10 10 80 24) 120 100) '(10 34))
  (check-equal? (pos (rect 10 250 80 24) 120 100) '(10 150) "no room below: above the anchor")
  (check-equal? (pos (rect 340 10 50 24) 120 100) '(280 34) "shifted to end at the window's edge")
  (check-equal? (pos (rect 200 10 80 24) 120 100 #:direction 'rtl) '(160 34) "right to left: end edges align"))

(test-case "placement: a submenu beside its item, flipped left at the right edge"
  (check-equal? (pos (rect 100 40 120 28) 150 90 #:placement 'right) '(220 40))
  (check-equal? (pos (rect 230 40 120 28) 150 90 #:placement 'right) '(80 40))
  (check-equal? (pos (rect 300 40 80 28) 150 90 #:placement 'right #:direction 'rtl) '(150 40)
                "right to left: it opens to the left")
  (check-equal? (pos (rect 100 40 120 28) 150 90 #:placement 'right #:direction 'rtl) '(220 40)
                "right to left without room on the left: flipped right"))

(test-case "placement: at a point, never outside the window, whatever the point"
  (check-equal? (pos (rect 50 50 0 0) 100 80 #:placement 'pointer) '(50 50))
  (check-equal? (pos (rect 390 290 0 0) 100 80 #:placement 'pointer) '(290 210) "flipped up and left")
  ;; property: for many points and sizes that fit, the popup lies inside the window
  (define rng (vector->pseudo-random-generator (vector 1 2 3 4 5 6)))
  (for ([_ (in-range 500)])
    (define x (random 401 rng)) (define y (random 301 rng))
    (define w (add1 (random 400 rng))) (define h (add1 (random 300 rng)))
    (for ([p '(pointer below right)])
      (define anchor (if (eq? p 'pointer) (rect x y 0 0) (rect (min x 380) (min y 280) 20 20)))
      (define-values (px py) (popup-position anchor w h win #:placement p))
      (check-true (and (<= 0 px) (<= (+ px w) 400) (<= 0 py) (<= (+ py h) 300))
                  (format "~a ~a ~ax~a at ~a,~a" p anchor w h px py)))))

(test-case "placement: the root places a popup that would overflow inside the surface"
  (define c (choice '("One" "Two" "Three" "Four" "Five" "Six" "Seven") #:key 'c))
  (define hl (make-headless (column #:padding 4 (column #:grow 1) c) #:width 200 #:height 160 #:theme light-theme))
  (define b (element-absolute-bounds c))
  (headless-click! hl (+ (rect-x b) 10) (+ (rect-y b) 10))
  (define m (car (root-overlays (headless-root hl))))
  (define mb (element-bounds m))
  (check-true (<= (rect-bottom mb) 160) "inside the surface")
  (check-true (>= (rect-y mb) 0)))

;; ---- context menus ------------------------------------------------------------------------------------

(define (centre el) (let ([b (element-absolute-bounds el)]) (values (+ (rect-x b) (quotient (rect-w b) 2)) (+ (rect-y b) (quotient (rect-h b) 2)))))

(define (menu-fixture)
  (define ran '())
  (define (item s #:enabled? [on? #t]) (menu-item s (lambda () (set! ran (cons s ran))) #:enabled? on?))
  (define target
    (button "Wrap" #:context-menu (lambda () (menu (list (item "Show Definition") menu-separator
                                                            (item "Copy Name") (item "Reset" #:enabled? #f)
                                                            (item "Revert"))))))
  (define other (button "Other"))
  (define hl (make-headless (column #:padding 8 #:gap 8 target other) #:width 300 #:height 200 #:theme light-theme))
  (values hl target other (lambda () ran)))

(test-case "context menu: a right-click opens it at the pointer, focused; Down, Enter runs an item"
  (define-values (hl target other ran) (menu-fixture))
  (define r (headless-root hl))
  (define-values (x y) (centre target))
  (headless-right-click! hl x y)
  (define m (car (root-overlays r)))
  (check-true (menu? m))
  (check-false (has-state? target 'pressed) "a right press does not press a button")
  (check-equal? (list (rect-x (element-bounds m)) (rect-y (element-bounds m))) (list x y))
  (check-eq? (root-focused r) m)
  (headless-key! hl 'down)                     ; Show Definition
  (headless-key! hl 'down)                     ; the separator is skipped: Copy Name
  (headless-key! hl 'down)                     ; Reset is disabled: Revert
  (check-equal? (menu-item-label (list-ref (menu-entries m) (menu-highlight m))) "Revert")
  (headless-key! hl 'down)                     ; wraps to the top
  (check-equal? (menu-highlight m) 0)
  (headless-key! hl 'enter)
  (check-equal? (ran) '("Show Definition"))
  (check-equal? (root-overlays r) '() "running an item closes the menu"))

(test-case "context menu: type-ahead, a click on an item, Escape, and a press outside"
  (define-values (hl target other ran) (menu-fixture))
  (define r (headless-root hl))
  (define-values (x y) (centre target))
  (headless-right-click! hl x y)
  (define m (car (root-overlays r)))
  (headless-key! hl #\r)
  (check-equal? (menu-item-label (list-ref (menu-entries m) (menu-highlight m))) "Revert" "R skips disabled Reset")
  (headless-key! hl 'escape)
  (check-equal? (root-overlays r) '())
  (check-equal? (ran) '())
  ;; a click on the first item
  (headless-right-click! hl x y)
  (define m2 (car (root-overlays r)))
  (define mb (element-bounds m2))
  (headless-click! hl (+ (rect-x mb) 20) (+ (rect-y mb) 10))
  (check-equal? (ran) '("Show Definition"))
  ;; a press outside closes it and runs nothing
  (headless-right-click! hl x y)
  (headless-click! hl 295 195)
  (check-equal? (root-overlays r) '())
  (check-equal? (ran) '("Show Definition")))

(test-case "context menu: Shift-F10 and the Menu key open it for the focused element"
  (define seen 0)
  (define b (button "Save" #:context-menu (lambda () (set! seen (add1 seen)) (menu (list (menu-item "Save As…" void))))))
  (define hl (make-headless (column #:padding 8 b) #:theme light-theme))
  (define r (headless-root hl))
  (root-focus! r b)
  (headless-key! hl 'f10 #:mods '(shift))
  (check-equal? seen 1)
  (define m (car (root-overlays r)))
  (check-true (>= (rect-y (element-bounds m)) (rect-bottom (element-absolute-bounds b))) "below the element")
  (headless-key! hl 'escape)
  (check-eq? (root-focused r) b "the focus comes back")
  (headless-key! hl 'menu)
  (check-equal? seen 2)
  (check-equal? (length (root-overlays r)) 1))

(test-case "context menu: an ancestor's menu serves its descendants; a handler can take the event"
  (define taken #f)
  (define inner (catcher #:handler (lambda (e) (when (eq? (event-type* e) 'context-menu) (set! taken #t)) #f)
                         (button "Inner")))
  (define panel (column #:padding 8 #:context-menu (lambda () (menu (list (menu-item "Panel" void)))) inner))
  (define hl (make-headless panel #:theme light-theme))
  (define-values (x y) (centre inner))
  (headless-right-click! hl x y)
  (check-true taken "the element saw 'context-menu first")
  (check-true (menu? (car (root-overlays (headless-root hl)))) "and the panel's menu opened"))
(require (only-in "../rally/private/mechanisms/input.rkt" [event-type event-type*]))

;; ---- tooltips -----------------------------------------------------------------------------------------

(test-case "tooltips: shown after the pointer rests, below it, hidden by a press, a key or leaving"
  (define b (button "Save" #:tooltip "Save the file (Ctrl+S)"))
  (define plain (button "Plain"))
  (define hl (make-headless (column #:padding 8 #:gap 8 b plain) #:width 300 #:height 200 #:theme light-theme))
  (define r (headless-root hl))
  (define-values (x y) (centre b))
  (headless-move! hl x y)
  (check-false (root-tooltip r) "not at once")
  (check-not-false (root-next-deadline r))
  (headless-tick! hl (- tooltip-delay 100))
  (check-false (root-tooltip r))
  (headless-tick! hl (+ tooltip-delay 10))
  (define tip (root-tooltip r))
  (check-true (tooltip? tip))
  (check-equal? (property tip 'text) "Save the file (Ctrl+S)")
  (check-true (> (rect-y (element-bounds tip)) y) "below the pointer")
  (check-eq? (root-hit r x y) b "a tooltip is never hit: the button keeps the pointer")
  (headless-move! hl (+ x 2) y)
  (check-eq? (root-tooltip r) tip "moving within the element keeps it")
  (headless-key! hl 'tab)
  (check-false (root-tooltip r) "a key hides it")
  (headless-move! hl (+ x 1) y) (headless-tick! hl 1000)
  (check-not-false (root-tooltip r))
  (headless-down! hl x y)
  (check-false (root-tooltip r) "a press hides it")
  (headless-up! hl x y)
  (define-values (px py) (centre plain))
  (headless-move! hl px py) (headless-tick! hl 1000)
  (check-false (root-tooltip r) "no tooltip on an element without one")
  (check-false (root-next-deadline r)))

(test-case "an element's wake: once, the last asked for, none once it has left the tree, beside a waiting tooltip"
  (define b (button "Save" #:tooltip "Save the file"))
  (define box (column #:padding 8 b))
  (define hl (make-headless box #:theme light-theme))
  (define r (headless-root hl))
  (define calls '())
  (define ((note v) now) (set! calls (cons v calls)))
  (element-wake! b 100 (note 'first)) (element-wake! b 200 (note 'second)) (element-wake! box 50 (note 'box))
  (headless-move! hl 20 20)
  (headless-tick! hl 60) (check-equal? calls '(box))
  (headless-tick! hl 150) (check-equal? calls '(box))
  (headless-tick! hl 260) (check-equal? calls '(second box))
  (headless-tick! hl 1000) (check-equal? calls '(second box)) (check-not-false (root-tooltip r))
  (element-wake! b 10 (note 'no)) (element-wake! b 0 #f)
  (check-false (root-next-deadline r))
  (element-wake! b 10 (note 'gone)) (remove-child! box b)
  (headless-tick! hl 100) (check-equal? calls '(second box)) (check-false (root-next-deadline r)))

(test-case "tooltips: a container's tooltip covers its children; the tooltip follows the theme"
  (define inner (text "Inner"))
  (define box (column #:padding 8 #:tooltip "About this group" inner))
  (define hl (make-headless (column box) #:theme dark-theme))
  (define-values (x y) (centre inner))
  (headless-move! hl x y) (headless-tick! hl 1000)
  (define tip (root-tooltip (headless-root hl)))
  (check-equal? (property tip 'text) "About this group")
  (check-eq? (let ([t (property tip 'theme)]) t) dark-theme))

(test-case "a label with a menu or a tooltip takes the pointer; a plain one passes it through"
  (define plain (text "Plain"))
  (define named (text "Wrap lines" #:context-menu (lambda () (menu (list (menu-item "Show Definition" void))))))
  (define hl (make-headless (column #:padding 8 plain named) #:theme light-theme))
  (define r (headless-root hl))
  (define-values (px py) (centre plain)) (define-values (nx ny) (centre named))
  (check-not-eq? (root-hit r px py) plain)
  (check-eq? (root-hit r nx ny) named)
  (headless-right-click! hl nx ny)
  (check-true (menu? (car (root-overlays r)))))

(require "../rally/private/tree/signal.rkt" "../rally/private/elements/signal-view.rkt" "../rally/private/elements/popup.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/text.rkt")

(test-case "popup: declarative, one way; takes no room; dismissal reports and keeps its content"
  (define open? (signal #f))
  (define dismissed 0)
  (define content (button "Inside"))
  (define p (popup #:open? open? #:on-dismiss (lambda () (set! dismissed (add1 dismissed)) (signal-set! open? #f))
                   content))
  (define anchor (button #:key 'anchor (text "Anchor") p))
  (define plain (button (text "Anchor")))
  (define hl (make-headless (column #:padding 10 #:gap 6 #:align 'start anchor plain) #:width 300 #:height 200
                            #:theme light-theme))
  (define r (headless-root hl))
  (check-equal? (rect-w (element-bounds anchor)) (rect-w (element-bounds plain)) "the popup takes no room")
  (check-false (popup-shown? p))
  (check-equal? (root-overlays r) '())
  (signal-set! open? #t)
  (headless-frame! hl)
  (check-true (popup-shown? p))
  (check-eq? (car (root-overlays r)) content)
  (define ab (element-absolute-bounds anchor))
  (check-true (>= (rect-y (element-absolute-bounds content)) (+ (rect-y ab) (rect-h ab) -2)) "below its anchor")
  (check-eq? (root-focused r) content "a modal popup takes the focus")
  (headless-key! hl 'escape)
  (check-equal? dismissed 1)
  (check-false (popup-shown? p))
  (check-equal? (root-overlays r) '())
  (check-eq? (root-focused r) #f "the focus goes back where it was")
  (signal-set! open? #t)
  (headless-frame! hl)
  (check-eq? (car (root-overlays r)) content "the same content opens again")
  (signal-set! open? #f)
  (headless-frame! hl)
  (check-false (popup-shown? p))
  (check-equal? dismissed 1 "closing from outside is not a dismissal"))

(test-case "popup: a plain #t closes itself when dismissed; a press outside dismisses"
  (define p (popup #:open? #t (button "Inside")))
  (define hl (make-headless (column #:padding 10 #:align 'start (button (text "A") p)) #:width 300 #:height 200
                            #:theme light-theme))
  (headless-frame! hl)
  (check-true (popup-shown? p))
  (headless-click! hl 290 190)
  (check-false (popup-shown? p))
  (check-false (property p 'open?)))

(test-case "popup: a column's first button gets the focus, and it goes back on closing (#70)"
  (define open? (signal #f))
  (define off (button "Off" #:enabled? #f))
  (define first-one (button "First"))
  (define opener (button (text "A") (popup #:open? open? #:on-dismiss (lambda () (signal-set! open? #f))
                                           (column (text "Pick one") off first-one (button "Second")))))
  (define hl (make-headless (column #:padding 10 #:align 'start opener) #:width 300 #:height 200 #:theme light-theme))
  (define r (headless-root hl))
  (root-focus! r opener)
  (signal-set! open? #t) (headless-frame! hl)
  (check-eq? (root-focused r) first-one)
  (headless-key! hl 'escape)
  (check-eq? (root-focused r) opener))

(test-case "popup: an open one follows the window's theme; content with a theme of its own keeps it (#69)"
  (define plain (button "Plain"))
  (define own (button "Own" #:theme light-theme))
  (define hl (make-headless (column #:padding 10 #:align 'start (button (text "A") (popup #:open? #t #:kind 'tooltip plain))
                                    (button (text "B") (popup #:open? #t #:kind 'tooltip own)))
                            #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (root-set-theme! (headless-root hl) dark-theme)
  (headless-frame! hl)
  (check-eq? (element-theme plain) dark-theme)
  (check-eq? (element-theme own) light-theme)
  (root-set-theme! (headless-root hl) light-theme)
  (headless-frame! hl)
  (check-eq? (element-theme plain) light-theme))

;; ---- a popup that closes during a press (rally #178) ----------------------------------------------------

(test-case "a popup closing elsewhere does not end a press: the release is heard and is a click"
  (define clicks 0)
  (define ok (button "OK" #:action (lambda () (set! clicks (add1 clicks)))))
  (define hl (make-headless (column #:padding 8 #:gap 8 ok) #:width 300 #:height 200 #:theme light-theme))
  (define r (headless-root hl))
  (headless-frame! hl)
  (define-values (x y) (centre ok))
  (headless-down! hl x y)
  (check-true (has-state? ok 'pressed))
  (define tip (button "A popup"))
  (root-open-overlay! r tip #:anchor (rect 200 100 0 0) #:placement 'pointer)
  (headless-frame! hl)
  (root-close-overlay! r tip)
  (headless-frame! hl)
  (check-true (has-state? ok 'pressed) "still pressed")
  (headless-up! hl x y)
  (check-false (has-state? ok 'pressed))
  (check-equal? clicks 1))

(test-case "a popup closing under a press ends it: its element is pressed no more, and the pointer is free"
  (define clicks 0)
  (define ok (button "OK" #:action (lambda () (set! clicks (add1 clicks)))))
  (define hl (make-headless (column #:padding 8 #:gap 8 ok) #:width 300 #:height 200 #:theme light-theme))
  (define r (headless-root hl))
  (headless-frame! hl)
  (define in-popup (button "In the popup" #:action (lambda () (set! clicks (+ clicks 10)))))
  (root-open-overlay! r in-popup #:anchor (rect 100 100 0 0) #:placement 'pointer)
  (headless-frame! hl)
  (define-values (px py) (centre in-popup))
  (headless-down! hl px py)
  (check-true (has-state? in-popup 'pressed))
  (root-close-overlay! r in-popup)
  (headless-frame! hl)
  (check-false (has-state? in-popup 'pressed))
  (headless-up! hl px py)
  (check-equal? clicks 0 "no click on what is gone")
  (define-values (x y) (centre ok))
  (headless-click! hl x y)
  (check-equal? clicks 1 "the next press is its own"))

(test-case "a tooltip that comes and goes during a drag does not end the drag"
  (define tipped (button "Tipped" #:tooltip "A tip"))
  (define area (scroll-area #:grow 1 (apply column (for/list ([i 60]) (button (format "B~a" i) #:tooltip "A tip")))))
  (define hl (make-headless (column tipped area) #:width 300 #:height 200 #:theme light-theme))
  (define r (headless-root hl))
  (headless-frame! hl)
  (define b (element-absolute-bounds area))
  (define x (+ (rect-x b) (rect-w b) -5)) (define y0 (+ (rect-y b) 5))
  (headless-down! hl x y0)
  (headless-move! hl 40 (+ y0 20))                  ; over a button with a tooltip, the thumb still held
  (define a (scroll-area-offset area))
  (check-true (> a 0))
  (headless-tick! hl (+ (current-inexact-milliseconds) 5000))
  (headless-frame! hl)
  (headless-move! hl 40 5)                          ; over another: a tooltip that was up goes
  (headless-frame! hl)
  (headless-move! hl 40 (+ y0 60))
  (check-true (> (scroll-area-offset area) a) "the thumb is still held")
  (headless-up! hl 40 (+ y0 60)))

(test-case "what a popup's layout makes has its style in the same frame (rally #416)"
  (define open? (signal #f)) (define names (signal '()))
  (define made (signal-view names (lambda (l) (apply row (for/list ([n l]) (button n #:key n))))))
  (define hl (make-headless (column (popup #:open? open? (column made))) #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (with-transaction (signal-set! open? #t) (signal-set! names '("One")))
  (headless-frame! hl)
  (define (width) (rect-w (element-bounds (findf button? (element-descendants made)))))
  (define first-frame (width))
  (headless-frame! hl)
  (check-equal? first-frame (width)))
