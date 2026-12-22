#lang racket/base
;; The gallery's page of motion: the same controls twice, on the same signals, as designed and with reduced motion.
(require racket/contract/base racket/list
         "page.rkt" "../../element.rkt" "../../geom.rkt" "../../gfx.rkt" "../../motion.rkt" "../../root.rkt" "../../signal.rkt" "../../layout.rkt" "../../style.rkt"
         "../../theme.rkt" "../../theme/default.rkt" "../../controls/choice.rkt" "../../controls/simple.rkt" "../../elements/image.rkt" "../../elements/progress.rkt"
         "../../elements/reveal.rkt" "../../elements/scroll-area.rkt" "../../elements/slider.rkt" "../../host/headless.rkt")
(provide (contract-out [motion-pages (listof page?)]))

;; Rally's buttons change at once. An application whose buttons fade says so in a rule.
(define-element-style fading-style
  [#:class fading transition (transition 'motion-normal #:of '(background border foreground) #:easing 'linear)])
(define (with-fading t) (theme-refine t 'button fading-style))
(define usual (with-fading light-theme))
(define calm (with-fading (fluent-theme #:scheme 'light #:reduced-motion? #t)))

(struct state (on? size open? done))

(define (panel key title theme s)
  (define ((keep! to) v) (signal-set! to v))
  (define (name what) (string-append what ", " title))
  (column #:key key #:theme theme #:grow 1 #:gap 14 #:padding 14 #:align 'start
          #:backdrop (lambda (el g w h) (fill-rect! g (theme-color (property el 'theme) 'window) 0 0 w h))
          (text title #:style-class 'subtitle)
          (switch "A knob that slides" #:key (list key 'switch) #:checked? (state-on? s) #:on-change (keep! (state-on? s)))
          (radio-group '("A dot" "that grows") #:name (name "Dot") #:selection (state-size s) #:on-change (keep! (state-size s)))
          (slider #:key (list key 'slider) #:name (name "Done") #:width 220 #:value (state-done s) #:on-change (keep! (state-done s)))
          (progress #:key (list key 'progress) #:name (name "Work done") #:width 220 #:value (signal-map (lambda (v) (/ v 100)) (state-done s)))
          (text "How much is left is not known")
          (progress #:key (list key 'busy) #:name (name "Working") #:width 220 #:value #f)
          (row #:gap 6 (button "Fades" #:style-class 'fading) (choice '("A choice" "fades too") #:name (name "Choice")))
          (column #:gap 0 #:align 'start
                  (button #:key (list key 'expander) #:style-class 'subtle #:expanded? (state-open? s)
                          #:action (lambda () (signal-update! (state-open? s) not))
                          (icon (signal-map (lambda (o?) (if o? 'chevron-down 'chevron-right)) (state-open? s)) #:look-from 'parent)
                          "What opens slides out")
                  (reveal #:key (list key 'inside) #:open? (state-open? s) #:gap 6 #:padding 8 #:align 'start
                          (checkbox "Keep a copy") (checkbox "Tell me when it is done"))
                  (text "and what is below makes room" #:style-class 'secondary))))

(define (motion-view)
  (define s (state (signal #f) (signal 0) (signal #f) (signal 40)))
  (scroll-area #:grow 1
    (row #:gap 12 #:align 'stretch (panel 'usual "As designed" usual s) (panel 'calm "Reduced motion" calm s))))

;; The page in a window whose time a check sets.
(define (timed)
  (define now 0)
  (define el (motion-view))
  (define hl (make-headless (column el) #:width 780 #:height 460 #:theme light-theme #:clock (lambda () now)))
  (values hl el (lambda (ms) (set! now ms) (headless-frame! hl))))
(define (height el key) (rect-h (element-bounds (part el key))))

(define motion-page
  (page 'motion "Motion" #:icon 'arrow-redo #:about "The same controls twice: with the theme's transitions, and for a person who asked for less motion."
        #:view motion-view
        #:exercise (exercise "Turn a switch, with all that moves on the page"
                             (lambda (el r)
                               (root-focus! r (part el '(usual switch)))
                               (lambda (i) (when (zero? (modulo i 10)) (press! r #\space)))))
        #:checks
        (list
         (check "an expander opens in time as designed, and at once with reduced motion"
                (lambda (_hl _el)
                  (define-values (hl el at) (timed))
                  (click! hl (part el '(usual expander)))
                  (at 60)
                  (define full (height el '(calm inside)))
                  (expect "open" (> full 40) #t)
                  (expect "on its way" (< 0 (height el '(usual inside)) full) #t)
                  (at 300) (expect "there" (height el '(usual inside)) full)
                  (root-close! (headless-root hl))))
         (check "only what moves is drawn again"
                (lambda (_hl _el)
                  (define-values (hl el at) (timed))
                  (at 1000)
                  (define bar (element-absolute-bounds (part el '(usual busy))))
                  (expect "the bar" (for/and ([d (in-list (at 1016))]) (equal? (rect-intersect d bar) d)) #t)
                  (root-close! (headless-root hl)))))
        #:gaps (list (gap 274 "The system's reduced motion setting, followed") (gap 275 "A list's selection mark and wheel, which change at once"))))

(define motion-pages (list motion-page))
