#lang racket/base
;; The racket/gui host for a Rally tree (design §5, "one window, one canvas"): a canvas% that owns
;; a root, runs a frame when something asked for one, and turns racket/gui's mouse and key events
;; into Rally's. The tree is drawn into a frame bitmap at the window's backing scale, damage only,
;; and on-paint copies the bitmap (issue #665 measures this against drawing to the canvas).
;;
;;   (new rally-surface% [parent p] [tree el] [theme t])   t: a theme, or a thunk that gives one
;;   (send s get-root)   (send s run-frame!)
;;   (send s set-theme t)        switch the theme; (send s theme-changed) when a thunk's answer
;;                               changed (the system went dark): either restyles the whole tree
;;
;; A canvas% whose tab focus is off is sent every key, Tab and Return included, so Rally's own
;; focus order sees them (control.rkt has the same note).
(require racket/class racket/gui/base racket/math
         "../../geom.rkt" "../../gfx.rkt" "../../theme.rkt" "../../private/element.rkt" "../../root.rkt"
         "../../input.rkt")
(provide rally-surface% gui-key->rally gui-mods)

;; racket/gui's clipboard, for every Rally control in this process
(current-clipboard (case-lambda [() (send the-clipboard get-clipboard-string 0)]
                                [(s) (send the-clipboard set-clipboard-string s 0)]))

(define (gui-mods e)
  (append (if (send e get-shift-down) '(shift) '()) (if (send e get-control-down) '(control) '())
          (if (send e get-meta-down) '(meta) '()) (if (send e get-alt-down) '(alt) '())))

;; A racket/gui key code as Rally's: printable characters stay characters; the rest are named.
(define (gui-key->rally code)
  (case code
    [(#\return #\newline numpad-enter) 'enter]
    [(#\backspace) 'backspace]
    [(#\rubout delete) 'delete]
    [(#\tab) 'tab]
    [(escape) 'escape]
    [(next) 'page-down]
    [(prior) 'page-up]
    [else code]))

(define rally-surface%
  (class canvas%
    (init tree [theme #f])
    (inherit get-dc get-client-size refresh)
    (super-new [style '(no-autoclear)])

    (define frame-pending? #f)
    (define (request!)
      (unless frame-pending?
        (set! frame-pending? #t)
        (queue-callback (lambda () (set! frame-pending? #f) (run-frame!)) #f)))

    (define-values (w0 h0) (get-client-size))
    (define scale (send (get-dc) get-backing-scale))
    (define root (make-root tree #:width (max 1 w0) #:height (max 1 h0) #:scale scale #:theme theme
                            #:request-frame request!))
    (define bitmap #f)
    (define (ensure-bitmap! w h s)
      (unless (and bitmap (= (send bitmap get-width) w) (= (send bitmap get-height) h)
                   (= (send bitmap get-backing-scale) s))
        (set! bitmap (make-bitmap (max 1 w) (max 1 h) #f #:backing-scale s))))
    (define/public (get-root) root)
    (define/public (set-theme t) (root-set-theme! root t) (request!))
    (define/public (theme-changed) (root-theme-changed! root) (request!))

    ;; One frame: style, layout, then paint the damage into the frame bitmap and show it.
    (define/public (run-frame!)
      (define-values (w h) (get-client-size))
      (define s (send (get-dc) get-backing-scale))
      (root-resize! root (max 1 w) (max 1 h) s)
      (ensure-bitmap! (max 1 w) (max 1 h) s)
      (define damage (root-frame! root))
      (schedule-tick!)
      (unless (null? damage)
        (define g (image-gfx bitmap))
        (define ground (theme-color (element-theme (root-element root)) 'window))
        (for ([d (in-list damage)]) (fill-rect! g ground (rect-x d) (rect-y d) (rect-w d) (rect-h d)))
        (root-paint! root g damage)
        (refresh)))

;; The root's next deadline (a tooltip's delay) as a one-shot timer.
    (define tick-timer #f)
    (define (schedule-tick!)
      (define due (root-next-deadline root))
      (when tick-timer (send tick-timer stop) (set! tick-timer #f))
      (when due
        (set! tick-timer
              (new timer% [notify-callback (lambda () (set! tick-timer #f)
                                             (root-tick! root (current-inexact-milliseconds)) (request!))]
                   [interval (max 1 (exact-ceiling (- due (current-inexact-milliseconds))))] [just-once? #t]))))

    (define/override (on-size w h) (request!))
    (define/override (on-paint)
      (when (or (not bitmap) (root-needs-frame? root)) (run-frame!))
      (when bitmap (send (get-dc) draw-bitmap bitmap 0 0)))

    (define/override (on-event e)
      (define x (send e get-x)) (define y (send e get-y))
      (define mods (gui-mods e))
      (case (send e get-event-type)
        [(left-down) (root-pointer! root 'pointer-down x y #:mods mods #:clicks 1)]
        [(left-up) (root-pointer! root 'pointer-up x y #:mods mods)]
        [(right-down) (root-pointer! root 'pointer-down x y #:mods mods #:button 'right)]
        [(right-up) (root-pointer! root 'pointer-up x y #:mods mods #:button 'right)]
        [(motion) (root-pointer! root 'pointer-move x y #:mods mods)]
        [(leave) (root-pointer! root 'pointer-leave x y)]
        [else (void)]))

    (define/override (on-char e)
      (define code (send e get-key-code))
      (define mods (gui-mods e))
      (case code
        [(wheel-up wheel-down)
         (define-values (x y) (values (send e get-x) (send e get-y)))
         (root-pointer! root 'wheel x y #:dy (if (eq? code 'wheel-up) -3 3) #:mods mods)]
        [(wheel-left wheel-right release) (void)]
        [else (root-key! root 'key-down (gui-key->rally code) #:mods mods)]))

    (define/override (on-focus on?)
      (cond [on? (unless (root-focused root)
                   (define order (focus-order root))
                   (when (pair? order) (root-focus! root (car order))))]
            [else (void)]))))
