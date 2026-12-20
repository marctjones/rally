#lang racket/base
;; The base every rally control is built on (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome"): a
;; canvas% subclass, placed in ordinary racket/gui panels, that draws itself through the drawing
;; layer (rally/gfx.rkt) and keeps the state every control shares -- hover, pressed, focus, enabled --
;; plus Rackmac's own keyboard traversal: Tab and Shift-Tab between controls, Return for the
;; window's default button, Escape to close a dialog.
;;
;; A control subclass supplies:
;;   (draw-control g w h st)   paint the control on surface g, in state st (look.rkt's cstate)
;;   (hit? x y)                whether a click at (x, y) belongs to the control (default: anywhere)
;;   (press!)                  what a click, or Space, does (default: nothing)
;;   (handle-key e)            a key the control uses itself; #t when it did (default: Space presses)
;;   (handle-mouse e)          a mouse event the control uses itself first; #t when it did
;; and calls (fire! type) to run its callback with a control-event% of that type, so a callback has
;; racket/gui's shape, (lambda (control event) ...), and `command` replays one as racket/gui's does.
;;
;; Why the keys are Rackmac's: a canvas% whose tab focus is off (the default) is sent every key,
;; Tab and Return included (gui-lib's wxcanvas.rkt: `handles-key-code` answers #t), so the window's
;; own traversal never sees them. The Tab order is the window's tree, depth first, of the controls
;; that are shown, enabled and take focus (`focus-order`), unless the window was given one
;; (`set-focus-order!`).
;;
;; The canvas is 'transparent: what lies between a control's shapes is the window's own ground,
;; which follows the app's appearance (appearance.rkt sets NSApplication's), so a control never
;; paints a patch of another grey around itself.
(require racket/class racket/gui/base racket/list "../../gfx.rkt" "../../look.rkt" (only-in "../../theme.rkt" call-with-theme))
(provide control% control? refresh-all-controls!
         focus-order set-focus-order! move-focus! focus-mover
         press-default! close-dialog!)

;; Every live control, weakly, so a change of theme repaints them all (their colors are read when
;; they are drawn) without a callback per control keeping closed dialogs alive. The app calls
;; refresh-all-controls! when its theme changes.
(define live-controls (make-weak-hasheq))
(define (refresh-all-controls!)
  (for ([c (in-list (hash-keys live-controls))]) (send c refresh)))

(define control%
  (class canvas%
    (init parent [style '()] [enabled #t] [takes-focus? #t]
          [min-width #f] [min-height #f] [stretchable-width #f] [stretchable-height #f]
          [vert-margin 0] [horiz-margin 0])
    (init-field [callback (lambda (c e) (void))])
    ;; theme: this control's own (theme.rkt), or #f for the app's.
    (init [theme #f])
    (define own-theme theme)
    (define can-focus? takes-focus?)
    ;; Before super-new: canvas% may call enable while it is made.
    (define hover? #f)
    (define pressed? #f)
    (define focused? #f)
    (super-new [parent parent]
               [style (append '(transparent) (if can-focus? '() '(no-focus)) style)]
               [enabled enabled] [min-width min-width] [min-height min-height]
               [stretchable-width stretchable-width] [stretchable-height stretchable-height]
               [vert-margin vert-margin] [horiz-margin horiz-margin])
    (inherit get-width get-height refresh focus has-focus? is-enabled? get-top-level-window)
    (hash-set! live-controls this #t)

    (define/public (focusable?) can-focus?)
    (define/public (control-state) (cstate hover? pressed? focused? (is-enabled?)))
    (define/public (default-button?) #f)
    (define/public (get-theme) own-theme)
    (define/public (set-theme! t) (set! own-theme t) (refresh))

    ;; ---- what a subclass supplies ----
    (define/public (draw-control g w h st) (void))
    (define/public (hit? x y) #t)
    (define/public (press!) (void))
    (define/public (handle-key e)
      (cond [(eqv? (send e get-key-code) #\space) (press!) #t]
            [else #f]))
    (define/public (handle-mouse e) #f)

    ;; Runs the callback as racket/gui's controls do: (callback control event).
    (define/public (fire! type) (callback this (new control-event% [event-type type])))
    (define/public (command e) (callback this e))

    ;; ---- drawing ----
    ;; Not before layout has given it a size (a window not yet shown paints at 0 x 0).
    (define/override (on-paint)
      (define w (get-width)) (define h (get-height))
      (when (and (> w 1) (> h 1))
        (call-with-theme own-theme (lambda () (draw-control (canvas-gfx this) w h (control-state))))))

    (define/override (enable on?)
      (super enable on?)
      (unless on? (set! hover? #f) (set! pressed? #f))
      (refresh))

    (define/override (on-focus on?)
      (set! focused? on?)
      (refresh))

    ;; ---- mouse ----
    (define (set-hover! v) (unless (eq? v hover?) (set! hover? v) (refresh)))
    (define/override (on-event e)
      (unless (handle-mouse e)
        (define x (send e get-x)) (define y (send e get-y))
        (case (send e get-event-type)
          [(enter motion) (set-hover! (hit? x y))
                          (when (and pressed? (not (send e get-left-down))) (set! pressed? #f) (refresh))]
          [(leave) (set! pressed? #f) (set-hover! #f)]
          [(left-down)
           (when (and can-focus? (not (has-focus?))) (focus))
           (when (hit? x y) (set! pressed? #t) (refresh))]
          [(left-up)
           (define was pressed?)
           (set! pressed? #f)
           (refresh)
           (when (and was (hit? x y) (<= 0 x (get-width)) (<= 0 y (get-height))) (press!))]
          [else (super on-event e)])))

    ;; ---- keyboard ----
    (define/override (on-char e)
      (unless (or (handle-key e) (traverse-key! this e))
        (super on-char e)))))

(define (control? v) (is-a? v control%))

;; ---- the Tab order ------------------------------------------------------------------------------

;; Explicit orders, by top-level window, weakly.
(define explicit-orders (make-weak-hasheq))
;; Gives `window` its own Tab order: the controls in `controls`, in that order (those not shown,
;; not enabled or not taking focus are skipped when Tab is pressed). #f goes back to the tree's order.
(define (set-focus-order! window controls)
  (if controls (hash-set! explicit-orders window controls) (hash-remove! explicit-orders window)))

;; Whether w, and every container between it and root, is shown and enabled. root itself is not
;; asked, so the order of a window not yet shown (a test's) is the order it will have.
(define (live? w root)
  (let loop ([w w])
    (or (not w) (eq? w root)
        (and (send w is-shown?) (send w is-enabled?) (loop (send w get-parent))))))

;; The controls Tab visits in `root` (a top-level window or any container), in order.
(define (focus-order root)
  (define candidates
    (or (hash-ref explicit-orders root #f)
        (let walk ([w root])
          (cond [(control? w) (list w)]
                [(is-a? w area-container<%>) (append-map walk (send w get-children))]
                [else '()]))))
  (filter (lambda (c) (and (control? c) (send c focusable?) (live? c root))) candidates))

;; How focus is given: a parameter so tests, whose windows are never shown and so never take focus,
;; can see where it would go.
(define focus-mover (make-parameter (lambda (c) (send c focus))))

;; Moves the focus from control `from` to the next (delta 1) or previous (-1) one in its window's
;; Tab order, wrapping around, and tells that control it was reached by the keyboard (on-tab-in: a
;; text field selects its text). #t when there was somewhere to go.
(define (move-focus! from delta)
  (define order (focus-order (send from get-top-level-window)))
  (cond
    [(null? order) #f]
    [else
     (define i (or (index-of order from eq?) (if (> delta 0) -1 0)))
     (define next (list-ref order (modulo (+ i delta) (length order))))
     ((focus-mover) next)
     (send next on-tab-in)              ; racket/gui calls it only for its own traversal
     #t]))

;; Return: presses the window's default button (a button-control% made with #:default? #t) when
;; one is shown and enabled. #t when it did.
(define (press-default! from)
  (define top (send from get-top-level-window))
  (define b (for/first ([c (in-list (focus-order top))] #:when (send c default-button?)) c))
  (and b (begin (send b press!) #t)))

;; Escape: closes a dialog, as racket/gui's dialogs do (asking can-close? first). #t when it did.
(define (close-dialog! from)
  (define top (send from get-top-level-window))
  (and (is-a? top dialog%)
       (begin (when (send top can-close?) (send top on-close) (send top show #f)) #t)))

(define (traverse-key! c e)
  (define code (send e get-key-code))
  (cond
    [(and (eqv? code #\tab) (not (send e get-meta-down)) (not (send e get-control-down)))
     (move-focus! c (if (send e get-shift-down) -1 1))
     #t]
    [(memv code '(#\return #\newline numpad-enter)) (press-default! c)]
    [(eq? code 'escape) (close-dialog! c)]
    [else #f]))
