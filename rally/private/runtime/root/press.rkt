#lang racket/base
;; What a press, a move, a release and the wheel do, whichever pointer they come from.
(require "../../tree/element.rkt" (only-in "../../tree/action.rkt" perform) "../../mechanisms/input.rkt" "../../mechanisms/touch.rkt" "state.rkt" "route.rkt" "contacts.rkt" "overlays.rkt"
         "commands.rkt" "objects.rkt" "object-at.rkt" "offers.rkt" (only-in "scene.rkt" point-within) "../../base/geom.rkt")
(provide tooltip-delay finger? route-pointer! focus-pressed! scroll-target!)

(define tooltip-delay 500)

(define (focus-on-press? el)
  (or (not (type-property (element-type el) 'focus-on-press?)) (property el 'focus-on-press?)))
;; A finger is not over anything, so it hovers nowhere and shows no tooltip.
(define (finger? e) (and (pointer-event? e) (eq? (pointer-event-device e) 'touch)))
(define (route-pointer! r type x y button mods e target)
  (define id (if (pointer-event? e) (pointer-event-id e) 0))
  (case type
    [(pointer-leave) (set-hover! r #f) (hide-tooltip! r)]
    [(pointer-move)
     (unless (finger? e)
       (set-hover! r (hoverable target))
       (note-tooltip! r target x y (event-time e)))
     (route! r (or (still-in r (captured-by r id)) target (passed-through r x y) (root-element r)) e)]
    [(pointer-down)
     (hide-tooltip! r)
     (end-keys! r)
     (note-input! r #f)
     (dismiss-suggestions! r target)
     (when (and (not target) (pair? (menus r))) (dismiss! r (car (menus r))))
     (when target
       (focus-pressed! r target)
       (when (and (element-enabled? target) (eq? button 'left))
         (add-contact! r (contact id target e 'press (cons x y)))
         (add-state! target 'pressed))
       (route! r target e)
       (when (eq? button 'right) (context-menu! r target x y e)))]
    [(pointer-up)
     (define cap (captured-by r id))
     (define down (contact-with r id))
     (drop-contact! r id)
     (when (and cap (not (held? r cap))) (remove-state! cap 'pressed))
     (route! r (or (still-in r cap) target (root-element r)) e)
     ;; a click: the left button released over the element it was pressed on
     (when (and cap target (eq? button 'left) (or (eq? target cap) (memq cap (element-ancestors target))) (element-enabled? cap))
       (define click (struct-copy pointer-event e [type 'click]))
       (define run (command-for-click r cap down x y click))
       (if run (perform #:element cap #:name 'click run) (route! r cap click)))
     ;; what was pressed heard the moves outside it too, after it was told that the pointer left
     (when (and (still-in r cap) (not (let ([h (root-hover r)]) (and h (memq cap (cons h (element-ancestors h)))))))
       (tell-left! r cap))]
    [(wheel) (dismiss-suggestions! r target)
             (define to (scroll-target! r target (wheel-event-phase e)))
             (when to (route! r to e))]))
;; The declared command that a click runs on the thing it is on, which then hears no click itself; or #f. Not after the pointer went
;; elsewhere meanwhile, as when a text was selected.
(define (command-for-click r cap down x y click)
  (define from (contact-event down))
  (and (pair? (commands-around cap))
       (< (+ (abs (- x (event-x from))) (abs (- y (event-y from)))) 4)
       (let ([found (object-at r x y values)])
         (and found (not (and (written-object? (car found)) (null? (remq 'shift (event-mods click)))))
              (press-offer r (cdr found) (shown-object-value (car found)) click)))))
;; The element at (x, y) that an open menu lets the pointer's moves through to, where it shows, or #f. None from behind a
;; modal overlay.
(define (passed-through r x y)
  (for/or ([o (in-list (root-overlays r))] #:break ((of-kind? 'modal) o))
    (define el (still-in r (overlay-pass-through o)))
    (and el (find-in r (element-root el) x y (lambda (a lx ly) (eq? a el))))))
;; The focus goes to what was pressed, or the nearest above it that takes it.
(define (focus-pressed! r target)
  (define f (findf element-focusable? (cons target (element-ancestors target))))
  (when (and f (focus-on-press? f)) (root-focus! r f)))

;; A scroll stays with what it began on until the next begins, momentum and all, whatever has come under the pointer since:
;; the end of it is for the element that heard the beginning. When that one is gone, what held it goes on.
(define (scroll-target! r target phase)
  (when (eq? phase 'began) (set-root-scrolling! r (if target (cons target (element-ancestors target)) '())))
  (or (and phase (findf (lambda (a) (still-in r a)) (root-scrolling r))) target))

;; -> the element whose tooltip is for the point, and its text, or #f and #f. One that has several, for parts of itself, as a grid has for its
;; cells, keeps a procedure of a point in it under 'tooltip-at in its data, which gives a text or #f.
(define (tooltip-for r el x y)
  (define (tip-of a)
    (define at (element-datum a 'tooltip-at #f))
    (define t (or (and at (let ([b (element-absolute-bounds a)])
                            (define-values (ax ay) (point-within r a x y))
                            (at (- ax (rect-x b)) (- ay (rect-y b)))))
                  (property a 'tooltip)))
    (and (string? t) (not (string=? t "")) t))
  (let up ([a el]) (if a (let ([t (tip-of a)]) (if t (values a t) (up (element-parent a)))) (values #f #f))))
(define (note-tooltip! r target x y now)
  (define-values (owner text) (if (null? (menus r)) (tooltip-for r target x y) (values #f #f)))
  (define pending (root-tip-pending r))
  (define shown (root-tip r))
  (cond
    [(and shown (eq? owner (car shown)) (equal? text (property (cdr shown) 'text))) (void)]   ; still over the one showing
    [(and pending (eq? owner (vector-ref pending 0)) (equal? text (vector-ref pending 4)))   ; still waiting on the same one
     (vector-set! pending 1 x) (vector-set! pending 2 y)]
    [else
     (hide-tooltip! r)
     (set-root-tip-pending! r (and owner (vector owner x y (+ now tooltip-delay) text)))]))
