#lang racket/base
;; What a finger means: a tap, a scroll, a long press or a press (rally #383).
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/input.rkt" "../../mechanisms/touch.rkt"
         "../../drawing/theme.rkt" "state.rkt" "route.rkt" "contacts.rkt" "overlays.rkt" "drag.rkt" "commands.rkt" "press.rkt")
(provide finger-in! cancel-pan! pan-due run-pan! stop-pan! press-due long-presses!)

;; What a finger means is not known when it comes down, so what it is on shows as pressed and is told nothing yet:
;; - lifted where it was, it is a tap: the press and the release are told together, and make a click;
;; - moved, it scrolls the nearest element above it that scrolls that way (an element type's #:pans), as wheel events with
;;   the phases a touchpad's have, and what it began runs on when it is lifted. Where nothing scrolls that way it is a
;;   press: told where it began, and its moves after it, so a slider in a page that scrolls down follows a finger sideways;
;; - held, it opens the context menu, and where there is none it is a press.
;; Each finger has its own contact. An element hears one at a time: a second one on it is let be, and so is one that would
;; scroll while another does. A finger that comes down while a scroll runs on stops it, and taps nothing.
(define (finger-in! r type x y mods e)
  (define id (pointer-event-id e))
  (define c (contact-with r id))
  (define kind (and c (contact-kind c)))
  (case type
    [(pointer-down)
     (define stopped? (stop-pan! r))
     (define target (root-hit r x y))
     (cond
       [(root-dragging r) (void)]
       [(not target) (route-pointer! r type x y 'left mods e #f)]
       [(held? r target) (void)]
       [else
        (hide-tooltip! r)
        (add-contact! r (contact id target e (if stopped? 'stopping 'waiting) #f))
        (when (and (element-enabled? target) (not stopped?)) (add-state! target 'pressed))
        ((root-request r))])]      ; the host is to know when it becomes a long press
    [(pointer-move)
     (cond
       [(not c) (when (root-dragging r) (drag-pointer! r type x y 'left mods e))]
       [else
        (case kind
          [(waiting stopping) (when (moved? c x y) (finger-moves! r c x y mods e))]
          [(press) (finger-pressed! r type x y mods e)]
          [(panning) (pan-to! r x y (event-time e))]
          [else (void)])])]
    [(pointer-up)
     (cond
       [(not c) (when (root-dragging r) (drag-pointer! r type x y 'left mods e))]
       [else
        (case kind
          [(waiting)
           (cond [(moved? c x y) (let-go! r c)]      ; the system took it: it ends outside the window
                 [else (press-late! r c) (finger-pressed! r type x y mods e)])]
          [(press) (finger-pressed! r type x y mods e)]
          [(panning) (pan-to! r x y (event-time e)) (pan-lifted! r (event-time e))]
          [else (void)])
        (drop-contact! r id)])]
    [else (void)]))
(define (moved? c x y)
  (define e (contact-event c))
  (> (max (abs (- x (event-x e))) (abs (- y (event-y e)))) slop))
(define (finger-pressed! r type x y mods e)
  (unless (drag-pointer! r type x y 'left mods e)
    (route-pointer! r type x y 'left mods (struct-copy pointer-event e [button 'left]) (root-hit r x y))))
;; What c is on is told of the press now.
(define (press-late! r c)
  (define e (struct-copy pointer-event (contact-event c) [button 'left]))
  (define target (still-in r (contact-element c)))
  (let-go! r c)
  (drop-contact! r (contact-id c))
  (when target (route-pointer! r 'pointer-down (event-x e) (event-y e) 'left (event-mods e) e target)))
(define (finger-moves! r c x y mods e)
  (define from (contact-event c))
  (define way (if (> (abs (- x (event-x from))) (abs (- y (event-y from)))) 'x 'y))
  (define target (still-in r (contact-element c)))
  (define (pans a) (if (element-enabled? a) (call-hook a event pans element-type-pans '() #:check list?) '()))
  (define panner (and target (findf (lambda (a) (memq way (pans a))) (cons target (element-ancestors target)))))
  (cond
    [(and panner (not (root-pan r)))
     (let-go! r c)
     (set-contact-kind! c 'panning)
     (dismiss-suggestions! r target)
     (define now (event-time e))
     (set-root-pan! r (pan (contact-id c) panner (pans panner) (list (list now x y)) 0 0 now))
     (tell-pan! r (root-pan r) 'began 0 0 now)]
    [(or panner (eq? (contact-kind c) 'stopping)) (let-go! r c)]
    [else (press-late! r c)
          (finger-pressed! r 'pointer-move x y mods e)]))

;; A finger's way, in pixels, as a scroll of what it pans: the content goes with the finger.
(define (tell-pan! r p phase dx dy time)
  (define to (scroll-target! r (pan-panner p) phase))
  (define (along axis d) (if (memq axis (pan-axes p)) (/ (- d) wheel-step) 0))
  (when (still-in r to)
    (define b (element-absolute-bounds to))
    (route! r to (make-wheel-event #:x (+ (rect-x b) (/ (rect-w b) 2)) #:y (+ (rect-y b) (/ (rect-h b) 2))
                                   #:dx (along 'x dx) #:dy (along 'y dy) #:phase phase #:time time))))
(define (pan-to! r x y time)
  (define p (root-pan r))
  (when p
    (define before (car (pan-places p)))
    (define places (pan-places p))
    (set-root-pan! r (struct-copy pan p [places (cons (list time x y) (if (> (length places) 20) (take places 20) places))]))
    (tell-pan! r p 'changed (- x (cadr before)) (- y (caddr before)) time)))
(define (pan-lifted! r time)
  (define p (root-pan r))
  (when p
    (tell-pan! r p 'ended 0 0 time)
    (define-values (vx vy) (pan-speed (pan-places p) time))
    (define-values (x y) (values (if (memq 'x (pan-axes p)) vx 0) (if (memq 'y (pan-axes p)) vy 0)))
    (set-root-pan! r (and (still-in r (pan-panner p)) (> (max (abs x) (abs y)) moving-speed)
                          (not (theme-axis (element-theme (pan-panner p)) 'reduced-motion?))
                          (struct-copy pan p [id #f] [vx x] [vy y] [time time])))
    ((root-request r))))
(define pan-step 16)     ; ms
(define (pan-due r) (let ([p (root-pan r)]) (and p (not (pan-id p)) (+ (pan-time p) pan-step))))
(define (run-pan! r now)
  (define due (pan-due r))
  (when (and due (>= now due))
    (define p (root-pan r))
    (define ms (- now (pan-time p)))
    (define-values (dx vx) (run-on (pan-vx p) ms))
    (define-values (dy vy) (run-on (pan-vy p) ms))
    (cond
      [(and (still-in r (pan-panner p)) (> (max (abs vx) (abs vy)) moving-speed))
       (set-root-pan! r (struct-copy pan p [vx vx] [vy vy] [time now]))
       (tell-pan! r p 'momentum dx dy now)]
      [else (stop-pan! r now)])))
;; The system took finger id, which scrolled: the scroll ends where it is, and nothing runs on.
(define (cancel-pan! r id time)
  (define p (root-pan r))
  (when (and p (eqv? (pan-id p) id))
    (set-root-pan! r #f)
    (tell-pan! r p 'ended 0 0 time)))
;; What runs on stops. -> whether anything did
(define (stop-pan! r [now (current-inexact-milliseconds)])
  (define p (root-pan r))
  (cond [(and p (not (pan-id p)))
         (set-root-pan! r #f)
         (tell-pan! r p 'momentum-ended 0 0 now)
         #t]
        [else #f]))
;; The fingers held long enough, by now.
(define (press-due r)
  (for/fold ([due #f]) ([c (in-hash-values (root-contacts r))] #:when (eq? (contact-kind c) 'waiting))
    (define at (+ (event-time (contact-event c)) long-press))
    (if due (min due at) at)))
(define (long-presses! r now)
  (for ([c (in-list (hash-values (root-contacts r)))]
        #:when (and (eq? (contact-kind c) 'waiting) (>= now (+ (event-time (contact-event c)) long-press))))
    (define target (still-in r (contact-element c)))
    (define e (struct-copy pointer-event (contact-event c) [button 'right]))
    (when target
      (note-input! r #f)
      (focus-pressed! r target)
      (if (context-menu! r target (event-x e) (event-y e) e)
          (let-go! r c)
          (press-late! r c)))))
