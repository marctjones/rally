#lang racket/base
;; The pointer's events as a host gives them, the system's gestures, and the pointer's shape.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" (only-in "../../tree/paste-check.rkt" call-as-input) "../../mechanisms/input.rkt" "../../mechanisms/touch.rkt" "state.rkt"
         "route.rkt" "drag.rkt" "press.rkt" "fingers.rkt")
(provide root-cursor root-pointer! root-gesture!)

;; The shape the pointer has where it is: what the element it is over says, else the nearest container that says. A
;; press keeps the shape of what was pressed, so a divider's stays while it is dragged. Over a disabled element, the
;; arrow. An element with a #:cursor of its own counts even where it takes no pointer events, as a label does not.
(define (root-cursor r)
  (define at (root-pointer r))
  (define d (root-dragging r))
  (define el (and at (or (for/or ([c (in-hash-values (root-contacts r))]) (still-in r (contact-element c)))
                         (root-find r (car at) (cdr at) (lambda (el x y) (or (claims? el x y) (and (property el 'cursor) #t)))))))
  (cond
    [d (if (dragging-action d) 'grabbing 'not-allowed)]
    [(and el (element-enabled? el))
     (define (of a)
       (define b (element-absolute-bounds a))
       (define-values (x y) (values (- (car at) (rect-x b)) (- (cdr at) (rect-y b))))
       (define own (property a 'cursor))
       (or (if (procedure? own) (perform #:default #f #:element a #:kind 'event #:name 'cursor own x y) own)
           (call-hook a event cursor element-type-cursor #f x y)))
     (or (for/or ([a (in-list (cons el (element-ancestors el)))]) (of a)) 'default)]
    [else 'default]))
(define (root-pointer! r type x y #:button [button 'left] #:clicks [clicks 1] #:mods [mods '()]
                       #:dx [dx 0] #:dy [dy 0] #:device [device 'mouse] #:id [id 0] #:pressure [pressure #f]
                       #:phase [phase #f])
  (define e (if (eq? type 'wheel)
                (make-wheel-event #:x x #:y y #:dx dx #:dy dy #:mods mods #:phase phase)
                (make-pointer-event type #:x x #:y y #:button button #:clicks clicks #:mods mods
                                    #:device device #:id id #:pressure pressure)))
  (define watched? (let ([w (root-watcher r)]) (and w (perform #:default #f #:owner #f (window-watcher-on-pointer w) type x y))))
  (unless watched? (call-as-input #f (lambda () (pointer-in! r type x y button mods e))))
  (void))
(define (pointer-in! r type x y button mods e)
  (if (finger? e) (finger-in! r type x y mods e) (mouse-in! r type x y button mods e)))
(define (mouse-in! r type x y button mods e)
  (when (eq? type 'pointer-down) (stop-pan! r))
  (define target (and (not (eq? type 'pointer-leave)) (root-hit r x y)))
  (set-root-pointer! r (and (not (eq? type 'pointer-leave)) (cons x y)))
  (when (stale-hints! r) ((root-request r)))
  (unless (drag-pointer! r type x y button mods e) (route-pointer! r type x y button mods e target)))

;; The system recognised a gesture at (x, y): it goes to what is there and up from it (input.rkt's gesture-event).
(define (root-gesture! r type x y #:phase [phase #f] #:scale [scale 1] #:angle [angle 0] #:direction [direction #f]
                       #:mods [mods '()])
  (define target (root-hit r x y))
  (when target
    (route! r target (make-gesture-event type #:x x #:y y #:phase phase #:scale scale #:angle angle #:direction direction
                                         #:mods mods)))
  (void))
