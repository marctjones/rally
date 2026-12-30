#lang racket/base
;; Which element is at a point, and who hears an event.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt"
         (only-in "../../tree/keys.rkt" key-lookup more-keys? await-more-keys!) (only-in "../../tree/paste-check.rkt" call-as-hearing) "../../drawing/effect.rkt" "state.rkt" "scene.rkt" "offers.rkt")
(provide root-hit claims? root-find find-in route! keeper-of)

;; The deepest visible element at (x, y) whose type claims the point; later children are on top.
(define (root-hit r x y) (root-find r x y claims?))
;; One that says what it #:drags takes a press wherever it is, as a label or a panel otherwise does not.
(define (claims? el lx ly) (or (call-hook el event hit element-type-hit #f lx ly) (and (property el 'drag) #t)))
;; The deepest visible one at (x, y) that found? takes, given the point in the element.
(define (root-find r x y found?)
  (for/or ([top (in-list (tops-in-reach r))]) (find-in r top x y found?)))
;; The trees the pointer can reach, the topmost first: down to a menu, and the menus it opened from, or to a modal one, or
;; to the window's own when there is none.
(define (tops-in-reach r)
  (let down ([os (root-overlays r)] [under-menu? #f])
    (cond
      [(null? os) (if under-menu? '() (list (root-element r)))]
      [else
       (define el (overlay-element (car os)))
       (case (overlay-kind (car os))
         [(menu) (cons el (down (cdr os) #t))]
         [(modal) (if under-menu? '() (list el))]
         [(suggestions) (if under-menu? (down (cdr os) #t) (cons el (down (cdr os) #f)))]
         [(tooltip) (down (cdr os) under-menu?)])])))
(define (find-in r top x0 y0 found?)
  (let loop ([el top] [ox 0] [oy 0] [x0 x0] [y0 y0])
    (define b (element-bounds el))
    ;; one that a filter moves is found where it shows; one that is squeezed to nothing shows nowhere
    (define m (moved-by r el))
    (define back (and m (matrix-inverse m)))
    (define-values (x y) (cond [back (matrix-point back x0 y0)] [m (values -inf.0 -inf.0)] [else (values x0 y0)]))
    (define lx (- x ox (rect-x b))) (define ly (- y oy (rect-y b)))
    (and (element-visible? el)
         (<= 0 lx) (< lx (rect-w b)) (<= 0 ly) (< ly (rect-h b))
         ;; a child is found only where it shows: inside what an element that clips shows it through
         (or (and (or (not (element-clips? el)) (rect-contains? (element-clip-rect el) lx ly))
                  (for/or ([c (in-list (reverse (element-children el)))])
                    (loop c (+ ox (rect-x b)) (+ oy (rect-y b)) x y)))
             (and (found? el lx ly) el)))))

;; A key binding of target's that matches e: a key-down whose key, with its modifiers, is bound; or more-keys, where that begins a sequence.
;; A later key of a sequence is an event of the type 'key-sequence, which what does not know of sequences leaves alone.
(define (binding-for target e)
  (and (key-event? e) (memq (key-event-type e) '(key-down key-sequence))
       (let ([keys (property target 'keys)])
         (and (positive? (hash-count keys))
              (let ([f (key-lookup keys (key-event-key e) (key-event-mods e))])
                ;; an action that cannot run now does not take its key
                (and f (or (not (action? f)) (action-enabled-now? f)) f))))))

;; Sends e to el, then up its ancestors, each seeing the pointer in its own coordinates: first, for
;; a key, the element's own key bindings (an application's #:keys, and its #:commands, win over what the element does
;; with that key by itself), then the element type's input hook (#t when it consumed the event:
;; element authors only). #t when something took it.
;; within?: whether it ends where the reach of the code that runs does, which is an owner's (state.rkt's fire-within!).
(define (route! r el e #:within? [within? #f])
  (define w (root-watcher r))
  (cond
    [w (define tell (perform #:default void #:owner #f (window-watcher-on-event w) e el))
       (define taker (route-up! r el e within?))
       (tell taker)
       (and taker #t)]
    [else (and (route-up! r el e within?) #t)]))
;; -> the element that took it, or #f
(define (route-up! r el e within?)
  ;; the target's origin in the surface, found once for el and stepped back to each ancestor's
  (define a (element-absolute-bounds el))
  (let up ([target el] [ox (rect-x a)] [oy (rect-y a)])
    (define-values (ex ey) (point-within r target (event-x e) (event-y e)))
    (define e* (event-at e (- ex ox) (- ey oy)))
    ;; a handler may take target out of the tree: where the event goes next is settled first
    (define parent (element-parent target))
    (define b (element-bounds target))
    (or (let ([action (or (binding-for target e) (key-offer r target e))])
          (and action (begin (if (more-keys? action) (await-more-keys!) (perform #:element target #:name 'keys action)) target)))
        (and (call-as-hearing target (lambda () (call-hook target event on-event element-type-on-event #f e*))) target)
        (and parent (or (not within?) (element-within-reach? parent)) (up parent (- ox (rect-x b)) (- oy (rect-y b)))))))
(define (keeper-of el key mods)
  (for/fold ([keeper #f]) ([e (in-list (cons el (element-ancestors el)))])
    (define kept (element-datum e 'kept-keys #f))
    (if (and kept (key-lookup kept key mods)) e keeper)))
