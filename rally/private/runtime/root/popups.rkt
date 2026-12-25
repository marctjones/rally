#lang racket/base
;; Where the overlays go in a frame: beside their anchors, in the window or on a popup of the host's.
(require (only-in racket/math exact-ceiling) "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../drawing/paint.rkt"
         "state.rkt" "scene.rkt" "damage.rkt" "effects.rkt")
(provide place-overlays! leave-surface!)

;; Lays out and places the overlays, the lowest first. One goes to a popup of the host's, where there are any,
;; when its own side of the anchor has no room for it in the window, or when one below it has such a popup, which
;; would cover it. It keeps the popup until it closes.
(define (place-overlays! r)
  (define window (rect 0 0 (root-width r) (root-height r)))
  (define host (root-popups r))
  (define-values (room-w room-h)
    (if (and host (pair? (root-overlays r))) ((popup-host-room host)) (values 0 0)))
  (for/fold ([on-surface? #f]) ([o (in-list (reverse (root-overlays r)))])
    (define el (overlay-element o))
    (define modal? ((of-kind? 'modal) o))
    (define anchor (let ([a (overlay-anchor o)]) (if (procedure? a) (a) a)))
    (define-values (most-w most-h)
      (if host (values (max room-w (root-width r)) (max room-h (root-height r))) (values (root-width r) (root-height r))))
    ;; as wide as its content wants to be: one that takes all the width it is offered would be as wide as the display
    (define s (layout-child! el (if modal?
                                     (tight (root-width r) (root-height r))
                                     (constraints 0 (min most-w (size-w (intrinsic-size el))) 0 most-h))))
    (define-values (w h) (values (size-w s) (size-h s)))
    (define direction (property el 'direction))
    (define (beside where) (popup-position anchor w h where #:placement (overlay-placement o) #:direction direction))
    (define (fits?) (let-values ([(x y) (beside everywhere)]) (equal? (rect-intersect (rect x y w h) window) (rect x y w h))))
    (define surface? (and host (not modal?) (or on-surface? (and (memq el (root-surfaced r)) #t) (not (fits?)))))
    (when (and surface? (not (memq el (root-surfaced r))))
      (set-root-surfaced! r (cons el (root-surfaced r)))
      (note-damage! r el)    ; it leaves the window, and what a material puts under it may be another (goal-under)
      (effect-due! r el)
      (for ([k (in-hash-keys (root-glazed r))] #:when (eq? (element-root k) el)) (effect-due! r k)))
    (define-values (x y)
      (cond [modal? (values 0 0)]
            [surface?
             (define margins (margins-for r el w h))
             (hash-set! (element-data el) 'margins margins)
             ((popup-host-place! host) el anchor w h (overlay-placement o) direction margins)]
            [else (beside window)]))
    (place-child! el x y)
    (define b (element-bounds el))
    (unless (equal? b (element-datum el 'placed #f))
      (hash-set! (element-data el) 'placed b)
      (note-damage! r el))
    (or on-surface? surface?))
  (void))
;; How far the shadows of el, w x h, show left of, above, right of and below it, in whole points that are whole pixels where
;; the scale allows, so that el is on the pixels of its popup as it would be on the window's.
(define (margins-for r el w h)
  (define shadows (effect-shadows (effect-goal el)))
  (define (whole v)
    (define least (max 0 (exact-ceiling v)))
    (or (for/first ([k (in-range least (+ least 8))] #:when (integer? (* k (root-scale r)))) k) least))
  (cond
    [(null? shadows) '(0 0 0 0)]
    [else
     (define-values (left top right bottom) (shadow-reach shadows))
     (define o (call-hook el paint outline element-type-outline (rect 0 0 w h) #:check rect? w h))
     (map whole (list (- left (rect-x o)) (- top (rect-y o)) (- (+ (rect-right o) right) w) (- (+ (rect-bottom o) bottom) h)))]))
(define (leave-surface! r el)
  (when (memq el (root-surfaced r))
    (set-root-surfaced! r (remq el (root-surfaced r)))
    (set-root-popup-damage! r (filter (lambda (d) (not (eq? (car d) el))) (root-popup-damage r)))
    ((popup-host-close! (root-popups r)) el)))
