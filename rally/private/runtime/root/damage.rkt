#lang racket/base
;; What is to be painted again: what an element that changed, moved, came or went showed, and shows now.
(require "../../base/geom.rkt" "../../tree/element.rkt" "state.rkt" "scene.rkt")
(provide note! note-damage! damage-reshaped! settle-past-clips! note-effects! note-subtree! note-layout!)

(define (note! r el kinds)
  (mark-accessibility! r el)
  (when (or (memq 'accessibility kinds) (memq 'measure kinds)) (set-root-accessibility-dirty?! r #t))
  (when (memq 'style kinds) (set-root-style-dirty! r (cons el (root-style-dirty r))))
  (when (memq 'paint kinds)
    (effect-due! r el)
    (damage-reshaped! r el)
    (define drawn (drawn-ink r el))
    ;; a root that has drawn nothing yet has nothing to compare with: what el drew was on another one's screen
    (if (and (root-surface r) (element-type-damage-differences? (element-type el)) (element-painted el))
        (set-root-differing! r (cons (cons el drawn) (root-differing r)))
        (add-damage! r drawn)))
  ((root-request r)))
;; Where el shows is to be painted again: its bounds cut by every ancestor that clips, so a change inside a
;; repaint boundary damages nothing outside it; and what is outside its bounds of it and of what is in it, for an element that moves, comes or goes.
(define (note-damage! r el)
  (unless (rect-empty? (element-bounds el)) (add-damage! r (element-damage-bounds el)))
  (for ([k (in-list (overflow-in r el))]) (add-damage! r (element-damage-bounds k)))
  (note-effects! r el)
  (damage-reshaped! r el))

;; An element's place is its layout's, which knows nothing of filters, so its bounds, and every point and rectangle in the
;; surface's coordinates that is reckoned from them, are where it would be without. These say where it shows.

;; Any change in an element that is blurred or moved, or is in one that is, damages all that the outermost of those shows.
(define (damage-reshaped! r el)
  (define outermost
    (and (not (hash-empty? (root-reshaped r)))
         (let up ([e el] [found #f]) (if e (up (element-parent e) (if (hash-ref (root-reshaped r) e #f) e found)) found))))
  (when outermost (add-damage! r (effect-ink r outermost))))
;; They change with the layout of any ancestor, whose own damage ends at its bounds.
(define (settle-past-clips! r)
  (define was (root-past-clips r)) (define now (find-past-clips r))
  (set-root-past-clips! r now)
  (define (damage-new! these those)
    (for* ([p (in-list these)] #:unless (member p those) [q (in-list (past-clip-rects p))]) (add-damage! r q)))
  (damage-new! was now)
  (damage-new! now was))
;; Damages what el and the elements in it show outside their bounds.
(define (note-effects! r el)
  (for ([e+fx (in-list (entries-within (root-effects r) el))] #:when (spills? (cdr e+fx)))
    (add-damage! r (effect-ink r (car e+fx)))))

;; note! for a whole subtree (one that joined the tree, or whose context changed), el's own mark
;; apart: its elements are styled in the next frame when 'style is among kinds, and where they are
;; drawn is repainted when 'paint is. One walk, with the offset passed down.
(define (note-subtree! r el kinds)
  (define style? (memq 'style kinds))
  (define paint? (memq 'paint kinds))
  (mark-accessibility! r el 'subtree)
  (when (or (memq 'accessibility kinds) (memq 'measure kinds)) (set-root-accessibility-dirty?! r #t))
  (when (or style? paint?)
    (define-values (ox oy)
      (let ([p (element-parent el)])
        (if p (let ([a (element-absolute-bounds p)]) (values (rect-x a) (rect-y a))) (values 0 0))))
    ;; what el itself may show of, cut by the ancestors that clip; each clipping element below cuts more
    (define outer (element-clip-bounds el))
    (let walk ([e el] [ox ox] [oy oy] [clip outer])
      (when style? (set-root-style-dirty! r (cons e (root-style-dirty r))))
      (define b (element-bounds e))
      (define x (+ ox (rect-x b))) (define y (+ oy (rect-y b)))
      (when (and paint? (not (rect-empty? b)))
        (set-root-damage! r (cons (rect-intersect clip (rect x y (rect-w b) (rect-h b))) (root-damage r))))
      (define kids (element-children e))
      (unless (null? kids)
        (define inner (if (element-clips? e) (rect-intersect clip (rect-translate (element-clip-rect e) x y)) clip))
        (for ([k (in-list kids)]) (walk k x y inner))))
    (when paint? (note-effects! r el) (damage-reshaped! r el)))
  ((root-request r)))

;; A size change climbed to b and stopped: the tree's top (the next frame lays out from it), or a
;; relayout boundary below it, laid out by itself in the next frame. An overlay's top is laid out in
;; every frame.
(define (note-layout! r b)
  (if (element-parent b)
      (set-root-boundaries! r (cons b (root-boundaries r)))
      (set-root-layout?! r #t)))
