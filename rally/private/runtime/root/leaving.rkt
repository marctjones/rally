#lang racket/base
;; What still shows of an element that left (rally #359).
(require "../../tree/element.rkt" "../../drawing/on-the-way.rkt" (only-in "../../drawing/motion.rkt" transition-for)
         (submod "../../drawing/gfx.rkt" recording) "state.rkt" "scene.rkt" "damage.rkt" "paint.rkt")
(provide (struct-out leaving) note-leaving! settle-ghosts!)

;; It is out of the tree at once, so nothing finds it. Its picture, the lists it last drew, fades where it was in its container,
;; below what is there now, as the 'transition of its style that covers 'leave says.

;; element, parent: which left what. ops: its picture in the coordinates of parent, inside box; #f when it goes at once.
(struct leaving (element parent spec box ops))
(define (note-leaving! r el)
  (define spec (hash-ref (element-style-map el) 'transition #f))
  (when spec
    (define fades? (and (transition-for spec 'leave) (root-clock r) (root-surface r) (element-painted el) (element-shown? el)))
    (define box (if fades? (shown-box r el) nothing))
    (define g (and fades? (recording-gfx (root-surface r))))
    (when g (paint-element el g box 0 0 #f (scene (root-effects r) (hasheq) '() (hasheq)) #f))
    (set-root-leaving! r (cons (leaving el (element-parent el) spec box (and g (recorded g))) (root-leaving r)))))
(define (settle-ghosts! r)
  (define gone (filter (lambda (l) (not (still-in r (leaving-element l)))) (reverse (root-leaving r))))
  (set-root-leaving! r '())
  ;; if it comes back it is new here
  (for ([l (in-list gone)]) (hash-remove! (element-data (leaving-element l)) 'effect))
  (define was (root-ghosts r))
  (define now (root-time r))
  (define (ghost-of parent spec box ops run from)
    (define shows? (and ops (still-in r parent) (element-shown? parent)))
    (define next (and shows? (run-toward run from 0 (element-theme parent) spec 'leave now)))
    (and next (ghost parent spec box ops next)))
  (define ghosts
    (append (filter values (for/list ([g (in-list was)]) (ghost-of (ghost-parent g) (ghost-spec g) (ghost-box g) (ghost-ops g) (ghost-run g) 0)))
            (filter values (for/list ([l (in-list gone)]) (ghost-of (leaving-parent l) (leaving-spec l) (leaving-box l) (leaving-ops l) #f 1)))))
  (set-root-ghosts! r ghosts)
  (for ([g (in-list (append was ghosts))] #:when (still-in r (ghost-parent g)))
    (add-damage! r (ghost-ink r g))
    (damage-reshaped! r (ghost-parent g)))
  (for ([g (in-list ghosts)]) (element-animate! (ghost-parent g) '(effect))))
