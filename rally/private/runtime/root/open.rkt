#lang racket/base
;; A root made and closed, and what has left its tree let go of.
(require "../../tree/element.rkt" "../../tree/action.rkt" "state.rkt" "scene.rkt" "damage.rkt" "effects.rkt" "leaving.rkt" "route.rkt"
         "contacts.rkt" "popups.rkt" "overlays.rkt" "drag.rkt")
(provide make-root root-close! let-go-of-gone!)

(define (make-root el #:width [w 400] #:height [h 300] #:scale [scale 1] #:theme [theme #f]
                   #:request-frame [request void] #:clock [clock current-inexact-milliseconds]
                   #:menus [menus #f])
  (check-free! 'make-root el)
  (define r (root el (make-weak-hasheq) '() (hasheq) (hasheq) '() #f 0 w h scale theme request '() '() #f #f #f #f (hasheqv) #t '() '() #f '() #f #f #t '() '() (hasheq) #f '() #f #f (lambda (d) #f) #t menus clock #f #f (hasheq) #f '() '() '() #f #f #f '() '() #f '()))
  (set-root-owner! r (lambda (msg . args)
                       (case msg
                         [(invalidated) (apply note! r args)]
                         [(damaged) (note-damage! r (car args))
                                    (when (style-moves? (car args) 'place) (effect-due! r (car args)))
                                    ((root-request r))]
                         ;; its children were damaged as they were placed, before what filters show of them could be told
                         [(overflowed) (damage-reshaped! r (car args))]
                         [(leaving) (note-leaving! r (car args))]
                         [(subtree) (apply note-subtree! r args)]
                         [(layout) (note-layout! r (car args))]
                         [(context) (hasheq 'theme (root-theme* r) 'scale (root-scale r))]
                         [(fire) (apply route! r args)]
                         [(life) (put-off! r (lambda () (settle-life! (car args)))) (request)]
                         [(claim-press) (claim! r (car args))]
                         [(shown-bounds) (element-shown-bounds (car args))]
                         [(root) r])))
  (set-element-owner! el (root-owner r))
  (for ([e (in-list (cons el (element-descendants el)))]) (set-root-style-dirty! r (cons e (root-style-dirty r))))
  (invalidate! el '(measure paint))
  (hash-set! roots r #t)
  (when root-made-hook (perform root-made-hook r))
  r)

;; For a host whose window closed. An element of r's may go into another root afterwards.
(define (root-close! r)
  (hash-remove! roots r)
  (for ([el (in-list (cons (root-element r) (map overlay-element (root-overlays r))))]) (set-element-owner! el #f))
  (end-drag! r #f)
  (for ([el (in-list (root-surfaced r))]) (leave-surface! r el))
  (set-root-overlays! r '())
  (when (pair? (root-backdrops r)) (set-root-backdrops! r '()) ((cdr (root-backdrop-host r)) '()))
  (set-root-wakes! r (hasheq))
  (set-root-moving! r (hasheq))
  (settle! r)
  (let ([w (root-watcher r)]) (when w (set-root-watcher! r #f) (perform (window-watcher-on-close w)))))

;; Lets go of what has left the tree, once a frame's layout is done: an element taken out and put back
;; before then (a pane that moves) keeps the focus. One that lost it hears 'blur. This is also where a
;; focus given ahead of its element (root-focus!) is settled: the element is there by now, or it is let go.
(define (let-go-of-gone! r)
  (set-root-scrolling! r (filter (lambda (a) (still-in r a)) (root-scrolling r)))
  (set-root-focus-awaited?! r #f)
  (define (gone? el) (and el (not (still-in r el))))
  (release-captures! r gone?)
  (let ([d (root-dragging r)])
    (when d
      (cond [(gone? (dragging-source d)) (end-drag! r #f)]
            [(gone? (dragging-target d)) (aim! r d #f #f)])))
  (when (gone? (root-hover r)) (hover-at! r (root-pointer r)))      ; what is there now
  (when (gone? (root-focus r)) (root-focus! r #f)))
