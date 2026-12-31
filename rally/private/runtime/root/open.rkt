#lang racket/base
;; A root made and closed, and what has left its tree let go of.
(require racket/list "../../tree/element.rkt" "../../tree/action.rkt" "state.rkt" "scene.rkt" "damage.rkt" "effects.rkt" "leaving.rkt" "route.rkt"
         "contacts.rkt" "popups.rkt" "overlays.rkt" "drag.rkt" "off.rkt" (only-in "paint.rkt" keep-lists!) (only-in "../../drawing/on-the-way.rkt" track-without))
(provide make-root root-close! let-go-of-gone!)

(define (make-root el #:width [w 400] #:height [h 300] #:scale [scale 1] #:theme [theme #f]
                   #:request-frame [request void] #:clock [clock current-inexact-milliseconds])
  (check-free! 'make-root el)
  (define r (root el (make-weak-hasheq) '() (hasheq) (hasheq) '() #f 0 w h scale theme request '() '() #f #f #f #f (hasheqv) #t '() '() #f '() #f #f #t '() '() (hasheq) #f '() #f #f (lambda (d) #f) #f #t #f clock #f #f (hasheq) #f '() '() '() #f #f #f '() '() #f #f #f '() #f (make-weak-hasheq) (make-weak-hasheq) #f #f))
  (set-root-host! r
    (tree-host
     (lambda (el kinds) (note! r el kinds))
     (lambda (el)
       (note-damage! r el)
       (when (style-moves? el 'place) (effect-due! r el))
       ((root-request r)))
     ;; its children were damaged as they were placed, before what filters show of them could be told
     (lambda (el) (damage-reshaped! r el))
     (lambda (el) (note-leaving! r el))
     (lambda (el kinds) (note-subtree! r el kinds))
     (lambda (el) (note-layout! r el))
     (lambda () (hasheq 'theme (root-theme* r) 'scale (root-scale r)))
     (lambda (el e within?) (route! r el e #:within? within?))
     (lambda (el) (put-off! r (lambda () (settle-life! el))) (request))
     (lambda (el) (claim! r el))
     element-shown-bounds
     (lambda () r)
     (lambda (el from) (note-moved! r el from))))
  (set-element-host! el (root-host r))
  (for ([e (in-list (cons el (element-descendants el)))]) (set-root-style-dirty! r (cons e (root-style-dirty r))))
  (invalidate! el '(measure paint))
  (hash-set! roots r #t)
  (when root-made-hook (perform #:owner #f root-made-hook r))
  r)

;; For a host whose window closed. An element of r's may go into another root afterwards.
(define (root-close! r)
  (hash-remove! roots r)
  (for ([el (in-list (cons (root-element r) (map overlay-element (root-overlays r))))]) (set-element-host! el #f))
  (end-drag! r #f)
  (for ([el (in-list (root-surfaced r))]) (leave-surface! r el))
  (set-root-overlays! r '())
  (when (pair? (root-backdrops r)) (set-root-backdrops! r '()) ((cdr (root-backdrop-host r)) '()))
  (set-root-wakes! r (hasheq))
  (set-root-moving! r (hasheq))
  (settle! r)
  (let ([w (root-watcher r)]) (when w (set-root-watcher! r #f) (perform #:owner #f (window-watcher-on-close w)))))

;; Lets go of what has left the tree, once a frame's layout is done: an element taken out and put back
;; before then (a pane that moves) keeps the focus. One that lost it hears 'blur. This is also where a
;; focus given ahead of its element (root-focus!) is settled: the element is there by now, or it is let go.
(define (let-go-of-gone! r)
  (set-root-scrolling! r (filter (lambda (a) (still-in r a)) (root-scrolling r)))
  (set-root-focus-awaited?! r #f)
  (let-go-of! r (lambda (el) (and el (not (still-in r el))))))
;; The same of those that gone? says are r's no more
(define (let-go-of! r gone?)
  (release-captures! r gone?)
  (let ([d (root-dragging r)])
    (when d
      (cond [(gone? (dragging-source d)) (end-drag! r #f)]
            [(gone? (dragging-target d)) (aim! r d #f #f)])))
  (when (gone? (root-hover r)) (hover-at! r (root-pointer r)))      ; what is there now
  (when (gone? (root-focus r)) (root-focus! r #f)))

;; ---- an element moved, with all in it (move-child!, rally #1015) -----------------------------------------------------
;;
;; el is in r's tree now and showed before: in r, in another container, or in the root whose host is `from`. It is the element
;; it was, so what r keeps of it by its container is brought in line here, and what another root kept of it comes over.
(define (note-moved! r el from)
  ;; its way to its place (effects.rkt) was reckoned in the container it left: it is at its place in the new one at once,
  ;; and what else is on its way, an opacity or a shadow, goes on
  (let ([kept (element-datum el 'effect #f)])
    (when kept (hash-set! (element-data el) 'effect (cons (element-parent el) (track-without (cdr kept) 'place)))))
  (if (eq? from (root-host r))
      (keep-lists! el)
      (hand-over! ((tree-host-root from)) r el)))
;; old lets go of el and of what is in it, at once and not in its next frame: by then the new root may have given them the
;; pointer or the focus, which old would take away. A press ends, the focus is no one's, a drag from there ends, and what
;; opened for something in it closes. What waits for its time goes on in the new root: a wake, an animation, what is asked in
;; each frame. Shadows and filters are noted anew there, as the styles are.
(define (hand-over! old new el)
  (define (moved? e) (and e (within? e el)))
  (let-go-of! old moved?)
  (let ([p (root-tip-pending old)]) (when (and p (moved? (tip-wait-owner p))) (set-root-tip-pending! old #f)))
  (let ([said (root-explained old)]) (when (and said (moved? (car said))) (close-explained! old)))
  (when (moved? (root-off-pressed old)) (set-root-off-pressed! old #f))
  (for ([o (in-list (root-overlays old))] #:when (and ((of-kind? 'menu 'suggestions 'tooltip) o) (moved? (overlay-from o))))
    (dismiss! old o))
  ;; what was marked to be compared with what it drew: its place in old is painted as it is now
  (define-values (differing staying) (partition (lambda (m) (moved? (car m))) (root-differing old)))
  (set-root-differing! old staying)
  (for ([m (in-list differing)]) (add-damage! old (cdr m)))
  (drop-effects! old)
  (for ([e+wake (in-list (entries-within (root-wakes old) el))])
    (set-root-wakes! old (hash-remove (root-wakes old) (car e+wake)))
    (set-root-wakes! new (hash-set (root-wakes new) (car e+wake) (cdr e+wake))))
  (for ([e+kinds (in-list (entries-within (root-moving old) el))])
    (set-root-moving! old (hash-remove (root-moving old) (car e+kinds)))
    (set-root-moving! new (hash-set (root-moving new) (car e+kinds) (cdr e+kinds))))
  (for* ([table (in-list (list root-sights root-stale-hints))] [e+v (in-list (entries-within (table old) el))])
    (hash-remove! (table old) (car e+v))
    (hash-set! (table new) (car e+v) (cdr e+v)))
  ((root-request old))
  ((root-request new)))
