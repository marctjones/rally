#lang racket/base
;; What the root knows of a pointer that is down, and how a finger's scroll runs on (layer 2; rally #383). The root
;; (root.rkt, "Fingers") says what is done with it.
;;
;;   contact   one pointer that is down: its id, what it was pressed on (#f once that is gone) and the event of its press
;;       kind: 'press, what was pressed knows of it; for a finger also 'waiting, it may still be a tap, a scroll or a long
;;       press; 'stopping, it stopped a scroll that ran on, so it is no tap; 'panning; 'spent, nothing more comes of it
;;       drag-from: (cons x y) while the press may become a drag, or #f
;;   pan       a finger that scrolls panner along axes, a list of 'x and 'y; id #f: it runs on, at vx, vy pixels a ms
;;       places: (list time x y) of the last moves, newest first
;;   (pan-speed places now)    -> vx vy, over the last moments before now
;;   (run-on v ms)             -> how far it goes in ms at a speed of v at their start, and the speed after them
(require racket/contract/base racket/list)
(provide (struct-out contact) (struct-out pan)
         slop long-press moving-speed
         (contract-out [pan-speed (-> (listof (list/c real? real? real?)) real? (values real? real?))]
                       [run-on (-> real? real? (values real? real?))]))
(struct contact (id [element #:mutable] event [kind #:mutable] [drag-from #:mutable]))
(struct pan (id panner axes places vx vy time))

(define slop 10)            ; pixels: a finger that has moved less has not moved
(define long-press 500)     ; ms
(define moving-speed 0.05)  ; pixels a ms: slower than this, nothing runs on

(define (pan-speed places now)
  (define late (takef places (lambda (p) (< (- now (first p)) 100))))
  (cond
    [(or (null? late) (null? (cdr late))) (values 0 0)]
    [else
     (define a (last late)) (define b (first late))
     (define ms (max 8 (- (first b) (first a))))
     (values (/ (- (second b) (second a)) ms) (/ (- (third b) (third a)) ms))]))

;; It slows as in GTK's scrolled window: the speed falls by a factor of e in a quarter of a second.
(define friction 0.004)
(define (run-on v ms)
  (define left (exp (- (* friction ms))))
  (values (/ (* v (- 1 left)) friction) (* v left)))

(module+ test
  (require rackunit)
  (define (speed places now) (call-with-values (lambda () (pan-speed places now)) list))
  (check-equal? (speed '((120 0 40) (100 0 60) (10 0 500)) 121) '(0 -1) "only the last moments count")
  (check-equal? (speed '((120 0 40) (100 0 60)) 400) '(0 0) "held still before it was lifted")
  (define-values (far v) (run-on 1 10000))
  (check-= far 250 1) (check-= v 0 1e-6))
