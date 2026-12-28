#lang racket/base
;; Springy scrolling (layer 4; rally #384): what fingers scroll gives way past its end, less the further it goes, and
;; springs back when they let go. What they started and what reaches the end by itself runs a little past it, and back.
;;
;;   (overscroll-wheel! el key by view e scroll! #:springy? s)
;;       el was asked by the wheel's event e to scroll by pixels along one axis, on which it shows `view` pixels.
;;       (scroll! by) scrolls and gives how much of that was past the end; it is asked for what is left of `by` once
;;       what was pulled out is back. key names the axis in the element's data. s: whether more may be pulled out
;;   (overscroll-shown! el key view)   for el's layout: how far past its end it shows now, over 0 past the far one. While it
;;                                  springs back the element is laid out again in each frame
;;   (overscroll-on? el)            whether el's theme has it: the axis 'springy-scrolling?, and no 'reduced-motion?
;;
;; Only a device that tells the phase of a scroll (input.rkt) pulls anything out. A notched wheel stops at the end.
(require "../base/contract.rkt" racket/math "../tree/element.rkt" "../drawing/theme.rkt" "../mechanisms/input.rkt" "../runtime/element-services.rkt")
(provide
 (contract-out
  [overscroll-wheel! (-> element? symbol? real? (>=/c 0) wheel-event? (-> real? real?) #:springy? any/c void?)]
  [overscroll-shown! (-> element? symbol? (>=/c 0) real?)]
  [overscroll-on? (-> element? boolean?)]))

(define (overscroll-on? el)
  (define t (element-theme el))
  (and (theme-axis t 'springy-scrolling?) (not (theme-axis t 'reduced-motion?))))

;; far: how far the fingers have pulled. back: the way back, or #f. spent?: what the scroll had of its own has gone into a
;; way back, so what still comes of it that way is dropped. time: the last event's.
(struct pull (far back spent? time) #:transparent)
;; From x0 at a speed of v0 pixels a ms, begun in the frame at start, #f before the first; x: where the last frame had it.
(struct back (x0 v0 start x) #:transparent)
(define at-rest (pull 0 #f #f #f))
(define (state el key) (element-datum el key at-rest))

(define (overscroll-wheel! el key by view e scroll! #:springy? springy?)
  (define was (state el key))
  (define phase (wheel-event-phase e))
  (define fingers? (and (memq phase '(began changed ended)) #t))
  ;; fingers that come down while it springs back take hold of it where it is
  (define far
    (cond [(not fingers?) 0]
          [(pull-back was) => (lambda (b) (reach (back-x b) view))]
          [else (pull-far was)]))
  (define-values (far* left) (undo far by))
  (define past (scroll! left))
  (define time (event-time e))
  (define now
    (cond
      [fingers?
       (define out (if springy? (+ far* past) far*))
       (define x (give out view))
       (cond [(and (eq? phase 'ended) (not (zero? out))) (pull 0 (back x 0 #f x) #t time)]
             [else (pull out #f #f time)])]
      [(and springy? (eq? phase 'momentum) (not (zero? past)) (not (pull-back was)) (not (pull-spent? was)))
       (pull 0 (back 0 (speed by (pull-time was) time) #f 0) #t time)]
      [else (struct-copy pull was [time time] [spent? (and (pull-spent? was) (not (and (zero? past) (not (zero? by)))))])]))
  (hash-set! (element-data el) key now)
  (unless (and (= (pull-far was) (pull-far now)) (eq? (pull-back was) (pull-back now)))
    (invalidate! el '(measure paint))))

;; What a move by `by` leaves of a pull, and of the move once the pull is undone.
(define (undo far by)
  (define sum (+ far by))
  (cond [(>= (* far by) 0) (values far by)]
        [(>= (* far sum) 0) (values sum 0)]
        [else (values 0 sum)]))

(define (overscroll-shown! el key view)
  (define p (state el key))
  (define b (pull-back p))
  (define now (and b (element-frame-time el)))
  (define (over!) (hash-set! (element-data el) key (struct-copy pull p [back #f])) 0)
  (cond
    [(not b) (give (pull-far p) view)]
    [(not (element-may-move? el)) (over!)]
    [(not now) (back-x b)]
    [else
     (define start (or (back-start b) now))
     (define ms (max 0 (- now start)))
     (define x (back-at b ms))
     (cond
       [(and (> ms settled-after) (< (abs x) 1/2)) (over!)]
       [else
        (hash-set! (element-data el) key (struct-copy pull p [back (struct-copy back b [start start] [x x])]))
        (element-animate! el '(measure paint))
        x])]))

;; ---- how it gives, and how it comes back ------------------------------------------------------------

(define give-way 0.55)       ; how much of the first pixel pulled shows
;; How far a view shows past its end when it is pulled that far: never all of the view, however far; and back.
(define (give far view)
  (if (or (zero? far) (zero? view)) 0 (* (sgn far) view (- 1 (/ 1 (add1 (/ (* give-way (abs far)) view)))))))
(define (reach x view)
  (define part (if (zero? view) 0 (min 0.99 (/ (abs x) view))))
  (* (sgn x) (/ view give-way) (- (/ 1 (- 1 part)) 1)))

;; A weight on a spring that does not swing past its rest.
(define stiffness 0.012)     ; to a ms: it is back after about half a second
(define settled-after 100)   ; ms: before that, near 0 may be the way out
(define (back-at b ms)
  (define x0 (back-x0 b))
  (* (exp (- (* stiffness ms))) (+ x0 (* ms (+ (back-v0 b) (* stiffness x0))))))
(define most-speed 4)
;; Events come in bunches, so the time between two is held to what a trackpad's is.
(define (speed by before now)
  (define ms (if before (max 8 (min 50 (- now before))) 16))
  (max (- most-speed) (min most-speed (/ by ms))))

(module+ test
  (require rackunit)
  (define (undone far by) (call-with-values (lambda () (undo far by)) list))
  (check-equal? (undone 0 5) '(0 5))
  (check-equal? (undone 10 5) '(10 5) "further out")
  (check-equal? (undone 10 -4) '(6 0) "part of the way back")
  (check-equal? (undone 10 -14) '(0 -4) "back, and on")
  (check-equal? (undone -10 14) '(0 4))
  (check-equal? (give 0 100) 0)
  (check-true (< 0 (give 50 100) 50) "it gives less than it is pulled")
  (check-true (< (give 1e6 100) 100))
  (check-= (reach (give -80 100) 100) -80 1e-6)
  (check-= (back-at (back 30 0 #f 30) 0) 30 1e-9)
  (check-true (< 0 (back-at (back 30 0 #f 30) 400) 2))
  (check-true (> (back-at (back 0 2 #f 0) 80) 20) "a flick goes past the end first"))
