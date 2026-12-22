#lang racket/base
;; The scroll area's bar (rally #176): its thumb is dragged, and a press beside the thumb goes a view at a time
;; and goes on while it is held. The behaviour is private/scroll-bar.rkt's, which the text view shares
;; (tests/rally-text-view-test.rkt drives it there). Headless.
(require rackunit racket/list
         "../geom.rkt" "../element.rkt" "../layout.rkt" "../root.rkt" "../controls/simple.rkt" "../elements/scroll-area.rkt"
         "../private/display-list.rkt" "../theme/default.rkt" "../host/headless.rkt")

;; A view 200 high over 100 buttons, with the pointer's calls.
(define (setup [n 100])
  (define clicked '())
  (define kids (for/list ([i n]) (button (format "Button ~a" i) #:action (lambda () (set! clicked (cons i clicked))))))
  (define area (scroll-area #:grow 1 (apply column #:gap 2 kids)))
  (define hl (make-headless (column area) #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (values hl area (lambda () clicked)))
(define (pointer! hl type x y) (root-pointer! (headless-root hl) type x y) (headless-frame! hl))
(define (content-height area) (size-h (element-size (car (element-children area)))))
(define (end area) (- (content-height area) 200))
;; the thumb as drawn: its top and bottom
(define (thumb area)
  (define op (for/first ([op (in-list (element-display-list area))] #:when (eq? (car op) 'fill-rounded-rect)) op))
  (and op (cons (list-ref op 3) (+ (list-ref op 3) (list-ref op 5)))))

(test-case "dragging the thumb scrolls, a little for a little, to the end and back, and lets go"
  (define-values (hl area clicked) (setup))
  (check-equal? (scroll-area-offset area) 0)
  (pointer! hl 'pointer-down 295 6)
  (define offsets
    (for/list ([y (in-range 6 240 6)])
      (pointer! hl 'pointer-move 295 y)
      (scroll-area-offset area)))
  (check-equal? offsets (sort offsets <))
  (check-true (> (length (remove-duplicates offsets)) 20) "each step of the pointer moves the content")
  (check-= (last offsets) (end area) 0 "past the bottom is the end")
  (check-true (<= (cdr (thumb area)) 200))
  (check-true (>= (cdr (thumb area)) 196) "the thumb is at the bottom")
  ;; half way: the thumb's middle follows the pointer, and the content is about half way
  (pointer! hl 'pointer-move 295 100)
  (check-= (scroll-area-offset area) (/ (end area) 2) (* 0.06 (end area)))
  (pointer! hl 'pointer-move 295 -50)
  (check-equal? (scroll-area-offset area) 0 "past the top is the start")
  (pointer! hl 'pointer-up 295 -50)
  (pointer! hl 'pointer-move 295 150)
  (check-equal? (scroll-area-offset area) 0 "let go, the pointer moves nothing")
  (check-equal? (clicked) '() "and no button was pressed"))

(test-case "the thumb is held where it was taken: a press in its middle and no move scrolls nothing"
  (define-values (hl area clicked) (setup))
  (scroll-area-scroll-to! area 500) (headless-frame! hl)
  (define t (thumb area))
  (define mid (/ (+ (car t) (cdr t)) 2))
  (pointer! hl 'pointer-down 295 mid)
  (pointer! hl 'pointer-move 295 mid)
  (check-= (scroll-area-offset area) 500 1)
  (pointer! hl 'pointer-move 295 (+ mid 10))
  (check-true (> (scroll-area-offset area) 500))
  (pointer! hl 'pointer-up 295 (+ mid 10))
  (check-false (root-next-deadline (headless-root hl))))

(test-case "a press beside the thumb goes a view, and on while it is held, until the thumb is there"
  (define-values (hl area clicked) (setup))
  (pointer! hl 'pointer-down 295 150)
  (define one (scroll-area-offset area))
  (check-true (< 100 one 200) "about a view, with a little kept in sight")
  (headless-tick! hl 100) (check-equal? (scroll-area-offset area) one "not yet")
  (headless-tick! hl 500) (check-true (> (scroll-area-offset area) one) "it repeats")
  (for ([i 100]) (headless-tick! hl (+ 600 (* i 60))))
  (define there (scroll-area-offset area))
  (check-false (root-next-deadline (headless-root hl)) "it stops when the thumb is under the pointer")
  (define t (thumb area))
  (check-true (<= (car t) 150 (cdr t)))
  (check-true (< there (end area)))
  (pointer! hl 'pointer-up 295 150)
  ;; above the thumb: one view back, and no more once it is let go
  (pointer! hl 'pointer-down 295 4) (pointer! hl 'pointer-up 295 4)
  (define back (scroll-area-offset area))
  (check-true (< back there))
  (headless-tick! hl 60000)
  (check-equal? (scroll-area-offset area) back "one view, when it is let go at once"))

(test-case "content that fits has no bar: a press at the edge is not the bar's"
  (define-values (hl area clicked) (setup 3))
  (check-false (thumb area))
  (pointer! hl 'pointer-down 295 100)
  (pointer! hl 'pointer-move 295 150)
  (pointer! hl 'pointer-up 295 150)
  (check-equal? (scroll-area-offset area) 0)
  (check-false (root-next-deadline (headless-root hl))))

(test-case "a press on the content is the content's, and the wheel still scrolls"
  (define-values (hl area clicked) (setup))
  (headless-click! hl 40 10)
  (check-equal? (clicked) '(0))
  (root-pointer! (headless-root hl) 'wheel 40 40 #:dy 3) (headless-frame! hl)
  (check-equal? (scroll-area-offset area) 48))
