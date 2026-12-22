#lang racket/base
;; A label that wraps, and the rows, grids and scroll areas that give it less than its natural width
;; (rally #217).
(require rackunit racket/list "../geom.rkt" "../element.rkt" "../layout.rkt" "../elements/text.rkt"
         "../elements/text-field.rkt" "../elements/scroll-area.rkt" "../theme/default.rkt" "../host/headless.rkt" "../root.rkt")

(define long "A paragraph in a dialog has to go onto several lines when the window is narrow.")
(define (shown tree w) (make-headless tree #:width w #:height 400 #:theme light-theme))
(define (width el) (rect-w (element-bounds el)))
(define (height el) (rect-h (element-bounds el)))
(define one-line (let ([t (text "Xg")]) (make-headless (column t) #:width 100 #:height 100 #:theme light-theme) (rect-h (element-bounds t))))

(test-case "a label that does not wrap stays one line; one that does takes the height its width needs"
  (define plain (text long)) (define wraps (text long #:wrap? #t))
  (void (shown (column plain wraps) 200))
  (check-equal? (height plain) one-line)
  (check-true (> (height wraps) (* 2 one-line)))
  (check-equal? (width wraps) 200))

(test-case "it follows the width: wider takes fewer lines, and wide enough takes one"
  (define wraps (text long #:wrap? #t))
  (define hl (shown (column wraps) 200))
  (define narrow (height wraps))
  (headless-resize! hl 400 400) (headless-frame! hl)
  (check-true (< (height wraps) narrow))
  (headless-resize! hl 2000 400) (headless-frame! hl)
  (check-equal? (height wraps) one-line))

(test-case "its line breaks are kept at any width"
  (define t (text "one\ntwo\n\nfour" #:wrap? #t))
  (void (shown (column t) 300))
  (check-true (> (height t) (* 3 one-line))))

(test-case "a change of text is a change of height"
  (define t (text "short" #:wrap? #t))
  (define below (text "below"))
  (define hl (shown (column t below) 200))
  (define before (rect-y (element-bounds below)))
  (set-property! t 'text long) (headless-frame! hl)
  (check-true (> (rect-y (element-bounds below)) before)))

(test-case "a row gives it what the others leave"
  (define name (text "Name:")) (define t (text long #:wrap? #t)) (define end (text "end"))
  (void (shown (row #:gap 8 name t end) 240))
  (check-true (< (width t) 240))
  (check-true (> (height t) one-line))
  (check-true (<= (+ (rect-x (element-bounds end)) (width end)) 240) "nothing runs off the edge")
  (check-equal? (width name) (size-w (intrinsic-size name)) "what cannot wrap keeps its width"))

(test-case "in a column inside a row, and in an auto column of a grid"
  (define a (text long #:wrap? #t))
  (define side (text "side"))
  (void (shown (row (column a) side) 240))
  (check-true (<= (+ (rect-x (element-bounds side)) (width side)) 240))
  (define b (text long #:wrap? #t)) (define field (text-field ""))
  (void (shown (grid #:columns (list auto (fr 1)) #:column-gap 8 b (begin (set-property! field 'grid-column 1) field)) 300))
  (check-true (> (height b) one-line))
  (check-true (>= (width field) (size-w (intrinsic-size field))) "the share keeps what its field needs")
  (check-true (<= (+ (rect-x (element-bounds field)) (width field)) 300)))

(test-case "no narrower than its longest word; only what wraps has a minimum"
  (define t (text "an extraordinarily long word" #:wrap? #t))
  (check-true (< (min-content-width t) (size-w (intrinsic-size t))))
  (check-true (>= (min-content-width t) (size-w (intrinsic-size (text "extraordinarily")))))
  (check-false (min-content-width (text long)))
  (check-false (min-content-width (row (text long) (text-field ""))))
  (check-equal? (min-content-width (column t)) (min-content-width t)))

(test-case "a scroll area that goes both ways wraps at its own width"
  (define t (text long #:wrap? #t))
  (void (shown (column (scroll-area #:grow 1 #:scroll 'both t)) 240))
  (check-true (> (height t) one-line))
  (check-true (<= (width t) 240)))
