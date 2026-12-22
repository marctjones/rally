#lang racket/base
;; Where a text view shows a position, and what an application draws over the text (rally #351), on the headless host.
(require rackunit racket/string "../geom.rkt" "../gfx.rkt" "../text-lib.rkt" "../text-decoration.rkt"
         "../elements/text-view.rkt" "../root.rkt" "../host/headless.rkt" "../theme/default.rkt")

(define (show el #:width [w 400] #:height [h 200])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define lines (string-join (for/list ([i 200]) (format "line ~a" i)) "\n"))
(define (where el pos) (text-view-position-rect el pos))

(test-case "a position has a rectangle only while the view is laid out and its row is in view"
  (define el (text-view (text-document lines)))
  (check-false (where el 0) "not laid out yet")
  (define hl (show el))
  (define far (rope-line->offset (editor-state-text (text-view-document el)) 150))
  (define first-one (where el 0))
  (check-true (rect? first-one))
  (check-equal? (rect-w first-one) 1)
  (check-true (and (<= 0 (rect-y first-one)) (< (rect-bottom first-one) 200)))
  (check-false (where el far))
  (check-false (where el (+ 1 (string-length lines))) "past the end")
  (text-view-scroll-to! el far) (headless-frame! hl)
  (check-true (rect? (where el far)))
  (check-false (where el 0)))

(test-case "rectangles go rightwards along a row and downwards from line to line"
  (define el (text-view (text-document "one two\nthree")))
  (show el)
  (check-true (< (rect-x (where el 0)) (rect-x (where el 4))))
  (check-equal? (rect-y (where el 0)) (rect-y (where el 4)))
  (check-true (< (rect-y (where el 0)) (rect-y (where el 8))))
  (check-equal? (rect-x (where el 0)) (rect-x (where el 8))))

(test-case "the point of a position's rectangle is that position"
  (define el (text-view (text-document "one two\nthree four")))
  (show el)
  (check-false (text-view-position-at (text-view (text-document "x")) 5 5) "not laid out yet")
  (for ([p (in-list '(0 3 7 8 12 18))])
    (define r (where el p))
    (check-equal? (text-view-position-at el (rect-x r) (+ (rect-y r) (/ (rect-h r) 2))) p))
  (check-equal? (text-view-position-at el 300 190) 18 "below the text: the end of the last row"))

(test-case "a position inside a fold has no rectangle, and its ends have"
  (define el (text-view (text-document "one two three four five") #:decorations (decoration-set (list (hide-range 4 14)))))
  (show el)
  (check-false (where el 8))
  (check-true (rect? (where el 4)))
  (check-true (rect? (where el 14)))
  (check-equal? (rect-x (where el 4)) (rect-x (where el 14)) "what is hidden takes no room"))

(test-case "text that reads from right to left goes leftwards"
  (define el (text-view (text-document "שלום עולם")))
  (show el)
  (check-true (> (rect-x (where el 0)) (rect-x (where el 4)))))

(test-case "a range has a rectangle for each row that shows some of it"
  (define el (text-view (text-document lines)))
  (define hl (show el))
  (define one (text-view-range-rects el 0 4))
  (check-equal? (length one) 1)
  (check-equal? (rect-x (car one)) (rect-x (where el 0)))
  (check-true (> (rect-w (car one)) 0))
  (check-equal? (length (text-view-range-rects el 0 10)) 2 "two lines")
  (check-equal? (text-view-range-rects el 3 3) '())
  (define far (rope-line->offset (editor-state-text (text-view-document el)) 150))
  (check-equal? (text-view-range-rects el far (+ far 4)) '() "out of view"))

(test-case "while an input method composes, positions are still the document's"
  (define el (text-view (text-document "abc")))
  (define hl (show el))
  (text-view-select! el 1 1) (headless-frame! hl)
  (define before (where el 2)) (define start (where el 1))
  (root-text-input! (headless-root hl) 'compose "XY" #:start 2 #:length 0) (headless-frame! hl)
  (define during (where el 2))
  (check-true (> (rect-x during) (rect-x before)) "what is composed pushes the rest along")
  (check-equal? (where el 1) start "the place before it stays")
  (check-equal? (text-view-position-at el (rect-x during) (+ (rect-y during) 2)) 2))

(test-case "the overlay is drawn with the text: again after a scroll and after an edit, and asks the same questions"
  (define calls 0) (define seen #f)
  (define el (text-view (text-document lines)
                        #:overlay (lambda (g ask)
                                    (set! calls (add1 calls))
                                    (set! seen (list (ask 0) (ask 0 4)))
                                    (define r (ask 0))
                                    (when r (fill-rect! g "red" (rect-x r) (rect-y r) 20 2)))))
  (define hl (show el))
  (check-true (> calls 0))
  (check-equal? seen (list (where el 0) (text-view-range-rects el 0 4)))
  (define n calls)
  (root-pointer! (headless-root hl) 'wheel 20 20 #:dy 10) (headless-frame! hl)
  (check-true (> calls n) "scrolled")
  (define m calls)
  (headless-key! hl #\x) (headless-frame! hl)
  (check-true (> calls m) "typed")
  (define k calls)
  (headless-frame! hl)
  (check-equal? calls k "a frame in which nothing changed draws nothing"))
