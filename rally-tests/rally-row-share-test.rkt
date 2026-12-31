#lang racket/base
;; How a row shares what is left among the children that grow: by weight, and none under its longest word.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list "../rally/main.rkt" (except-in "../rally/element.rkt" text-run) (except-in "../rally/test.rkt" text-run) (only-in "../rally/private/mechanisms/layout.rkt" overflowing-elements))

;; A leaf that is `wide` at its natural width and says that it can be `least` wide
(define-element block
  #:properties (properties [wide 0 measure] [least #f measure])
  #:intrinsic (lambda (el) (size (property el 'wide) 20))
  #:min-content (lambda (el) (property el 'least))
  #:layout (lambda (el c) (size (max (constraints-min-w c) (min (property el 'wide) (constraints-max-w c))) 20)))
(define (b wide least grow) (block #:wide wide #:least least #:grow grow))
(define (widths el) (map (lambda (k) (rect-w (element-bounds k))) (element-children el)))
(define (laid make width . kids) (define r (apply make kids)) (headless-frame! (make-headless r #:width width #:height 200)) r)
(define (overflows? el) (and (assq el (overflowing-elements)) #t))

(test-case "a growing child keeps its longest word beside a rigid one, and the row is known to overflow"
  (define r (laid row 200 (b 150 #f 0) (b 300 80 1)))
  (check-equal? (widths r) '(150 80))
  (check-true (overflows? r)))
(test-case "a real text that wraps"
  (define t (text "An uncharacteristically long word" #:wrap? #t #:grow 1))
  (define alone (text "uncharacteristically"))
  (headless-frame! (make-headless (column #:align 'start alone)))
  (laid row 200 (b 150 #f 0) t)
  (check-true (>= (rect-w (element-bounds t)) (rect-w (element-bounds alone)))))
(test-case "one under its least has that, and the others share the rest again"
  (check-equal? (widths (laid row 200 (b 300 80 1) (b 300 90 3))) '(80 120))
  (check-equal? (widths (laid row 100 (b 300 80 1) (b 300 90 3))) '(80 90) "both, though they do not fit")
  ;; settling one makes the next one's share too small
  (check-equal? (widths (laid row 300 (b 300 100 1) (b 300 95 1) (b 300 10 2))) '(100 95 105)))
(test-case "where every share is wide enough they are the shares, and what says nothing of its least is cut as before"
  (check-equal? (widths (laid row 400 (b 100 #f 0) (b 300 60 1) (b 300 60 2))) '(100 100 200))
  (check-equal? (widths (laid row 200 (b 150 #f 0) (b 300 #f 1))) '(150 50)))
(test-case "a wrap-row's line"
  (check-equal? (widths (laid wrap-row 100 (b 300 120 1) (b 60 #f 1))) '(120 100))
  (check-equal? (widths (laid wrap-row 100 (b 300 40 1) (b 60 #f 0))) '(100 60)))
(test-case "a panel that grows is held by its words, and not by the natural width of what scrolls or grows in it"
  (define words (text "Uncharacteristically long" #:wrap? #t))
  (define (panel . more) (apply column #:grow 1 words more))
  (define alone (panel))
  (laid row 100 (b 60 #f 0) alone)
  (define wide (rect-w (element-bounds alone)))
  (check-true (> wide 60))
  (for ([more (list (scroll-area (b 900 #f 0) #:scroll 'both) (list-view #:source (list-source '("a label that is long, and longer than any word of it"))) (row (b 900 #f 1)))])
    (define p (column #:grow 1 (text "Uncharacteristically long" #:wrap? #t) more))
    (check-equal? (second (widths (laid row 100 (b 60 #f 0) p))) wide)))
