#lang racket/base
;; What a reader reaches of what is scrolled away (rally #985 and docs/DESIGN.md §7): a page and a place, a node's scroll-into-view, and
;; the rows of a view that makes none of those out of sight. Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/grid-source.rkt"
         "../rally/private/runtime/accessibility-bridge.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/list-view.rkt"
         "../rally/private/elements/grid-view.rkt" "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/text-view.rkt"
         "../rally/private/elements/diagram.rkt" "../rally/private/mechanisms/diagram-source.rkt" "../rally/private/runtime/root-text.rkt"
         "../rally/private/theme/default.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless))

;; A session on a window that shows el. (all) are its nodes now; (do! n action arg) asks as a bridge does, and then a frame passes.
(struct shown (hl session))
(define (show el #:width [w 300] #:height [h 200])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (headless-frame! hl)
  (shown hl (attach-accessibility! (headless-root hl) void)))
(define (all s)
  (let walk ([ns (list (window-node (headless-root (shown-hl s))))])
    (append* (for/list ([n (in-list ns)]) (cons n (walk (accessibility-node-children n)))))))
(define (named s name) (findf (lambda (n) (equal? (accessibility-node-name n) name)) (all s)))
(define (of-role s role) (findf (lambda (n) (eq? (accessibility-node-role n) role)) (all s)))
(define (do! s n action [arg #f])
  (check-true (accessibility-action! (shown-session s) (accessibility-node-id n) action arg) (format "~a of ~a" action (accessibility-node-name n)))
  (headless-frame! (shown-hl s)) (headless-frame! (shown-hl s)))
(define (extra n key) (let ([p (assq key (accessibility-node-extras n))]) (and p (cdr p))))
(define (offers? n action) (and (memq action (accessibility-node-action-names n)) #t))
(define (inside? n el) (let ([b (accessibility-node-bounds n)] [v (element-absolute-bounds el)])
                         (and (>= (rect-y b) (rect-y v)) (<= (rect-bottom b) (+ (rect-bottom v) 1/2)) (>= (rect-x b) (rect-x v)) (< (rect-x b) (rect-right v)))))
(define (numbered n [word "Row"]) (for/vector ([i n]) (format "~a ~a" word i)))

(test-case "a list: the rows beside those in view have nodes, and bring themselves into view"
  (define l (list-view #:source (list-source (numbered 5000)) #:grow 1))
  (define s (show l))
  (define fits (list-view-visible-rows l))
  (define next (named s (format "Row ~a" (add1 fits))))
  (check-true (accessibility-node-out-of-view? next))
  (check-true (rect-empty? (accessibility-node-bounds next)) "at the edge, where no point is in it")
  (check-false (named s "Row 60") "and no more than a page of them")
  (do! s next 'scroll-into-view)
  (check-true (inside? (named s (format "Row ~a" (add1 fits))) l))
  (check-false (accessibility-node-out-of-view? (named s (format "Row ~a" (add1 fits)))))
  (check-not-false (named s (format "Row ~a" (+ fits 2))) "and the row after it has a node")
  ;; what the window shows, in words, is only what is in view
  (check-false (regexp-match? (format "Row ~a\n" (+ fits 5)) (root-text-string (root->text (headless-root (shown-hl s)))))))

(test-case "a list: from the first row to the hundredth, one after the other"
  (define l (list-view #:source (list-source (numbered 5000)) #:grow 1))
  (define s (show l))
  (for ([i (in-range 1 101)])
    (define n (named s (format "Row ~a" i)))
    (check-not-false n (format "row ~a has a node" i))
    (do! s n 'scroll-into-view)
    (check-true (inside? (named s (format "Row ~a" i)) l) (format "row ~a" i)))
  (for ([i (in-range 99 0 -1)]) (do! s (named s (format "Row ~a" i)) 'scroll-into-view))
  (check-true (inside? (named s "Row 1") l) "and back"))

(test-case "a list: any row by its index, a page, and a place"
  (define l (list-view #:source (list-source (numbered 5000)) #:grow 1))
  (define s (show l))
  (do! s (of-role s 'list) 'realize-row 4000)
  (check-true (inside? (named s "Row 4000") l))
  (do! s (of-role s 'list) 'realize-row 9999)
  (check-true (inside? (named s "Row 4000") l) "there is no such row")
  (define most (extra (of-role s 'list) 'scroll-y-max))
  (do! s (of-role s 'list) 'set-scroll-offset (cons 0 most))
  (check-true (inside? (named s "Row 4999") l))
  (check-equal? (extra (of-role s 'list) 'scroll-y) most)
  (do! s (of-role s 'list) 'set-scroll-offset (cons 0 0))
  (check-equal? (list-view-top l) 0)
  (do! s (of-role s 'list) 'scroll-down)
  (check-true (<= (- (list-view-visible-rows l) 2) (list-view-top l) (list-view-visible-rows l)) "a page")
  (do! s (of-role s 'list) 'scroll-up)
  (check-equal? (list-view-top l) 0)
  (check-false (offers? (of-role s 'list) 'scroll-left)))

(test-case "a list with room for all offers no scrolling, and a menu's rows none"
  (define s (show (list-view #:source (list-source (numbered 3)) #:grow 1)))
  (check-false (offers? (of-role s 'list) 'scroll-down))
  (check-false (extra (of-role s 'list) 'scroll-y)))

(test-case "a scroll area: pages, a place, and what is in it"
  (define buttons (for/list ([i 40]) (button (format "B~a" i))))
  (define area (scroll-area #:scroll 'both (column #:min-width 900 (apply column buttons))))
  (define s (show area))
  (define (at) (cons (scroll-area-offset-x area) (scroll-area-offset area)))
  (define node (lambda () (of-role s 'scroll-area)))
  (check-= (extra (node) 'scroll-y) 0 0)
  (do! s (node) 'scroll-down) (check-true (> (cdr (at)) 0))
  (check-= (extra (node) 'scroll-y) (cdr (at)) 0)
  (do! s (node) 'scroll-right) (check-true (> (car (at)) 0))
  (do! s (node) 'scroll-up) (do! s (node) 'scroll-left)
  (check-equal? (at) '(0 . 0))
  (do! s (node) 'set-scroll-offset '(20 . 100)) (check-equal? (at) '(20 . 100))
  (do! s (node) 'set-scroll-offset '(0 . 0))
  (do! s (named s "B39") 'scroll-into-view)
  (check-true (inside? (named s "B39") area))
  ;; the bar says how far in percent, and takes it
  (do! s (findf (lambda (n) (memq 'vertical (accessibility-node-states n))) (all s)) 'set-value 0)
  (check-= (cdr (at)) 0 0))

(test-case "a list in a scroll area: both scroll"
  (define l (list-view #:source (list-source (numbered 500)) #:height 120))
  (define area (scroll-area (column (column #:height 400) l (column #:height 400))))
  (define s (show area))
  (do! s (named s "Row 7") 'scroll-into-view)
  (check-true (inside? (named s "Row 7") l))
  (check-true (inside? (named s "Row 7") area)))

(test-case "what is off can be brought into view as well"
  (define area (scroll-area (column (column #:height 400) (button "Later" #:enabled? #f))))
  (define s (show area))
  (check-equal? (accessibility-node-action-names (named s "Later")) '(scroll-into-view))
  (do! s (named s "Later") 'scroll-into-view)
  (check-true (inside? (named s "Later") area)))
(test-case "what is in nothing that scrolls does not offer it"
  (check-false (offers? (named (show (column (button "Here"))) "Here") 'scroll-into-view)))

(test-case "a grid: rows beside those in view, a cell out of view, and pages both ways"
  (define g (grid-view #:grow 1 #:source (vector-grid-source (for/list ([r 500]) (for/list ([c 20]) (format "~a/~a" r c)))) #:frozen-rows 1))
  (define s (show g))
  (define (grid) (of-role s 'grid))
  (define fits (grid-view-visible-rows g))
  (define below (named s (format "~a/1" (+ fits 3))))
  (check-true (accessibility-node-out-of-view? below))
  (do! s below 'scroll-into-view)
  (check-true (inside? (named s (format "~a/1" (+ fits 3))) g))
  (do! s (grid) 'realize-row 400)
  (check-true (inside? (named s "400/0") g))
  (do! s (grid) 'scroll-right)
  (check-true (> (extra (grid) 'scroll-x) 0))
  (do! s (grid) 'set-scroll-offset '(0 . 0))
  (check-equal? (list (grid-view-top g) (extra (grid) 'scroll-x)) '(1 0))
  (do! s (grid) 'scroll-down)
  (check-true (> (grid-view-top g) 3)))

(test-case "a text"
  (define tv (text-view #:document (text-document (apply string-append (for/list ([i 300]) (format "Line ~a\n" i)))) #:grow 1))
  (define s (show tv))
  (define (node) (of-role s 'text-input))
  (check-= (extra (node) 'scroll-y) 0 0)
  (do! s (node) 'scroll-down)
  (define page (extra (node) 'scroll-y))
  (check-true (< 100 page 200))
  (do! s (node) 'set-scroll-offset (cons 0 (extra (node) 'scroll-y-max)))
  (check-equal? (extra (node) 'scroll-y) (extra (node) 'scroll-y-max))
  (do! s (node) 'scroll-up)
  (check-true (< (extra (node) 'scroll-y) (extra (node) 'scroll-y-max))))

(test-case "a diagram"
  (define d (diagram #:grow 1 #:source (diagram-source (range 60) (lambda (i) (if (< i 59) (list (add1 i)) '())))))
  (define s (show d))
  (define (node) (of-role s 'list))
  (check-true (offers? (node) 'scroll-down))
  (define before (extra (node) 'scroll-y))
  (do! s (node) 'scroll-down)
  (check-true (> (extra (node) 'scroll-y) before))
  (define beyond (findf accessibility-node-out-of-view? (all s)))
  (do! s beyond 'scroll-into-view)
  (check-true (inside? (named s (accessibility-node-name beyond)) d)))
