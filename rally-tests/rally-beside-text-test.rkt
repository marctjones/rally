#lang racket/base
;; Pictures and boxes beside a text (text-flow/beside.rkt, text-floats.rkt; rally #537): where the rows go, that no row is in a box, and that after any edits the heights and the pages are
;; those of the text laid out afresh. In a view it is rally-floating-view-test.rkt's.
(require rackunit racket/list racket/string "random-text.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/base/geom.rkt" "../rally/private/mechanisms/text-flow.rkt"
         "../rally/private/mechanisms/flow-heights.rkt" "../rally/private/mechanisms/block-index.rkt" "../rally/private/mechanisms/page-layout.rkt" "../rally/private/mechanisms/page-foot.rkt" "../rally/private/mechanisms/placed-text.rkt"
         "../rally/private/mechanisms/text-floats.rkt" "../rally/private/tree/floating.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/drawing/picture.rkt" "../rally/private/drawing/gfx.rkt")

(define (never) #f)
(define dot (render-picture 10 10 (lambda (g) (fill-rect! g "red" 0 0 10 10))))
(define (box w h #:stands [stands 'beside] #:x [x 'right] #:y [y 0] #:apart [apart 0] #:y-from [y-from 'paragraph]) (floating (inline-image dot #:width w #:height h) #:stands stands #:x x #:y y #:apart apart #:y-from y-from))
(define anchor "\uFFFC")
;; A flow of d with what says gives for a name. room: a page's, or #f
(define (floated d says #:width [w 300] #:room [room #f] #:sources [sources '()])
  (define-values (t properties) (values (rich-text-rope d) (rich-text-properties d)))
  (flow-of d sources #:width w
           #:floats (make-floats (floats-in t properties (lambda (name) (hash-ref says name #f)) (lambda (v) (values 40 30)) (lambda (_at) (values w 0 w)))
                                 #:most room #:starts-page? (and room (page-starts t properties (vector-immutable (section 0 #f (page-setup))))) #:key room)))
;; A text with a name at each of its anchors, 0 for the first one
(define (anchored s) (for/fold ([d (doc s)]) ([m (regexp-match-positions* (regexp anchor) s)] [i (in-naturals)]) (put-property d (car m) (cdr m) 'floating i)))
(define text (string-join (for/list ([i 120]) (vector-ref words (modulo (* i i) 7))) " "))
(define row-high (flow-row-height (car (rows (flow-of (doc "x") '())))))

;; Where each line's letters are, on one surface, as (list row top bottom left right)
(define (lines-placed f)
  (define p (scroll-placement f 0 0 0 0 0 +inf.0))
  (for/list ([l (placement-lines p)])
    (define r (placed-line-line l))
    (list l (placed-line-top l) (+ (placed-line-top l) (placed-line-height l)) (+ (placed-line-x l) (flow-row-left r)) (+ (placed-line-x l) (flow-row-width r)))))
(define (boxes-placed f) (floats-standing (scroll-placement f 0 0 0 0 0 +inf.0) 0))

(test-case "rows beside a box are shorter, and those below it are as wide as ever"
  (for ([x '(right left)])
    (define f (floated (anchored (string-append anchor text)) (hash 0 (box 100 90 #:x x #:apart 10))))
    (define at (rect-y (standing-bounds (car (boxes-placed f)))))
    (check-equal? at 0)
    (for ([l (lines-placed f)])
      (define-values (top left right) (values (second l) (fourth l) (fifth l)))
      (cond [(< top 100) (check-true (if (eq? x 'right) (<= right 190.01) (>= left 109.99)) (format "~a" (rest l)))]
            [else (check-true (< left 5))]))
    (check-true (for/or ([l (lines-placed f)]) (and (>= (second l) 100) (> (- (fifth l) (fourth l)) 230))) "below it the rows are long")
    ;; all of the text is there, once
    (check-equal? (append-map (lambda (r) (range (flow-row-start r) (flow-row-end r))) (rows f)) (filter (lambda (i) #t) (append-map (lambda (r) (range (flow-row-start r) (flow-row-end r))) (rows f))))
    (check-equal? (flow-row-end (last (rows f))) (rope-length (text-flow-text f)))
    (for ([a (rows f)] [b (cdr (rows f))]) (check-true (<= (flow-row-end a) (flow-row-start b) (add1 (flow-row-end a)))))))
(test-case "a box between the rows, or one that leaves less than an inch, has none beside it"
  (for ([b (list (box 100 90 #:stands 'between) (box 250 90) (box 250 90 #:x 'center))])
    (define f (floated (anchored (string-append "one\n" anchor text)) (hash 0 b)))
    (define ls (lines-placed f))
    (check-equal? (second (first ls)) 0)
    (check-= (second (second ls)) (+ 90 row-high) 0.01 "its paragraph starts below it"))
  (define f (floated (anchored (string-append anchor text)) (hash 0 (box 100 40 #:stands 'between #:y 50))))
  (check-true (for/and ([l (lines-placed f)]) (or (<= (third l) 50) (>= (second l) 90))) "and with its rows above it, it is among them"))
(test-case "what stands over the text or under it changes no row"
  (define d (anchored (string-append anchor text)))
  (for ([stands '(over under)] )
    (define f (floated d (hash 0 (box 100 90 #:stands stands))))
    (define plain (floated d (hash 0 (box 1 1 #:stands stands))))
    (check-equal? (map cdr (lines-placed f)) (map cdr (lines-placed plain)))
    (check-equal? (rect-x (standing-bounds (car (boxes-placed f)))) 200)))
(test-case "a box goes on beside the next paragraphs, and the end of the text comes below it"
  (define f (floated (anchored (string-append anchor "a\nb\nc")) (hash 0 (box 100 200 #:apart 0))))
  (check-equal? (heights-total (let ([h (make-flow-heights f)]) (heights-measure! h never) h)) 200)
  (define g (floated (anchored (string-append anchor "a\n" anchor text)) (hash 0 (box 100 100) 1 (box 100 100 #:x 'left))))
  (define ls (lines-placed g))
  (check-true (for/or ([l ls]) (and (< row-high (second l) 80) (>= (fourth l) 99.99) (<= (fifth l) 200.01))) "between two of them"))
(test-case "a table and what a person starts a page with are below the box"
  (define-values (c _s) (insert-table (doc "a\n") 2 (table-text '(("one" "two")))))
  (define-values (d0 _b) (change-apply c (doc "a\n")))
  (define f (floated (put-property d0 0 1 'floating 0) (hash 0 (box 100 90))))
  (define table (findf (lambda (r) (not (flow-line? r))) (rows f)))
  (define p (scroll-placement f 0 0 0 0 0 +inf.0))
  (check-= (for/first ([r (placement-rows p)] #:when (eq? (placed-row-row r) table)) (placed-row-y r)) 90 0.01)
  (define d1 (put-property (anchored (string-append anchor "a\nb\nc")) 4 5 'page-break-before #t))
  (define h (floated d1 (hash 0 (box 100 90)) #:room 500))
  (check-equal? (inexact->exact (second (second (lines-placed h)))) 90)
  (check-equal? (fourth (second (lines-placed h))) (fourth (car (lines-placed (flow-of (doc "b") '()))))))
(test-case "an anchor takes no room, and a box in a fold or without an answer is not there"
  (define f (floated (anchored (string-append "ab" anchor "cd")) (hash 0 (box 10 10 #:stands 'over))))
  (check-= (flow-row-width (car (rows f))) (flow-row-width (car (rows (flow-of (doc "abcd") '())))) 0.01)
  (define unsaid (floated (anchored (string-append anchor "a")) (hash)))
  (check-equal? (boxes-placed unsaid) '())
  (check-= (flow-row-width (car (rows unsaid))) (flow-row-width (car (rows (flow-of (doc "a") '())))) 0.01)
  (define s (string-append "one\n" anchor "two\nthree"))
  (check-equal? (length (boxes-placed (floated (anchored s) (hash 0 (box 10 10)) #:sources (list (decoration-set (list (hide-range 3 9))))))) 0))
(test-case "a page goes on to the paragraph of a box that it has no room for, and a box as high as the page is on one"
  (define (pages-of s says high)
    (define f (floated (anchored s) says #:room high))
    (define p (make-paged (make-flow-heights f) high)) (paged-measure! p f never)
    (values f p (for/list ([n (paged-count p)]) (map (lambda (l) (rope-ref-string (text-flow-text f) (flow-row-start (placed-line-line l)) (flow-row-end (placed-line-line l)))) (placement-lines (placement f (paged-rows p f n)))))))
  (define-values (f p texts) (pages-of (string-append "a\nb\nc\n" anchor "d\ne\nf") (hash 0 (box 100 (* 3 row-high))) (* 5 row-high)))
  (check-equal? texts (list '("a" "b" "c") (list (string-append anchor "d") "e" "f")))
  (define-values (_f _p more) (pages-of (string-append "a\n" anchor "d\ne\nf\ng\nh\ni") (hash 0 (box 100 1000)) (* 5 row-high)))
  (check-equal? more (list '("a") (list (string-append anchor "d") "e" "f" "g" "h") '("i"))))

;; ---- by lot ------------------------------------------------------------------------------------------

(define (some-box)
  (box (list-ref '(20 60 120 280) (random 4)) (list-ref '(5 20 60 130) (random 4)) #:stands (list-ref '(beside beside beside between over under) (random 6))
       #:x (list-ref '(left right center 30 -20) (random 5)) #:y (list-ref '(0 0 15 -10 40) (random 5)) #:apart (random 9)))
(define (named d) (define n (rope-length (rich-text-rope d))) (cond [(= n 0) d] [else (define at (random n)) (put-property d at (add1 at) 'floating (if (= 0 (random 3)) #f (random 8)))]))
(define (told m) (list (measured-chars m) (measured-breaks m) (measured-rows m) (measured-height m) (measured-joined? m) (measured-reached m)))
(define (parts h) (index-parts (flow-heights-index h)))
(define (marks p) (for/list ([n (paged-count p)]) (call-with-values (lambda () (paged-mark p n)) list)))

(define (check-rows f room say)
  (define all (rows f))
  (define taken (filter (lambda (s) (memq (floating-stands (float-what (standing-float s))) '(beside between))) (boxes-placed f)))
  (for* ([l (lines-placed f)] #:unless (flow-place-cell (placed-line-place (first l))) [s taken]
         #:unless (flow-table-at f (float-from (standing-float s))))
    ;; one that is too high for a page takes only as much as leaves the text some of it
    (define b (let ([b (standing-bounds s)]) (rect (rect-x b) (rect-y b) (rect-w b) (min (rect-h b) (- (max (/ room 2) (- room (* 3 row-high))) (float-y (standing-float s)) 1)))))
    (define a (float-from (standing-float s)))
    ;; rows above its paragraph know nothing of it, and one word may be wider than the room
    (when (and (>= (flow-row-start (placed-line-line (first l))) a) (< (+ (rect-y b) 0.5) (third l)) (> (- (rect-bottom b) 0.5) (second l)) (< (- (fifth l) (fourth l)) 60))
      (check-true (or (<= (fifth l) (+ (rect-x b) 0.6)) (>= (fourth l) (- (rect-right b) 0.6))) (say (format "row ~a in ~a of ~s" (rest l) b (float-name (standing-float s)))))))
  ;; each row leads to the next one and back
  (for ([a all] [b (cdr all)]) (check-eq? (flow-row-before f b) a (say "back"))))
(define runs (let ([v (getenv "BESIDE_RUNS")]) (if v (string->number v) 60)))
(test-case "after any edits of the text and its boxes, what is known is what laying out afresh gives, and so are the pages"
  (random-seed (let ([v (getenv "BESIDE_SEED")]) (if v (string->number v) 537)))
  (for ([run runs])
    (define room (if (= 0 (random 3)) 90 200))
    (define says0 (for/hash ([i 8]) (values i (some-box))))
    (define d0 (for/fold ([d (doc (string-append* "x" (for/list ([_ 14]) (some-text))))]) ([_ 4]) (named d)))
    (define h0 (let ([h (make-flow-heights (floated d0 says0 #:room room))]) (heights-measure! h never) h))
    (define p0 (let ([p (make-paged h0 room)]) (paged-measure! p (flow-heights-flow h0) never) p))
    (for/fold ([d d0] [says says0] [h h0] [p p0] #:result (void)) ([step 12])
      (define kind (random 5))
      (define-values (d* c) (case kind [(0) (values (named d) #f)] [(1) (values d #f)] [else (random-edit d)]))
      (define says* (if (= kind 1) (hash-set says (random 8) (some-box)) says))
      (define f (floated d* says* #:room room))
      (define h* (if c (flow-heights-next h f c) (flow-heights-next h f)))
      (define p* (paged-next p h* room))
      (define (say what) (format "run ~a, step ~a: ~a, ~s ~s ~s" run step what (rope->string (rich-text-rope d*)) (property-set->list (rich-text-properties d*)) says*))
      (define fresh-flow (floated d* says* #:room room))
      (define fresh (make-flow-heights fresh-flow)) (heights-measure! fresh never)
      (define by-start (for/hasheqv ([q (parts fresh)]) (values (car q) (told (cdr q)))))
      (define (check-known)
        (for ([q (parts h*)] #:when (and (measured? (cdr q)) (= (measured-age (cdr q)) (flow-heights-age h*))))
          (check-equal? (told (cdr q)) (hash-ref by-start (car q) #f) (say (format "the block at ~a" (car q))))))
      (check-known)
      (when (= 0 (random 3)) (define left (random 4)) (paged-measure! p* f (lambda () (set! left (sub1 left)) (< left 0))))
      (check-known)
      ;; places asked about in any order say the same as from the top down
      (define g (floated d* says* #:room room))
      (for ([_ 5]) (define at (random (add1 (rope-length (rich-text-rope d*)))))
        (define (told-row f) (let ([r (flow-row-at f at)]) (list (flow-row-start r) (flow-row-index r) (flow-row-height r) (and (flow-line? r) (flow-row-left r)))))
        (check-equal? (told-row g) (told-row fresh-flow) (say (format "the row at ~a" at))))
      (paged-measure! p* f never)
      (define q (make-paged fresh room)) (paged-measure! q fresh-flow never)
      (check-equal? (marks p*) (marks q) (say "the marks"))
      (check-rows fresh-flow room say)
      (values d* says* h* p*))))
