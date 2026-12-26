#lang racket/base
;; A list and a grid over the same rows, scrolled by the same things, show the same rows at the same places (rally #470): both go by one
;; row viewport (elements/row-viewport.rkt). A list's rows start below the list's pad, and the pad is below the last as well, so the
;; list here is as tall as the grid plus that pad above and below: the rows then have the same height to show in, and the places are
;; compared from where the rows start. A thumb is moved from each bar's own start. A page alone is each one's own: a list keeps a
;; usual row's height of what was in view, a grid a whole row. Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/mechanisms/input.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/grid-source.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/controls/simple.rkt"
         "../rally/private/runtime/display-list.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

(define (tall i) (+ 20 (* 10 (modulo (* 7 i) 5))))
(define (items n) (list-source (build-vector n values) #:label number->string))
(define (cells n) (grid-source #:rows (lambda () n) #:columns (lambda () 2) #:cell (lambda (r c) (format "~a:~a" r c))))

;; A way to show n rows: made, given other rows, asked to show one, and where its rows are.
(struct view (name make rows! show! rect top start))
(define (a-list name . more)
  (view name
        (lambda (n) (keyword-apply list-view '(#:row-height #:source) (list tall (items n)) '()))
        (lambda (el n) (set-property! el 'source (items n)))
        (lambda (el i) (list-view-scroll-to! el i))
        list-view-row-rect list-view-top 4))
(define told (a-list "a list with told heights"))
(define by-content
  (struct-copy view (a-list "a list as high as its elements")
               [make (lambda (n) (list-view #:row-height 'content #:source (items n)
                                            #:row (lambda (i sel?) (column #:height (tall i) (text (number->string i))))))]))
(define grid
  (view "a grid" (lambda (n) (grid-view #:source (cells n) #:row-height tall #:headings? #f))
        (lambda (el n) (set-property! el 'source (cells n)))
        (lambda (el i) (grid-view-scroll-to! el i 0))
        (lambda (el i) (grid-view-cell-rect el i 0)) grid-view-top 0))
(define views (list told by-content grid))

;; Where the first rows in view are: (index y height) ...
(define (places v el n)
  (define top ((view-top v) el))
  (for*/list ([i (in-range top (min n (+ top 3)))] [r (in-value ((view-rect v) el i))] #:when (and r (< (rect-y r) (rect-h (element-bounds el)))))
    (list i (- (rect-y r) (view-start v)) (rect-h r))))

(define pad 4)   ; light-theme's list-pad, above a list's first row and below its last
(define (shown v n #:clock [clock #f] #:height [h 200])
  (define el ((view-make v) n))
  (define hl (make-headless el #:width 300 #:height h #:theme light-theme #:clock clock))
  (headless-frame! hl)
  (values el hl))
;; The list as tall as the grid's rows' view, with the pad above and below.
(define (shown-alike v n) (shown v n #:height (if (eq? v grid) 200 (+ 200 (* 2 pad)))))
(define (settle! hl) (headless-frame! hl) (headless-frame! hl))
(define (pointer! hl type x y) (root-pointer! (headless-root hl) type x y) (settle! hl))

;; the thumb as drawn: (list top height), or #f
(define (thumb el)
  (for/last ([op (in-list (element-kept-display-list el))] #:when (and (eq? (car op) 'fill-rounded-rect) (= (list-ref op 4) 4)))
    (list (list-ref op 3) (list-ref op 5))))

(test-case "scrolled by the wheel, by the thumb, to a row, and with rows come and gone, all show the same"
  (define seed 470)
  (define steps
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed seed)
      (for/list ([_ 400])
        (case (random 8)
          [(0 1 2) (list 'wheel (- (random 400) 190))]
          [(3) (list 'wheel (/ (- (random 40) 18) 4))]
          [(4) (list 'thumb (random 230))]
          [(5 6) (list 'show (random 30))]
          [else (list 'rows (list-ref '(3 30 31 60 300) (random 5)))]))))
  (define-values (els hls) (for/lists (es hs) ([v (in-list views)]) (shown-alike v 60)))
  (for/fold ([n 60]) ([step (in-list steps)] [at (in-naturals)])
    (define n* (if (eq? (car step) 'rows) (cadr step) n))
    (for ([v (in-list views)] [el (in-list els)] [hl (in-list hls)])
      (case (car step)
        [(wheel) (root-pointer! (headless-root hl) 'wheel 50 50 #:dy (/ (cadr step) wheel-step)) (settle! hl)]
        ;; pressed where the thumb is, if there is one, and let go there, the same way down each bar
        [(thumb) (define t (thumb el))
                 (when t
                   (define y (+ (cadr step) (view-start v)))
                   (pointer! hl 'pointer-down 295 (+ (car t) 3))
                   (pointer! hl 'pointer-move 295 y)
                   (pointer! hl 'pointer-up 295 y))]
        [(show) (when (< (cadr step) n) ((view-show! v) el (cadr step)) (settle! hl))]
        ;; A place past the end of fewer rows is kept as it was until something moves the rows, where their heights are told, and not
        ;; where a layout measures them: a little of a wheel makes them alike.
        [(rows) ((view-rows! v) el n*) (settle! hl) (root-pointer! (headless-root hl) 'wheel 50 50 #:dy 1/8) (settle! hl)]))
    (define all (for/list ([v (in-list views)] [el (in-list els)]) (places v el n*)))
    (for ([v (in-list (cdr views))] [p (in-list (cdr all))])
      (with-check-info (['step at] ['steps (take steps (add1 at))]) (check-equal? p (car all) (view-name v))))
    n*))
(for ([v (in-list views)])
  (test-case (string-append "a wheel's notch takes its time, a trackpad's step does not, and a notch back turns at once: " (view-name v))
    (define now 0)
    (define-values (el hl) (shown v 100 #:clock (lambda () now)))
    (define r (headless-root hl))
    (define (at t) (set! now t) (headless-frame! hl))
    ;; how far the rows went, by the heights of those before the first in view
    (define (y) (- (for/sum ([i (in-range ((view-top v) el))]) (tall i))
                   (- (rect-y ((view-rect v) el ((view-top v) el))) (view-start v))))
    (define (wheel! dy [phase #f]) (root-pointer! r 'wheel 50 50 #:dy dy #:phase phase))
    (wheel! 3) (check-equal? (y) 0) (at 0)
    (at 50) (define part (y)) (check-true (< 0 part 48))
    (at 150) (check-equal? (y) 48)
    (at 166) (at 182) (check-false (root-needs-frame? r))
    (wheel! 1 'changed) (at 183) (check-equal? (y) 64)
    (wheel! 3) (at 200) (at 220) (define down (y))
    (wheel! -3) (at 236) (at 260) (check-true (< (y) down))
    ;; what says where to be ends the glide
    (wheel! 3) (at 270) (at 280) ((view-show! v) el 0) (at 290) (at 330) (at 600) (check-equal? (y) 0)))

(test-case "a grid that glides tells #:on-scroll of the cells that come into view on the way, and paints what a full paint does"
  (define now 0)
  (define told '())
  (define el (grid-view #:source (cells 100) #:row-height 20 #:frozen-rows 1 #:on-scroll (lambda (range) (set! told (cons (grid-range-top range) told)))))
  (define hl (make-headless el #:width 300 #:height 200 #:theme light-theme #:clock (lambda () now)))
  (headless-frame! hl)
  (define-values (stale _n)
    (call-with-replay-check
     (lambda ()
       (root-pointer! (headless-root hl) 'wheel 50 100 #:dy 6)
       (for ([t (in-range 0 200 10)]) (set! now t) (headless-frame! hl)))))
  (check-equal? stale '())
  (check-true (> (length told) 2) (format "~a" told))
  (check-equal? (reverse told) (sort told <))
  (check-equal? (car told) (grid-view-top el)))
