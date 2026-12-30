#lang racket/base
;; Dragging a row, and dropping before, on or after one (rally #247).
(require racket/contract/base racket/math (only-in racket/list argmin) "../../base/geom.rkt" "../../drawing/gfx.rkt" (only-in "../../drawing/theme.rkt" theme-metric) "../../tree/element.rkt" "../../mechanisms/layout.rkt"
         "../../runtime/element-services.rkt" "../../mechanisms/item-source.rkt" "../../tree/drag.rkt"
         (only-in "../../tree/invoker.rkt" invoke-callback) "../../paint-kit/base.rkt" "state.rkt" "kind.rkt" "rows.rkt" "geometry.rkt" "scroll.rkt"
         "selection.rkt" "row-views.rkt")
(provide place/c on-chevron? (struct-out row-drop) make-row-drop drag-at drop-of paint-drop-mark)

(define place/c (or/c 'before 'on 'after))

(define (on-chevron? el i x)
  (define inset (inset-of el))
  (define r (rows-ref (list-view-rows el) i))
  (define x0 (+ inset (* indent (source-row-depth r))))
  (define w (rect-w (element-bounds el)))
  (define beside (max 4 (/ (- (theme-metric (element-theme el) 'touch-size) (chevron-of el)) 2)))       ; more for a finger
  (define sx (if (eq? (property el 'direction) 'rtl) (- w x) x))
  (and (eq? (list-view-role el) 'tree) (not (eq? (source-row-kind r) 'leaf))
       (<= (- x0 beside) sx (+ x0 (chevron-of el) beside))))

;;
;;   #:drag-row (item -> drag or #f)    what the row a press began on drags, once the press moves (drag.rkt)
;;   #:drop-row (row-drop #:over (e item place -> 'move, 'copy or #f) #:on-drop (e action item place -> any))
;;       place: 'before, 'on or 'after the row of item, among that row's siblings. The top quarter of a row
;;       asks 'before, the bottom quarter 'after, between them 'on; what over refuses, the list asks the next
;;       best of, so a list that only reorders refuses 'on and a tree of folders the others. Below the last row
;;       is 'after the last; an empty list is 'on with an item of #f. (drop-places has a tree's two rules.)
;; The list draws a line between rows, or a frame round one, where the drop would go, and a closed branch a
;; drag rests on opens.

(struct row-drop (over on-drop))
(define (make-row-drop #:over over #:on-drop on-drop) (row-drop over on-drop))
(define spring-open-ms 600)

(define (drag-at el x y)
  (define make (property el 'drag-row))
  (define i (and make (row-under el x y)))
  ;; (a row's element kept for the press, place-row-views!, is let go by the event that ends the press for the list)
  (and i (enabled-row? el i) (not (on-chevron? el i x)) (not (control-at? el x y))
       (invoke-callback #:default #f #:element el #:name 'drag make (source-row-item (rows-ref (list-view-rows el) i)))))

;; The places to ask about for a drop at (x, y), the likeliest first: each (list row place mark-row), the row
;; and place the application hears and the row the mark is drawn at.
;; In a tree a place is among a row's siblings, so two places need a rule of their own:
;;   after an open branch that has rows under it: the line there is above its first child, and that is what is
;;     asked, 'before the first child;
;;   after the last row of a branch: the line could be in the branch or after one of the branches it ends, and
;;     how far left the pointer is says which, a step of the indent for each level. So what is under the last
;;     open branch of a tree can still be given a place after it.
(define (drop-places el x y)
  (define rs (list-view-rows el))
  (define n (rows-count rs))
  (define i (if (tiled? el) (tile-near el x y) (row-at el x y)))
  (define (depth j) (source-row-depth (rows-ref rs j)))
  (define (after j)
    (define below (and (< (add1 j) n) (depth (add1 j))))
    (cond
      [(and below (> below (depth j))) (list (add1 j) 'before (add1 j))]
      [else
       (define w (rect-w (element-bounds el)))
       (define sx (if (eq? (property el 'direction) 'rtl) (- w x) x))
       (define asked (max 0 (quotient (exact-floor (max 0 (- sx (inset-of el)))) indent)))
       (define level (max (or below 0) (min (depth j) asked)))
       (define row (for/fold ([r j]) ([_ (in-range (- (depth j) level))]) (or (rows-parent-index rs r) r)))
       (list row 'after j)]))
  (define (place j kind) (if (eq? kind 'after) (after j) (list j kind j)))
  (cond
    [(zero? n) (list (list #f 'on #f))]
    [(not i) (if (< y (rows-top el)) (list (place 0 'before) (place 0 'on)) (list (place (sub1 n) 'after) (place (sub1 n) 'on)))]
    [else
     (define rr (row-rect el i))
     (define along (if (tiled? el) (/ (- x (rect-x rr)) (max 1 (rect-w rr))) (/ (- y (rect-y rr)) (max 1 (rect-h rr)))))
     (define part (if (and (tiled? el) (eq? (property el 'direction) 'rtl)) (- 1 along) along))      ; tiles are before and after each other in a line
     (for/list ([kind (in-list (cond [(< part 1/4) '(before on after)]
                                     [(> part 3/4) '(after on before)]
                                     [(< part 1/2) '(on before after)]
                                     [else '(on after before)]))])
       (place i kind))]))

;; The tile in the line at y that x is on or beside; #f above the first line and below the last.
(define (tile-near el x y)
  (define line (filter (lambda (s) (< -1 (- y (rect-y (cdr s))) (rect-h (cdr s)))) (shown-rects el)))
  (define (off s) (max 0 (- (rect-x (cdr s)) x) (- x (+ (rect-x (cdr s)) (rect-w (cdr s))))))
  (and (pair? line) (car (argmin off line))))

;; Where a drop at e would go and how: (values (list row place mark-row) action), both #f when it is not taken.
(define (drop-at el e)
  (define over (row-drop-over (property el 'drop-row)))
  (define rs (list-view-rows el))
  (define (item-of j) (and j (source-row-item (rows-ref rs j))))
  (define taken
    (for/or ([at (in-list (drop-places el (drop-event-x e) (drop-event-y e)))])
      (define action (invoke-callback #:default #f #:element el #:name 'drop over e (item-of (car at)) (cadr at)))
      (and action (cons at action))))
  (if taken (values (car taken) (cdr taken)) (values #f #f)))

(define (set-drop-at! el at)
  (unless (equal? at (list-state-drop-at (state el)))
    (if at (set-list-state-drop-at! (state el) at) (set-list-state-drop-at! (state el) #f))
    (invalidate! el '(paint))
    ;; a drag that rests on a closed branch opens it
    (define rs (list-view-rows el))
    (define resting (and at (car at) (eq? (cadr at) 'on)
                         (eq? (source-row-kind (rows-ref rs (car at))) 'collapsed)
                         (source-row-key (rows-ref rs (car at)))))
    (define was (list-state-drop-rest (state el)))
    (cond
      [resting
       (set-list-state-drop-rest! (state el) resting)
       (element-wake! el spring-open-ms
                      (lambda (now)
                        (when (equal? (list-state-drop-rest (state el)) resting)
                          (set-list-state-drop-rest! (state el) #f)
                          (list-view-expand! el resting #t))))]
      [was (set-list-state-drop-rest! (state el) #f) (element-wake! el 0 #f)])))

(define (drop-of el)
  (define d (property el 'drop-row))
  (and d
       (drop-target
        #:over (lambda (e)
                 (define-values (at action) (drop-at el e))
                 (set-drop-at! el at)
                 action)
        #:on-leave (lambda () (set-drop-at! el #f))
        #:on-drop (lambda (e action)
                    (define-values (at asked) (drop-at el e))
                    (set-drop-at! el #f)
                    (when at
                      (invoke-callback #:element el #:name 'drop (row-drop-on-drop d) e action
                                       (and (car at) (source-row-item (rows-ref (list-view-rows el) (car at)))) (cadr at)))))))

;; The mark of where a drop would go, above the rows' own elements: a line between rows, from the row's indent, or a
;; frame round the row, cut below the headings.
(define (paint-drop-mark el g w h)
  (define at (list-state-drop-at (state el)))
  (when at
    (define color (look-ref (element-look el 'indicator) 'background (look-ref (element-look el) 'foreground)))
    (define top (rows-top el))
    (if (car at)
        (call-with-clip g 0 top w (max 0 (- h top)) (lambda () (mark-row el g w at color)))
        (stroke-rounded-rect! g color 2 3 3 (- w 6) (- h 6) 4))))
(define (mark-row el g w at color)
  (define rs (list-view-rows el))
  (cond
    [(and (tiled? el) (< (car at) (rows-count rs)))
     (define rr (row-rect el (car at)))
     (define before? (eq? (eq? (cadr at) 'before) (not (eq? (property el 'direction) 'rtl))))    ; at the left side
     (if (eq? (cadr at) 'on)
         (stroke-rounded-rect! g color 2 (+ (rect-x rr) 1) (+ (rect-y rr) 1) (- (rect-w rr) 2) (- (rect-h rr) 2) 4)
         (fill-rect! g color (- (+ (rect-x rr) (if before? 0 (rect-w rr))) 1) (+ (rect-y rr) 4) 2 (- (rect-h rr) 8)))]
    [(and (< (car at) (rows-count rs)) (< (caddr at) (rows-count rs)))
     (define rr (row-rect el (caddr at)))
     (define x0 (+ 4 (* indent (source-row-depth (rows-ref rs (car at))))))
     (define line-w (max 0 (- w x0 4)))
     (define x (if (eq? (property el 'direction) 'rtl) 4 x0))
     (case (cadr at)
       [(on) (stroke-rounded-rect! g color 2 x (+ (rect-y rr) 1) line-w (- (rect-h rr) 2) 4)]
       [(before) (fill-rect! g color x (max (rows-top el) (- (rect-y rr) 1)) line-w 2)]
       [else (fill-rect! g color x (- (+ (rect-y rr) (rect-h rr)) 1) line-w 2)])]
    [else (void)]))
