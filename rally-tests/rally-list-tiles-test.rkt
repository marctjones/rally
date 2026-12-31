#lang racket/base
;; A list whose items are tiles beside each other (rally #640).
(require rackunit racket/list racket/set
         "../rally/private/tree/drag.rkt" "../rally/private/base/geom.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/signal.rkt"
         "../rally/private/mechanisms/items.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/tree/element.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/text.rkt" (only-in "../rally/main.rkt" column) "../rally/private/host/headless.rkt"
         "../rally/private/theme/default.rkt")

;; A list of n numbers as tiles of 50 by 40, in a window that is w wide between the list's insets.
(define (tiles n #:w [w 200] #:h [h 128] #:items [items (range n)] #:enabled? [enabled? (lambda (i) #t)] . more)
  (define-values (kws vals) (let loop ([l more] [ks '()] [vs '()]) (if (null? l) (values ks vs) (loop (cddr l) (cons (car l) ks) (cons (cadr l) vs)))))
  (define given (sort (list* (cons '#:source (list-source items #:label number->string #:enabled? enabled?)) (cons '#:grow 1)
                             (append (if (memq '#:tile-size kws) '() (list (cons '#:tile-size (cons 50 40)))) (map cons kws vals)))
                      keyword<? #:key car))
  (define el (keyword-apply list-view (map car given) (map cdr given) '()))
  (define hl (make-headless (column el) #:width (+ w (* 2 (inset))) #:height h #:theme light-theme))
  (headless-frame! hl)
  (root-focus! (headless-root hl) el) (headless-frame! hl)
  (values el hl))
;; How far the tiles start from the list's side
(define (inset)
  (define el (list-view #:source (list-source '(1)) #:tile-size (cons 50 40)))
  (headless-frame! (make-headless (column el) #:width 300 #:height 100 #:theme light-theme))
  (rect-x (list-view-row-rect el 0)))
(define (at el i) (let ([b (list-view-row-rect el i)]) (list (- (rect-x b) (inset)) (- (rect-y b) (rect-y (list-view-row-rect el (list-view-top el)))) (rect-w b) (rect-h b))))
(define (keys! hl . ks) (for ([k (in-list ks)]) (if (pair? k) (headless-key! hl (car k) #:mods (cdr k)) (headless-key! hl k))) (headless-frame! hl))
(define (middle el i) (let ([b (list-view-row-rect el i)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))
(define (resize! hl w) (headless-resize! hl (+ w (* 2 (inset))) 128) (headless-frame! hl))
(define (nodes el) (filter-not accessibility-node-out-of-view? (accessibility-node-children (car (accessibility-nodes el)))))

(test-case "as many tiles as fit are in a line, and they share its width"
  (define-values (el hl) (tiles 1000))
  (check-equal? (map (lambda (i) (at el i)) '(0 1 3 4 9)) '((0 0 50 40) (50 0 50 40) (150 0 50 40) (0 40 50 40) (50 80 50 40)))
  (resize! hl 240)
  (check-equal? (map (lambda (i) (at el i)) '(0 3 4)) '((0 0 60 40) (180 0 60 40) (0 40 60 40)))
  (resize! hl 20)
  (check-equal? (map (lambda (i) (at el i)) '(0 1)) '((0 0 20 40) (0 40 20 40)) "one at least"))

(test-case "from right to left"
  (define-values (el hl) (tiles 10 '#:direction 'rtl))
  (check-equal? (map (lambda (i) (at el i)) '(0 1 4)) '((150 0 50 40) (100 0 50 40) (150 40 50 40)))
  (list-view-select! el 0)
  (keys! hl 'left)
  (check-equal? (property el 'selected) 1))

(test-case "only the tiles in sight have elements, and scrolling makes others"
  (define made 0)
  (define-values (el hl) (tiles 100000 '#:row (lambda (i sel?) (set! made (add1 made)) (text (number->string i)))))
  (check-true (<= 12 made 16) (format "~a" made))
  (list-view-scroll-to! el 50000) (headless-frame! hl)
  (check-true (<= made 40) (format "~a" made))
  (check-true (<= (length (element-children el)) 16))
  (define b (element-bounds (car (element-children el))))
  (check-equal? (list (rect-w b) (rect-h b)) '(38 28) "inside its tile"))

(test-case "a tile is under the pointer by its place in the line"
  (define-values (el hl) (tiles 6))
  (for ([i 6]) (define-values (x y) (middle el i)) (check-equal? (list-view-row-at el x y) i))
  (define-values (x y) (middle el 5))
  (check-false (list-view-row-at el (+ x 60) y) "beside the last")
  (headless-click! hl x y)
  (check-equal? (property el 'selected) 5))

(test-case "the arrows go through the tiles, by lines up and down"
  (define-values (el hl) (tiles 10))        ; lines of 4, 4 and 2
  (define (go . ks) (apply keys! hl ks) (property el 'selected))
  (check-equal? (go 'down) 0 "to the first where none is current")
  (check-equal? (go 'right 'down) 5)
  (check-equal? (go 'up) 1)
  (check-equal? (go 'up) 1 "no further")
  (check-equal? (go 'left 'left) 0)
  (check-equal? (go 'right 'right 'right 'right) 4 "on to the next line")
  (check-equal? (go 'right 'right 'right 'down) 9 "a shorter last line: its last tile")
  (check-equal? (go 'down 'right) 9)
  (check-equal? (list (go 'home) (go 'end)) '(0 9)))

(test-case "an arrow passes the tiles that can't be chosen"
  (define-values (el hl) (tiles 12 #:enabled? (lambda (i) (not (memv i '(1 4))))))
  (list-view-select! el 0)
  (keys! hl 'right) (check-equal? (property el 'selected) 2)
  (list-view-select! el 0)
  (keys! hl 'down) (check-equal? (property el 'selected) 8))

(test-case "a page is whole lines, and the current tile comes into view"
  (define-values (el hl) (tiles 1000 #:h 130))
  (list-view-select! el 1)
  (define page (list-view-visible-rows el))
  (check-equal? (remainder page 4) 0)
  (keys! hl 'page-down)
  (check-equal? (property el 'selected) (+ 1 page))
  (list-view-select! el 501) (headless-frame! hl)
  (define b (list-view-row-rect el 501))
  (check-true (and (>= (rect-y b) 0) (<= (+ (rect-y b) 40) 130))))

(test-case "Shift with an arrow chooses from the anchor, through the lines"
  (define-values (el hl) (tiles 20 '#:selection 'many))
  (list-view-select! el 2)
  (keys! hl '(down shift))
  (check-equal? (property el 'selected-keys) (set 2 3 4 5 6))
  (keys! hl '(left shift))
  (check-equal? (property el 'selected-keys) (set 2 3 4 5)))

(test-case "the first tile in view stays in view when the width changes, and is found again"
  (define-values (el hl) (tiles 1000))
  (list-view-select! el 999) (list-view-scroll-to! el 402) (headless-frame! hl)
  (define top (list-view-top el))
  (define (in-line? i) (<= (list-view-top el) i (+ (list-view-top el) 20)))
  (for ([w '(150 370 60 200)]) (resize! hl w) (check-true (in-line? top) (format "~a wide" w)))
  (check-equal? (list-view-top el) top))

(test-case "items that come before the view leave it where it is"
  (define data (mutable-items (range 1000)))
  (define-values (el hl) (tiles 0 #:items data))
  (list-view-select! el 600) (headless-frame! hl)
  (define top (list-view-top el))
  (items-insert! data 0 5001 5002 5003 5004 5005 5006 5007 5008) (headless-frame! hl)
  (check-equal? (list-view-top el) (+ top 8))
  (items-remove! data 0 1008) (headless-frame! hl)
  (check-equal? (list-view-top el) 0))

(test-case "a list turns into tiles and back, with its selection and its place"
  (define size (signal #f))
  (define-values (el hl) (tiles 1000 '#:tile-size size))
  (list-view-select! el 700) (headless-frame! hl)
  (signal-set! size (cons 50 40)) (headless-frame! hl)
  (check-equal? (property el 'selected) 700)
  (check-equal? (third (at el 0)) 50)
  (define top (list-view-top el))
  (check-true (<= (- 700 40) top 700) (format "~a" top))
  (signal-set! size #f) (headless-frame! hl)
  (check-true (<= (- top 4) (list-view-top el) (+ top 4))))

(test-case "a tile is dropped before, on or after another"
  (define heard '())
  (define-values (el hl)
    (tiles 10 '#:drag-row (lambda (i) (drag (drag-data #:value i) #:actions '(move)))
           '#:drop-row (row-drop #:over (lambda (e item place) 'move) #:on-drop (lambda (e action item place) (set! heard (list item place))))))
  (define (drop-at i part)
    (define-values (x y) (middle el 0)) (define b (list-view-row-rect el i))
    (define-values (tx ty) (values (+ (rect-x b) (* part (rect-w b))) (+ (rect-y b) 20)))
    (headless-down! hl x y) (headless-move! hl (+ x 9) y) (headless-move! hl tx ty) (headless-frame! hl) (headless-up! hl tx ty)
    heard)
  (check-equal? (drop-at 6 0.1) '(6 before))
  (check-equal? (drop-at 6 0.5) '(6 on))
  (check-equal? (drop-at 6 0.9) '(6 after))
  (check-equal? (drop-at 9 1.8) '(9 after) "beside the last"))

(test-case "assistive technology has each tile in sight as an item of all of them, where it is"
  (define-values (el hl) (tiles 1000))
  (define second (cadr (nodes el)))
  (check-equal? (accessibility-node-role second) 'list-item)
  (check-equal? (accessibility-node-name second) "1")
  (check-true (< (length (nodes el)) 20)))

(test-case "what has no meaning for tiles is refused"
  (define (refused . more)
    (check-exn #rx"tile" (lambda () (let-values ([(el hl) (apply tiles 5 more)]) (void)))))
  (refused '#:columns '(("A" #f)))
  (refused '#:row-height 20)
  (check-exn #rx"tile-size" (lambda () (list-view #:tile-size (cons 2 2)))))
