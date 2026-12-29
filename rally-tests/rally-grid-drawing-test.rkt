#lang racket/base
;; What a program draws in a grid's cells (rally #639), read from the display list.
(require rackunit racket/list racket/match
         "../rally/private/base/geom.rkt" "../rally/private/runtime/display-list.rkt" "../rally/private/runtime/root.rkt" "../rally/private/drawing/color.rkt" "../rally/private/drawing/theme.rkt"
         "../rally/private/drawing/gfx.rkt" "../rally/private/drawing/text-style.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/mechanisms/items.rkt"
         "../rally/private/elements/grid-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" "../rally/private/tree/invoker.rkt")

(define red "#ff0000") (define blue "#0000ff")
(define square (lambda (g w h look) (fill-rect! g red 2 3 5 5)))
;; cells and drawings: hashes from (row . column); styles: the same
(define (grid cells drawings #:styles [styles (hash)] #:merges [merges '()] #:row-height [row-height 20] #:frozen [frozen 0])
  (define ((from h other) r c) (hash-ref h (cons r c) other))
  (define el
    (grid-view #:source (grid-source #:rows (lambda () 40) #:columns (lambda () 20) #:cell (from cells "") #:cell-style (from styles #f)
                                     #:cell-drawing (from drawings #f) #:merges (and (pair? merges) (lambda (range) merges)))
               #:column-width 70 #:row-height row-height #:frozen-columns frozen))
  (define hl (make-headless el #:width 500 #:height 300 #:theme light-theme))
  (root-focus! (headless-root hl) el)
  (headless-frame! hl)
  (values el hl))
(define (numbers b) (map inexact->exact (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
(define (cell el r c) (numbers (grid-view-cell-rect el r c)))
;; Everything drawn, in order: each operation with where its origin is and the clip it is in.
(define (drawn el)
  (let walk ([ops (element-display-list el)] [dx 0] [dy 0] [clip (rect 0 0 10000 10000)])
    (append* (for/list ([op (in-list ops)])
               (match op
                 [(list 'clip x y w h inner) (walk inner dx dy (rect-intersect clip (rect (+ dx x) (+ dy y) w h)))]
                 [(list 'translate x y inner) (walk inner (+ dx x) (+ dy y) clip)]
                 [_ (list (list op dx dy clip))])))))
(define (same? a b) (and (or (string? a) (rgba? a)) (equal? (parse-color a) (parse-color b))))
(define (fills el color)
  (for*/list ([d (in-list (drawn el))]
              [box (in-value (match d
                               [(list (list 'fill-rect (? (lambda (p) (same? p color))) x y w h) dx dy clip)
                                (rect-intersect clip (rect (+ dx x) (+ dy y) w h))]
                               [_ #f]))]
              #:when (and box (not (rect-empty? box))))
    (numbers box)))
(define (texts el) (for*/list ([d (in-list (drawn el))] [t (in-value (match (car d) [(list 'text (list (list (cons s _)) _ ...) _ ...) s] [_ #f]))] #:when t) t))
(define (place-of el found?) (index-where (drawn el) (lambda (d) (found? (car d)))))
(define (nodes el) (let walk ([ns (accessibility-nodes el)]) (append* (for/list ([n (in-list ns)]) (cons n (walk (filter accessibility-node? (accessibility-node-children n))))))))

(test-case "a drawing is in its cell's own coordinates, over the fill and under the text"
  (define-values (el hl) (grid (hash '(1 . 2) "abc") (hash '(1 . 2) (cell-drawing square)) #:styles (hash '(1 . 2) (cell-style #:fill blue))))
  (match-define (list x y _ _) (cell el 1 2))
  (check-equal? (fills el red) (list (list (+ x 2) (+ y 3) 5 5)))
  (define (fill-of color) (place-of el (lambda (op) (match op [(list 'fill-rect p _ ...) (same? p color)] [_ #f]))))
  (define text (place-of el (lambda (op) (match op [(list 'text (list (list (cons "abc" _)) _ ...) _ ...) #t] [_ #f]))))
  (check-true (< (fill-of blue) (fill-of red) text)))

(test-case "it is given the cell's size and goes no further"
  (define got #f)
  (define-values (el hl) (grid (hash) (hash '(1 . 1) (cell-drawing (lambda (g w h look) (set! got (list w h)) (fill-rect! g red -100 -100 1000 1000))))))
  (check-equal? got '(70 20))
  (check-equal? (fills el red) (list (cell el 1 1))))

(test-case "it is given the ink that the text has"
  (define inks '())
  (define (note) (cell-drawing (lambda (g w h look) (set! inks (cons (hash-ref look 'foreground) inks)))))
  (define-values (el hl) (grid (hash) (hash '(1 . 1) (note)) #:styles (hash '(1 . 1) (cell-style #:text (text-style #:color blue)))))
  (check-true (same? (car inks) blue))
  (define-values (plain plain-hl) (grid (hash) (hash '(1 . 1) (note))))
  (check-true (same? (car inks) (theme-color light-theme 'text))))

(test-case "a drawing in place of the text: the text is still the cell's"
  (define-values (el hl) (grid (hash '(1 . 1) "1, 2, 3" '(2 . 1) "shown") (hash '(1 . 1) (cell-drawing square #:text? #f) '(2 . 1) (cell-drawing square))))
  (check-false (member "1, 2, 3" (texts el)))
  (check-not-false (member "shown" (texts el)))
  (check-equal? (grid-view-text-at el 1 1) "1, 2, 3")
  (check-true (ormap (lambda (n) (equal? (accessibility-node-name n) "1, 2, 3")) (nodes el))))

(test-case "one that fails leaves nothing, and the text shows"
  (define broken (cell-drawing #:text? #f (lambda (g w h look) (fill-rect! g red 0 0 5 5) (error "no drawing"))))
  (define failures 0)
  (parameterize ([current-invoker (lambda (thunk default . _) (with-handlers ([exn:fail? (lambda (_e) (set! failures (add1 failures)) default)]) (thunk)))])
    (define-values (el hl) (grid (hash '(1 . 1) "abc") (hash '(1 . 1) broken '(2 . 2) (cell-drawing square))))
    (check-true (positive? failures))
    (check-equal? (length (fills el red)) 1 "the other cell's")
    (check-not-false (member "abc" (texts el)))))

(test-case "a merged cell's drawing has all of its box, in each frozen part"
  (define sizes '())
  (define whole (cell-drawing (lambda (g w h look) (set! sizes (cons (list w h) sizes)) (fill-rect! g red 0 0 w h))))
  (define-values (el hl) (grid (hash) (hash '(1 . 0) whole '(1 . 1) (cell-drawing (lambda (g w h look) (fail "covered")))) #:merges (list (grid-range 1 0 2 1)) #:frozen 1))
  (check-equal? (remove-duplicates sizes) '((140 40)))
  (check-equal? (length (fills el red)) 2)
  (check-equal? (apply + (map third (fills el red))) 140))

(test-case "a long text does not run over a drawing, and one that is not drawn asks for no room"
  (define long "a text that is wider than one cell of them")
  (define over (cell-style #:overflow? #t))
  (define (shown drawings) (let-values ([(el hl) (grid (hash '(1 . 1) long) drawings #:styles (hash '(1 . 1) over))]) (and (member long (texts el)) #t)))
  (check-true (shown (hash)))
  (check-false (shown (hash '(1 . 2) (cell-drawing square))))
  (define (height drawing)
    (define-values (el hl) (grid (hash '(1 . 1) long) (hash '(1 . 1) drawing) #:styles (hash '(1 . 1) (cell-style #:wrap? #t)) #:row-height 'content))
    (fourth (cell el 1 1)))
  (check-true (> (height (cell-drawing square)) (height (cell-drawing square #:text? #f)))))

(test-case "a source over items gives its drawings the item"
  (define s (items-grid-source (mutable-items '("a" "b")) #:columns 1 #:cell (lambda (item c) item)
                               #:cell-drawing (lambda (item c) (and (equal? item "b") (cell-drawing square)))))
  (check-false (grid-source-cell-drawing s 0 0))
  (check-true (cell-drawing? (grid-source-cell-drawing s 1 0)))
  (check-false (grid-source-cell-drawing (vector-grid-source '(("a"))) 0 0)))
