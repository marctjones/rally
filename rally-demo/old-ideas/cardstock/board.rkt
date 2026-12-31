#lang racket/base
;; A card on the screen, as two elements.
;;
;;   card-board     the card in use: live controls, each in its place. In a window that is narrower than the card, or with letters so
;;                  large that a control needs more than its box, they stand under each other in the order in which one reads.
;;   design-board   the same card while it is built: what is on it is drawn, and a press chooses, moves or sizes it, or draws a new one
(require racket/contract/base racket/list racket/match "../../../rally/main.rkt" "../../../rally/element.rkt" "../../../rally/draw.rkt" (only-in "model.rkt" board-width board-step))
(provide card-board design-board card-board? design-board?
         (contract-out
          [struct shape ([id any/c] [what string?] [type string?] [label string?] [value string?] [box box/c] [ink (listof real?)] [ghost? boolean?])]
          [drawing-view (-> string? (listof real?) element?)]
          [ghost-view (-> string? string? any/c element?)]))

(define box/c (list/c real? real? real? real?))
(define margin 24)
(define (ground! g theme x w h)
  (fill-rounded-rect! g (theme-color theme 'surface) x 0 w h 8)
  (stroke-rounded-rect! g (theme-color theme 'stroke) 1 (+ x 0.5) 0.5 (- w 1) (- h 1) 8))
(define (lowest boxes) (for/fold ([m 0]) ([b (in-list boxes)]) (max m (+ (second b) (fourth b)))))
(define (height-for boxes least) (max least (+ margin (lowest boxes))))

;; ---- in use -----------------------------------------------------------------------------------------

;; boxes: one for each child, in the order in which one reads: (list left top width height). flows: whether each means anything in
;; a narrow window: 'yes, 'scaled for a drawing, or 'no for a line or a frame, which only orders the wide card.
(define-element card-board
  #:properties (properties [boxes '() measure #:contract (listof box/c)]
                           [flows '() measure #:contract (listof (or/c 'yes 'scaled 'no))]
                           [least-height 400 measure #:contract real?])
  #:min-content (lambda (_) 200)
  #:intrinsic (lambda (el) (size board-width (height-for (property el 'boxes) (property el 'least-height))))
  #:layout (lambda (el c)
             (define w (if (constraints-bounded-w? c) (constraints-max-w c) board-width))
             (define boxes (property el 'boxes))
             (define children (element-children el))
             (define h
               (cond
                 [(and (>= w board-width) (andmap fits? children boxes))
                  (define left (floor (/ (- w board-width) 2)))
                  (hash-set! (element-data el) 'ground (cons left board-width))
                  (for ([k (in-list children)] [b (in-list boxes)])
                    (match-define (list x y bw bh) b)
                    (layout-child! k (tight bw bh))
                    (place-child! k (+ left x) y))
                  (height-for boxes (property el 'least-height))]
                 [else
                  (define wide (min w board-width))
                  (define left (floor (/ (- w wide) 2)))
                  (define inner (max 1 (- wide (* 2 16))))
                  (hash-set! (element-data el) 'ground (cons left wide))
                  (for/fold ([y 16]) ([k (in-list children)] [b (in-list boxes)] [flow (in-list (property el 'flows))])
                    (match-define (list _ _ bw bh) b)
                    (case flow
                      [(no) (layout-child! k (tight 0 0)) (place-child! k 0 0) y]
                      [(scaled) (define by (min 1 (/ inner bw))) (layout-child! k (tight (* by bw) (* by bh))) (place-child! k (+ left 16) y) (+ y (* by bh) 12)]
                      [else (define s (layout-child! k (constraints inner inner (min bh (size-h (intrinsic-size k))) +inf.0))) (place-child! k (+ left 16) y) (+ y (size-h s) 12)]))]))
             (constraints-clamp c (size w h)))
  #:paint (lambda (el g w h) (match-define (cons x wide) (hash-ref (element-data el) 'ground (cons 0 w))) (ground! g (element-theme el) x wide h)))
;; A low box is made for one line; one that needs a third more than that has large letters in it.
(define (fits? k b) (or (> (fourth b) 100) (<= (size-h (intrinsic-size k)) (* 4/3 (fourth b)))))

;; ---- what is drawn ----------------------------------------------------------------------------------

(define (ink-path ink sx sy)
  (path (for/list ([p (in-list (points ink))] [i (in-naturals)]) (list (if (= i 0) 'move 'line) (* sx (car p)) (* sy (cdr p))))))
(define (points ink) (match ink [(list* x y more) (cons (cons x y) (points more))] [_ '()]))
(define (draw-drawing! g color what ink w h from)
  (gfx-set-smoothing! g 'smoothed)
  (case what
    [("line") (if (>= w h) (stroke-line! g color 2 0 (/ h 2) w (/ h 2)) (stroke-line! g color 2 (/ w 2) 0 (/ w 2) h))]
    [("box") (stroke-rounded-rect! g color 2 1 1 (- w 2) (- h 2) 4)]
    [("oval")
     (define k 0.5523)
     (define-values (rx ry) (values (/ (- w 2) 2) (/ (- h 2) 2)))
     (define-values (cx cy) (values (/ w 2) (/ h 2)))
     (define (at a b) (list (+ cx (* a rx)) (+ cy (* b ry))))
     (define (curve . ps) (cons 'curve (append* (map (lambda (p) (at (car p) (cdr p))) ps))))
     (stroke-path! g color 2 (path (list (cons 'move (at 1 0)) (curve (cons 1 k) (cons k 1) '(0 . 1)) (curve (cons (- k) 1) (cons -1 k) '(-1 . 0))
                                         (curve (cons -1 (- k)) (cons (- k) -1) '(0 . -1)) (curve (cons k -1) (cons 1 (- k)) '(1 . 0)) '(close))) 0 0)]
    [else (when (>= (length ink) 4)
            (match-define (list iw ih) from)
            (stroke-path! g color 2.5 (ink-path ink (/ w (max 1 iw)) (/ h (max 1 ih))) 0 0 #:cap 'round #:join 'round))])
  (gfx-set-smoothing! g 'aligned))
;; ink: x and y after each other, in a box of the size that it was drawn in, which are its largest
(define (ink-size ink w h)
  (define ps (points ink))
  (if (null? ps) (list w h) (list (apply max (map car ps)) (apply max (map cdr ps)))))
(define-element drawn
  #:properties (properties [what "line" paint] [ink '() paint])
  #:exclude-children? #t
  #:paint (lambda (el g w h) (when (and (> w 0) (> h 0)) (draw-drawing! g (theme-color (element-theme el) 'text) (property el 'what) (property el 'ink) w h (ink-size (property el 'ink) w h)))))
(define (drawing-view what ink) (drawn #:what what #:ink ink))

(define (draw-ghost! g theme label w h)
  (define c (theme-color theme 'accent))
  (fill-rounded-rect! g (color-with-alpha c 0.08) 0 0 w h 6)
  (stroke-path! g c 1.5 (path `((move 1 1) (line ,(- w 1) 1) (line ,(- w 1) ,(- h 1)) (line 1 ,(- h 1)) (close))) 0 0 #:dash '(5 4))
  (define font (theme-type theme 'body))
  (define-values (_ th) (text-size label font))
  (draw-label! g (fit-text label (- w 16) font) 8 (/ (- h th) 2) font (theme-color theme 'accent-text)))
;; Where something would go that is only proposed
(define-element ghost
  #:properties (properties [label "" paint accessibility] [who "" accessibility])
  #:paint (lambda (el g w h) (when (> w 16) (draw-ghost! g (element-theme el) (property el 'label) w h)))
  #:semantics (lambda (el) (semantics #:role 'label #:name (format "Proposed by ~a: ~a" (property el 'who) (property el 'label)))))
(define (ghost-view label who thing) (ghost #:label label #:who who #:presents thing))

;; ---- while it is built ------------------------------------------------------------------------------

;; What is on the card, as data: id, a part's or a proposal's; value: what this card has there; ghost?: only proposed
(struct shape (id what type label value box ink ghost?) #:transparent)
;; What a held press does. kind: 'move, 'size with the sides that go along, 'draw or 'ink. x, y: where it began; box: as it was.
(struct held (kind id x y box sides ink) #:transparent)

(define-element design-board
  #:properties (properties [shapes '() measure paint accessibility #:contract (listof shape?)]
                           [selected #f paint accessibility]
                           [tool #f paint]                                    ; what a press draws, or #f to choose
                           [preview #f paint]                                 ; (cons id box), or (cons 'new box), while a press is held
                           [stroke '() paint]                                 ; the pencil's way so far, in the board's coordinates
                           [thing-of (lambda (_) #f)]                         ; the program's thing for a shape's id, for menus and commands
                           [least-height 400 measure #:contract real?]
                           [on-select void] [on-place void] [on-draw void] [on-remove void] [on-open void])
  #:focusable? #t
  #:repaint-boundary? #t
  #:intrinsic (lambda (el) (size board-width (board-height el)))
  #:min-content (lambda (_) board-width)
  #:layout (lambda (el c) (constraints-clamp c (size (if (constraints-bounded-w? c) (max board-width (constraints-max-w c)) board-width) (board-height el))))
  #:paint (lambda (el g w h) (paint-board el g w h))
  #:hit (lambda (_el _x _y) #t)
  #:cursor (lambda (el x y)
             (cond [(property el 'tool) 'crosshair] [(sides-at el (- x (left-of el)) y) 'crosshair] [(shape-at el (- x (left-of el)) y) 'grab] [else 'default]))
  #:on-event (lambda (el e) (hear el e))
  #:semantics (lambda (el) (semantics #:role 'list #:name "Parts of the card"))
  #:rows (lambda (el)
           (for/list ([s (in-list (property el 'shapes))])
             (match-define (list x y w h) (shape-box s))
             (vnode (shape-id s) 'list-item (shape-words s) #:bounds (rect (+ (left-of el) x) y w h) #:presents ((property el 'thing-of) (shape-id s)) #:states (if (equal? (shape-id s) (property el 'selected)) '(selected) '())
                    #:actions (hasheq 'press (lambda (_) (run-callback! el 'on-select (shape-id s)))))))
  #:active-row (lambda (el) (define s (chosen el)) (and s (shape-id s))))

(define (board-height el) (+ 72 (height-for (map shape-box (property el 'shapes)) (property el 'least-height))))
(define (left-of el) (max 0 (floor (/ (- (rect-w (element-bounds el)) board-width) 2))))
(define (shape-words s)
  (match-define (list x y w h) (shape-box s))
  (define label (shape-label s))
  (format "~a~a~a, ~a from the left, ~a from the top, ~a wide, ~a high" (if (shape-ghost? s) "Proposed: " "") (shape-what s) (if (string=? "" label) "" (string-append " " label)) x y w h))
(define (chosen el) (findf (lambda (s) (equal? (shape-id s) (property el 'selected))) (property el 'shapes)))
(define (box-now el s) (define p (property el 'preview)) (if (and p (equal? (car p) (shape-id s))) (cdr p) (shape-box s)))
(define (in-box? b x y) (match-define (list bx by w h) b) (and (<= bx x (+ bx w)) (<= by y (+ by h))))
;; The one that lies on top. A frame is only its edge, so that what is in it can be reached.
(define (shape-at el x y)
  (for/last ([s (in-list (property el 'shapes))]
             #:when (and (in-box? (shape-box s) x y)
                         (not (and (member (shape-what s) '("box" "oval")) (match-let ([(list bx by w h) (shape-box s)]) (in-box? (list (+ bx 8) (+ by 8) (- w 16) (- h 16)) x y))))))
    s))
;; Which sides a press on a handle takes along: (cons -1 0 or 1, -1 0 or 1)
(define (handles b) (match-define (list x y w h) b) (for*/list ([down '(-1 0 1)] [across '(-1 0 1)] #:unless (= 0 across down)) (list (cons across down) (+ x (* w (/ (add1 across) 2))) (+ y (* h (/ (add1 down) 2))))))
(define (sides-at el x y)
  (define s (chosen el))
  (and s (not (shape-ghost? s)) (for/first ([h (in-list (handles (shape-box s)))] #:when (and (<= (abs (- x (second h))) 6) (<= (abs (- y (third h))) 6))) (first h))))

(define (snap v) (* board-step (round (/ v board-step))))
(define (moved b dx dy) (match-define (list x y w h) b) (list (max 0 (min (- board-width w) (snap (+ x dx)))) (max 0 (snap (+ y dy))) w h))
(define (sized b sides dx dy)
  (match-define (list x y w h) b)
  (define (one at long by side most)
    (case side
      [(-1) (define to (max 0 (min (- (+ at long) board-step) (snap (+ at by))))) (values to (- (+ at long) to))]
      [(1) (values at (max board-step (min (- most at) (snap (+ long by)))))]
      [else (values at long)]))
  (define-values (nx nw) (one x w dx (car sides) board-width))
  (define-values (ny nh) (one y h dy (cdr sides) +inf.0))
  (list nx ny nw nh))
(define (between x0 y0 x1 y1) (define-values (l t) (values (max 0 (snap (min x0 x1))) (max 0 (snap (min y0 y1))))) (list l t (max board-step (- (min board-width (snap (max x0 x1))) l)) (max board-step (- (snap (max y0 y1)) t))))

(define (hear el e)
  (define data (element-data el))
  (define hold (hash-ref data 'held #f))
  (define (let-go!) (hash-remove! data 'held) (set-property! el 'preview #f) (set-property! el 'stroke '()))
  (cond
    [(key-event? e) (and (eq? 'key-down (event-type e)) (on-key el e hold let-go!))]
    [(eq? 'focus (event-type e)) #t]              ; or a card that is higher than its window would jump to its end (rally #743)
    [(not (pointer-event? e)) #f]
    [else
     (define x (- (event-x e) (left-of el)))
     (define y (event-y e))
     (case (event-type e)
       [(pointer-down)
        (cond
          [(not (eq? 'left (pointer-event-button e))) #f]
          [else
           (claim-press! el)
           (define tool (property el 'tool))
           (define sides (and (not tool) (sides-at el x y)))
           (define s (and (not tool) (if sides (chosen el) (shape-at el x y))))
           (cond [(equal? tool "ink") (hash-set! data 'held (held 'ink #f x y #f #f (list (cons x y))))]
                 [tool (hash-set! data 'held (held 'draw 'new x y #f #f '()))]
                 [else (run-callback! el 'on-select (and s (shape-id s)))
                       (when (and s (not (shape-ghost? s))) (hash-set! data 'held (held (if sides 'size 'move) (shape-id s) x y (shape-box s) sides '())))])
           #t])]
       [(pointer-move)
        (when hold
          (define-values (dx dy) (values (- x (held-x hold)) (- y (held-y hold))))
          (define far? (or (property el 'preview) (> (max (abs dx) (abs dy)) 3)))
          (case (held-kind hold)
            [(ink) (hash-set! data 'held (struct-copy held hold [ink (cons (cons x y) (held-ink hold))])) (set-property! el 'stroke (held-ink (hash-ref data 'held)))]
            [(draw) (when far? (set-property! el 'preview (cons 'new (between (held-x hold) (held-y hold) x y))))]
            [(move) (when far? (set-property! el 'preview (cons (held-id hold) (moved (held-box hold) dx dy))))]
            [(size) (set-property! el 'preview (cons (held-id hold) (sized (held-box hold) (held-sides hold) dx dy)))]))
        #f]
       [(pointer-cancel) (when hold (let-go!)) #f]
       [(pointer-up)
        (when hold
          (define p (property el 'preview))
          (let-go!)
          (case (held-kind hold)
            [(ink) (draw-ink! el (reverse (held-ink hold)))]
            [(draw) (run-callback! el 'on-draw (property el 'tool) (if p (cdr p) (list (max 0 (snap (held-x hold))) (max 0 (snap (held-y hold))) #f #f)) '())]
            [else (when (and p (not (equal? (cdr p) (held-box hold)))) (run-callback! el 'on-place (held-id hold) (cdr p)))]))
        #f]
       [(click) (when (and (= 2 (pointer-event-clicks e)) (property el 'selected)) (run-callback! el 'on-open (property el 'selected))) #t]
       [else #f])]))
(define (draw-ink! el ps)
  (when (pair? (cdr ps))
    (define-values (left right) (values (max 0 (apply min (map car ps))) (min board-width (apply max (map car ps)))))
    (define-values (top bottom) (values (max 0 (apply min (map cdr ps))) (apply max (map cdr ps))))
    (define kept (let loop ([ps ps] [last #f]) (cond [(null? ps) '()] [(and last (pair? (cdr ps)) (< (+ (abs (- (caar ps) (car last))) (abs (- (cdar ps) (cdr last)))) 3)) (loop (cdr ps) last)] [else (cons (car ps) (loop (cdr ps) (car ps)))])))
    (run-callback! el 'on-draw "ink" (list left top (- right left) (- bottom top)) (append* (for/list ([p (in-list kept)]) (list (max 0 (- (min board-width (max 0 (car p))) left)) (max 0 (- (cdr p) top))))))))

;; Tab goes from part to part and then on; the arrows move the chosen one, and with Shift they size it.
(define (on-key el e hold let-go!)
  (define s (chosen el))
  (define all (property el 'shapes))
  (define at (and s (index-of all s)))
  (define (place! box) (unless (equal? box (shape-box s)) (run-callback! el 'on-place (shape-id s) box)) #t)
  (define (step dx dy) (and s (not (shape-ghost? s)) (place! (moved (shape-box s) dx dy))))
  (define (grow dx dy) (and s (not (shape-ghost? s)) (place! (sized (shape-box s) '(1 . 1) dx dy))))
  (define (go! i) (and (< -1 i (length all)) (begin (run-callback! el 'on-select (shape-id (list-ref all i))) #t)))
  (define n board-step)
  (match* ((key-event-key e) (key-event-mods e))
    [('escape '()) (cond [hold (let-go!) #t] [s (run-callback! el 'on-select #f) #t] [else #f])]
    [('tab '()) (go! (if at (add1 at) 0))]
    [('tab '(shift)) (and at (go! (sub1 at)))]
    [('left '()) (step (- n) 0)] [('right '()) (step n 0)] [('up '()) (step 0 (- n))] [('down '()) (step 0 n)]
    [('left '(shift)) (grow (- n) 0)] [('right '(shift)) (grow n 0)] [('up '(shift)) (grow 0 (- n))] [('down '(shift)) (grow 0 n)]
    [((or 'delete 'backspace) '()) (and s (not (shape-ghost? s)) (begin (run-callback! el 'on-remove (shape-id s)) #t))]
    [((or 'enter 'return) '()) (and s (begin (run-callback! el 'on-open (shape-id s)) #t))]
    [(_ _) #f]))

(define (paint-board el g w h)
  (define theme (element-theme el))
  (define (color name) (theme-color theme name))
  (define left (left-of el))
  (ground! g theme left board-width h)
  (call-with-translation g left 0
    (lambda ()
      ;; the places that everything keeps to
      (for* ([x (in-range 24 board-width 24)] [y (in-range 24 h 24)]) (fill-rect! g (color 'stroke) x y 1 1))
      (for ([s (in-list (property el 'shapes))])
        (match-define (list x y bw bh) (box-now el s))
        (call-with-translation g x y (lambda () (paint-shape g theme s bw bh))))
      (define s (chosen el))
      (when s
        (define b (box-now el s))
        (match-define (list x y bw bh) b)
        (stroke-rect! g (color 'accent) 2 (- x 1) (- y 1) (+ bw 2) (+ bh 2))
        (unless (shape-ghost? s)
          (for ([at (in-list (handles b))]) (fill-rect! g (color 'surface) (- (second at) 4) (- (third at) 4) 8 8) (stroke-rect! g (color 'accent) 1.5 (- (second at) 4) (- (third at) 4) 8 8))))
      (define p (property el 'preview))
      (when (and p (eq? 'new (car p))) (match-let ([(list x y bw bh) (cdr p)]) (fill-rect! g (color-with-alpha (color 'accent) 0.15) x y bw bh) (stroke-rect! g (color 'accent) 1.5 x y bw bh)))
      (define stroke (property el 'stroke))
      (when (> (length stroke) 1)
        (gfx-set-smoothing! g 'smoothed)
        (stroke-path! g (color 'text) 2.5 (path (for/list ([q (in-list stroke)] [i (in-naturals)]) (list (if (= i 0) 'move 'line) (car q) (cdr q)))) 0 0 #:cap 'round #:join 'round)
        (gfx-set-smoothing! g 'aligned)))))
(define (paint-lines! g t font ink x y width)
  (void (for/fold ([y y]) ([l (in-list (regexp-split #rx"\n" t))])
    (define laid (lay-out-text (list (styled-run (if (string=? "" l) " " l) font ink)) #:width width))
    (draw-text-layout! g laid x y)
    (+ y (text-layout-height laid)))))
(define (paint-shape g theme s w h)
  (define (color name) (theme-color theme name))
  (define body (theme-type theme 'body))
  (define (words! t x y w [ink 'text] [font body]) (when (> w 8) (draw-label! g (fit-text t w font) x y font (color ink))))
  (define (middle t [font body]) (let-values ([(_ th) (text-size t font)]) th))
  (define what (shape-what s))
  (define label (shape-label s))
  (cond
    [(shape-ghost? s) (draw-ghost! g theme label w h)]
    [(equal? what "words") (words! label 0 0 w)]
    [(equal? what "button")                                ; as high as a button is, in the middle of its box
     (define high (min h 24))
     (fill-rounded-rect! g (color 'control) 0 (/ (- h high) 2) w high 6)
     (define-values (tw th) (text-size label body))
     (words! label (max 8 (/ (- w tw) 2)) (/ (- h th) 2) (- w 16))]
    [(and (equal? what "field") (equal? "yes-no" (shape-type s)))
     (define y (/ (- h 16) 2))
     (cond [(equal? "Yes" (shape-value s)) (fill-rounded-rect! g (color 'accent) 4 y 16 16 4) (draw-icon! g 'checkmark 6 (+ y 2) 12 (color 'on-accent))]
           [else (stroke-rounded-rect! g (color 'stroke-strong) 1 4.5 (+ y 0.5) 15 15 4)])
     (words! label 26 (/ (- h (middle label)) 2) (- w 26))]
    [(equal? what "field")
     (words! label 0 0 w 'text-2)
     (define top 20)
     (when (> h (+ top 12))
       (define high (if (equal? "long" (shape-type s)) (- h top) (min 24 (- h top))))
       (case (shape-type s)
         [("formula") (void)]
         [("choice") (fill-rounded-rect! g (color 'control) 0 top w high 6)]
         [else (fill-rounded-rect! g (color 'surface) 0 top w high 6) (stroke-rounded-rect! g (color 'stroke-strong) 1 0.5 (+ top 0.5) (- w 1) (- high 1) 6)])
       (define v (shape-value s))
       (define x (if (equal? "formula" (shape-type s)) 0 8))
       (if (equal? "long" (shape-type s))
           (call-with-clip g 0 top w (- h top 4) (lambda () (paint-lines! g v body (color 'text) x (+ top 8) (max 20 (- w 20)))))
           (words! v x (+ top (/ (- high (middle "x")) 2)) (- w 20))))]
    [else (draw-drawing! g (color 'text) what (shape-ink s) w h (ink-size (shape-ink s) w h))]))
