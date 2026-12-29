#lang racket/base
;; What a diagram draws, from boxes and a look: its parts, and the lines between them (docs/DESIGN.md section 11, "Diagrams"; rally #642).
;; All of it in the diagram's own units, without an element.
;;
;;   (make-box part font detail-font) -> box        a part as it is drawn: how large, and its text laid out
;;   (draw-part-box! g b x y look-of chosen? under? #:text? #t)       look-of: part -> look; without the text where it is too small to read
;;   (route from from-shape to to-shape bends flow lines nudge) -> route     from, to: rects; bends: points between them, or '()
;;   (loop-route from) -> route                     of a part that leads to itself
;;   (draw-route! g r link look ink)  (draw-route-label! g r link look ground)
(require racket/list racket/match racket/math "../../base/geom.rkt" "../../drawing/gfx.rkt" "../../drawing/path.rkt" "../../drawing/color.rkt" "../../drawing/font.rkt"
         "../../drawing/icon.rkt" "../../drawing/look.rkt" "../../drawing/text-layout.rkt" "../../paint-kit/base.rkt" "../../mechanisms/diagram-source.rkt")
(provide (struct-out box) make-box draw-part-box! (struct-out route) route-between loop-route draw-route! draw-route-label! label-room)

(define text-most 190)      ; a label wraps past this width
(define lines-most 4)
(define icon-size 18)

;; w, h: of the whole part; text: of the label, laid out in some ink; the detail is one line
(struct box (part w h text detail detail-w font detail-font tw th dh [laid #:mutable]))   ; laid: (cons ink layout), the text as last drawn
(define (label-in font s ink) (lay-out-text (list (styled-run s font ink)) #:width text-most))
(define (one-line s) (regexp-replace* #px"[\r\n]+" s " "))

(define (make-box p font detail-font)
  (define label (fit-text (one-line (part-label p)) (* (- lines-most 1/2) text-most) font))
  (define text (label-in font label "black"))
  (define detail (and (part-detail p) (fit-text (one-line (part-detail p)) text-most detail-font)))
  (define-values (dw dh) (if detail (text-size detail detail-font) (values 0 0)))
  (define tw (ceiling (apply max 0 (map layout-line-width (text-layout-lines text)))))
  (define th (ceiling (text-layout-height text)))
  (define inner-w (+ (max tw dw) (if (part-icon p) (+ icon-size 8) 0)))
  (define inner-h (max (+ th dh) (if (part-icon p) icon-size 0)))
  (define-values (w h)
    (case (part-shape p)
      [(box) (values (+ inner-w 24) (+ inner-h 16))]
      [(round) (values (+ inner-w 36) (+ inner-h 16))]
      ;; the text's corners are on the outline or inside it
      [(ellipse) (values (+ 12 (* inner-w 1.42)) (+ 8 (* inner-h 1.42)))]
      [else (values (+ 16 (* inner-w 1.5)) (+ 10 (* inner-h 3)))]))
  (box p (max 48 (exact-ceiling w)) (max 32 (exact-ceiling h)) label detail dw font detail-font tw th dh #f))

(define round-part 0.5523)
(define (outline shape x y w h)
  (define-values (cx cy) (values (+ x (/ w 2)) (+ y (/ h 2))))
  (define-values (kx ky) (values (* round-part (/ w 2)) (* round-part (/ h 2))))
  (define-values (r b) (values (+ x w) (+ y h)))
  (path (if (eq? shape 'diamond)
            `((move ,cx ,y) (line ,r ,cy) (line ,cx ,b) (line ,x ,cy) (close))
            `((move ,cx ,y) (curve ,(+ cx kx) ,y ,r ,(- cy ky) ,r ,cy) (curve ,r ,(+ cy ky) ,(+ cx kx) ,b ,cx ,b)
              (curve ,(- cx kx) ,b ,x ,(+ cy ky) ,x ,cy) (curve ,x ,(- cy ky) ,(- cx kx) ,y ,cx ,y) (close)))))
(define (fill-shape! g ink shape radius x y w h)
  (case shape
    [(box) (fill-rounded-rect! g ink x y w h radius)]
    [(round) (fill-rounded-rect! g ink x y w h (/ (min w h) 2))]
    [else (fill-path! g ink (outline shape x y w h) 0 0)]))
(define (stroke-shape! g ink width shape radius x y w h)
  (define in (/ width 2))
  (define-values (x* y* w* h*) (values (+ x in) (+ y in) (- w width) (- h width)))
  (case shape
    [(box) (stroke-rounded-rect! g ink width x* y* w* h* radius)]
    [(round) (stroke-rounded-rect! g ink width x* y* w* h* (/ (min w* h*) 2))]
    [else (stroke-path! g ink width (outline shape x* y* w* h*) 0 0)]))

(define (draw-part-box! g b x y look-of chosen? under? #:text? [text? #t])
  (match-define (box p w h label detail dw font detail-font tw th dh laid) b)
  (define look (look-of 'part))
  (define own (part-color p))
  ;; on a color of the program's: black or white, whichever can be read
  (define ink (if own (if (>= (contrast-ratio (color-over own "white") "white") (contrast-ratio (color-over own "white") "black")) "white" "black") (look-ref look 'foreground)))
  (define radius (or (look-ref look 'radius) 0))
  (define shape (part-shape p))
  (define ground (or own (look-ref look 'background)))
  (when ground (fill-shape! g ground shape radius x y w h))
  (define-values (edge width)
    (cond [chosen? (values (look-ref (look-of 'selected) 'border) 2)]
          [under? (values (look-ref (look-of 'hover) 'border) 1)]
          [else (values (look-ref look 'border) 1)]))
  (when edge (stroke-shape! g edge width shape radius x y w h))
  (when text?
    (define icon (part-icon p))
    (define inner-w (+ (max tw dw) (if icon (+ icon-size 8) 0)))
    (define left (+ x (/ (- w inner-w) 2)))
    (when icon (draw-icon! g icon left (+ y (/ (- h icon-size) 2)) icon-size ink))
    (define text-left (if icon (+ left icon-size 8) left))
    (define text-w (max tw dw))
    (define top (+ y (/ (- h th dh) 2)))
    (define text
      (cond [(and laid (equal? (car laid) ink)) (cdr laid)]
            [else (define l (label-in font label ink)) (set-box-laid! b (cons ink l)) l]))
    (for ([l (in-list (text-layout-lines text))] [i (in-naturals)])
      (define lx (if icon text-left (+ text-left (/ (- text-w (layout-line-width l)) 2))))
      (draw-text-layout-line! g text i (- lx (layout-line-x l)) (+ top (layout-line-top l))))
    (when detail
      (draw-label! g detail (if icon text-left (+ text-left (/ (- text-w dw) 2))) (+ top th) detail-font
                   (if own ink (look-ref (look-of 'detail) 'foreground))))))

;; ---- lines -----------------------------------------------------------------------------------------------
;; path: what is stroked; end, towards: where the arrow's point is, and the way it points (a unit vector); middle: where a label goes;
;; bounds: of all of it, without the label
(struct route (path end towards middle bounds))

(define (box-of points)
  (define-values (xs ys) (values (map car points) (map cdr points)))
  (define-values (x y) (values (apply min xs) (apply min ys)))
  (rect (- x 8) (- y 8) (+ 16 (- (apply max xs) x)) (+ 16 (- (apply max ys) y))))
(define (centre r) (values (+ (rect-x r) (/ (rect-w r) 2)) (+ (rect-y r) (/ (rect-h r) 2))))

(define (route-between from from-shape to to-shape bends flow lines nudge)
  ;; as if everything flowed down: (across along), and back
  (define-values (in out)
    (case flow
      [(down) (values (lambda (x y) (values x y)) cons)]
      [(up) (values (lambda (x y) (values x (- y))) (lambda (a l) (cons a (- l))))]
      [(right) (values (lambda (x y) (values y x)) (lambda (a l) (cons l a)))]
      [else (values (lambda (x y) (values y (- x))) (lambda (a l) (cons (- l) a)))]))
  (define (spread r)                                                   ; -> middle across, start and end along, half the width across
    (define-values (a0 l0) (in (rect-x r) (rect-y r))) (define-values (a1 l1) (in (rect-right r) (rect-bottom r)))
    (values (/ (+ a0 a1) 2) (min l0 l1) (max l0 l1) (/ (abs (- a1 a0)) 2)))
  (define-values (fa f0 f1 f-half) (spread from))
  (define-values (ta t0 t1 t-half) (spread to))
  (define shift (max (- (/ (min f-half t-half) 2)) (min (/ (min f-half t-half) 2) nudge)))
  (define way (cond [(>= t0 (+ f1 12)) 1] [(>= f0 (+ t1 12)) -1] [else 0]))
  (cond
    [(zero? way) (straight from from-shape to to-shape nudge)]
    [else
     ;; two that are almost under each other get a straight line, not one with a step of a few units
     (define across (if (and (null? bends) (<= (abs (- fa ta)) 6)) ta fa))
     (define start (cons (+ across shift) (if (> way 0) f1 f0)))
     (define end (cons (+ ta shift) (if (> way 0) t0 t1)))
     (define between (for/list ([p (in-list bends)]) (define-values (a l) (in (car p) (cdr p))) (cons (+ a shift) l)))
     (define stops (append (list start) between (list end)))
     (define (point verb . ps) (cons verb (append* (for/list ([p (in-list ps)]) (define q (out (car p) (cdr p))) (list (car q) (cdr q))))))
     (define steps
       (cons (point 'move start)
             (append*
              (for/list ([p (in-list stops)] [q (in-list (cdr stops))])
                (define half (/ (+ (cdr p) (cdr q)) 2))
                (cond [(= (car p) (car q)) (list (point 'line q))]
                      [(eq? lines 'square) (list (point 'line (cons (car p) half)) (point 'line (cons (car q) half)) (point 'line q))]
                      [else (list (point 'curve (cons (car p) half) (cons (car q) half) q))])))))
     (define middle
       (cond [(pair? between) (list-ref between (quotient (length between) 2))]
             [(eq? lines 'square) (cons (car end) (/ (+ (* 1/4 (cdr start)) (* 3/4 (cdr end))) 1))]
             [else (cons (/ (+ (car start) (car end)) 2) (/ (+ (cdr start) (cdr end)) 2))]))
     (route (path steps) (out (car end) (cdr end)) (out 0 way) (out (car middle) (cdr middle)) (box-of (map (lambda (p) (out (car p) (cdr p))) stops)))]))

;; From border to border on the line between the middles
(define (straight from from-shape to to-shape nudge)
  (define-values (fx fy) (centre from)) (define-values (tx ty) (centre to))
  (define-values (dx dy) (values (- tx fx) (- ty fy)))
  (define len (max 1e-6 (sqrt (+ (* dx dx) (* dy dy)))))
  (define-values (ux uy) (values (/ dx len) (/ dy len)))
  (define-values (sx sy) (values (* -1 uy nudge) (* ux nudge)))        ; to the side, for the second line between the same two
  (define (reach r shape)
    (define-values (hw hh) (values (/ (rect-w r) 2) (/ (rect-h r) 2)))
    (define-values (a b) (values (/ (abs ux) hw) (/ (abs uy) hh)))
    (/ 1 (max 1e-6 (case shape [(ellipse) (sqrt (+ (* a a) (* b b)))] [(diamond) (+ a b)] [else (max a b)]))))
  (define-values (from-at to-at) (values (reach from from-shape) (- len (reach to to-shape))))
  (define start (cons (+ fx sx (* ux from-at)) (+ fy sy (* uy from-at))))
  ;; parts that lie on each other leave no room for a line
  (define end (if (> to-at from-at) (cons (+ fx sx (* ux to-at)) (+ fy sy (* uy to-at))) start))
  (route (path `((move ,(car start) ,(cdr start)) (line ,(car end) ,(cdr end)))) end (cons ux uy)
         (cons (/ (+ (car start) (car end)) 2) (/ (+ (cdr start) (cdr end)) 2)) (box-of (list start end))))

(define (loop-route r)
  (define-values (x y) (values (rect-right r) (+ (rect-y r) (/ (rect-h r) 2))))
  (route (path `((move ,x ,(- y 7)) (curve ,(+ x 26) ,(- y 20) ,(+ x 26) ,(+ y 20) ,x ,(+ y 7)))) (cons x (+ y 7)) (cons -0.9 -0.44)
         (cons (+ x 22) y) (rect (- x 4) (- y 24) 32 48)))

(define arrow-length 8)
(define arrow-half 4)
(define (draw-route! g r l ink width)
  (stroke-path! g ink width (route-path r) 0 0 #:dash (and (link-dashed? l) '(5 4)))
  (when (link-arrow? l)
    (match-define (cons x y) (route-end r)) (match-define (cons ux uy) (route-towards r))
    (define-values (bx by) (values (- x (* arrow-length ux)) (- y (* arrow-length uy))))
    (fill-path! g ink (path `((move ,x ,y) (line ,(- bx (* arrow-half uy)) ,(+ by (* arrow-half ux)))
                              (line ,(+ bx (* arrow-half uy)) ,(- by (* arrow-half ux))) (close)))
                0 0)))

(define label-most 160)
(define (label-of l font) (fit-text (one-line (link-label l)) label-most font))
;; How wide and high the widest and highest label of these lines is
(define (label-room links font)
  (for/fold ([w 0] [h 0]) ([l (in-vector links)] #:when (link-label l))
    (define-values (tw th) (text-size (label-of l font) font))
    (values (max w tw) (max h th))))
(define (draw-route-label! g r l font ink ground)
  (define s (label-of l font))
  (define-values (w h) (text-size s font))
  (define-values (x y) (values (- (car (route-middle r)) (/ w 2)) (- (cdr (route-middle r)) (/ h 2))))
  (when ground (fill-rect! g ground (- x 4) y (+ w 8) h))
  (draw-label! g s x y font ink))
