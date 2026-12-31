#lang racket/base
;; A display list (gfx.rkt) as the words the Skia library draws it by (layer 0); native/rally-skia/src/frame.rs says what they
;; are.
;;
;;   (make-words)              an empty buffer of them, a words?. #:photos?: whether photos are put as their files
;;                             #:numbers: for a page of a PDF, the number that each part of the document has in it, and #f for what has no parts
;;   (words-count ws)          how many it holds; (words-data ws) the f64vector they are at the start of
;;   (path-words p)            the words of a path's steps, for the library's functions about paths
;;   (put-clear! ws r)         makes a rectangle transparent
;;   (put-blank! ws w h transparent?)   what a new frame of w x h points begins with: clear, or white when nothing can be seen through it
;;   (put-list! ws ops)        draws a list. The words name shaped text and pictures by ids that are good while ops is held
(require "../../base/contract.rkt" racket/flonum racket/list (only-in racket/math pi) ffi/vector
         "../color.rkt" "../oklab.rkt" "../effect.rkt" "../../base/geom.rkt" "../paint.rkt" "../path.rkt" "../picture.rkt" (submod "../picture.rkt" stored)
         "../shaped-text.rkt" "../page-structure.rkt" "library.rkt" "kept.rkt" "text.rkt" (only-in ffi/unsafe memcpy _double void/reference-sink) (only-in racket/unsafe/ops unsafe-f64vector-set!))
(provide (contract-out
          [words? (-> any/c boolean?)]
          [make-words (->* () ((or/c #f (hash/c part? exact-positive-integer? #:flat? #t)) #:photos? any/c) words?)]
          [words-count (-> words? exact-nonnegative-integer?)]
          [words-data (-> words? f64vector?)]
          [path-words (-> drawing-path? f64vector?)]
          [put-clear! (-> words? rect? void?)]
          [put-blank! (-> words? real? real? boolean? void?)]
          [put-list! (-> words? list? void?)]))

;; now: the number of the part that is being put
(struct words (data count [numbers #:auto] [now #:auto] [photos? #:auto]) #:mutable #:auto-value #f #:constructor-name new-words)
(define (make-words [numbers #f] #:photos? [photos? #f])
  (define ws (new-words (make-f64vector 1024) 0))
  (set-words-numbers! ws numbers) (set-words-now! ws 0) (set-words-photos?! ws photos?)
  ws)
(define (put-word! ws v)
  (define n (words-count ws))
  (define data
    (let ([data (words-data ws)])
      (cond
        [(< n (f64vector-length data)) data]
        [else
         (define larger (make-f64vector (* 2 n)))
         (memcpy (f64vector->cpointer larger) (f64vector->cpointer data) n _double)
         (set-words-data! ws larger)
         larger])))
  (unsafe-f64vector-set! data n (if (flonum? v) v (real->double-flonum v)))     ; n is less than its length: a table is 16,000 words a frame
  (set-words-count! ws (add1 n)))
(define-syntax-rule (put! ws v ...) (begin (put-word! ws v) ...))
;; all of an flvector: a picture of points has some hundred thousand numbers
(define (put-numbers! ws v)
  (define n (words-count ws)) (define all (+ n (flvector-length v)))
  (when (> all (f64vector-length (words-data ws)))
    (define larger (make-f64vector (* 2 all)))
    (memcpy (f64vector->cpointer larger) (f64vector->cpointer (words-data ws)) n _double)
    (set-words-data! ws larger))
  (define data (words-data ws))
  (for ([x (in-flvector v)] [i (in-naturals n)]) (unsafe-f64vector-set! data i x))      ; there is room up to all
  (set-words-count! ws all))
;; the fields of op from the i-th on, all numbers
(define (put-fields! ws op i) (for ([v (in-vector op i)]) (put-word! ws v)))

(define (put-clear! ws r) (put! ws 16 (rect-x r) (rect-y r) (rect-w r) (rect-h r)))
(define (put-blank! ws w h transparent?)
  (if transparent? (put-clear! ws (rect 0 0 w h)) (put-list! ws (list (vector 'fill-rect "white" 0 0 w h)))))

(define (put-list! ws ops)
  (for ([op (in-list ops)])
    (define (at i) (vector-ref op i))
    (case (at 0)
      [(fill-rect) (put! ws 1) (put-paint! ws (at 1) (at 2) (at 3) (at 4) (at 5)) (put-fields! ws op 2)]
      [(fill-rounded-rect)
       (put! ws 2)
       (put-paint! ws (at 1) (at 2) (at 3) (at 4) (at 5))
       (put! ws (at 2) (at 3) (at 4) (at 5) (corner (at 6) (at 4) (at 5)))]
      [(stroke-line)
       (define pen (pen-of op 7))
       (put! ws (if pen 21 3) 0 (color-word (at 1)) (at 2) (at 3) (at 4) (at 5) (at 6))
       (when pen (put-pen! ws pen))]
      [(stroke-rect) (put! ws 4) (put-outline-paint! ws op) (put-fields! ws op 2)]
      [(stroke-rounded-rect)
       (put! ws 5)
       (put-outline-paint! ws op)
       (put! ws (at 2) (at 3) (at 4) (at 5) (at 6) (corner (at 7) (at 5) (at 6)))]
      [(fill-path) (put-path! ws (at 1) (outline-of (at 2)) (at 3) (at 4))]
      [(stroke-path) (put-stroke-path! ws (at 1) (at 2) (outline-of (at 3)) (at 4) (at 5) (pen-of op 6))]
      [(clip-path)
       (define o (outline-of (at 1)))
       (put! ws 19 (at 2) (at 3) (length (outline-words o)))
       (for ([v (in-list (outline-words o))]) (put-word! ws v))
       (put-group! ws (at 4))]
      [(transform) (put! ws 20 (at 1) (at 2) (at 3) (at 4) (at 5)) (put-group! ws (at 6))]
      [(text)
       (define text (at 1))
       (unless (eq? (shaped-text-engine text) engine)
         (raise-arguments-error 'skia "text that another drawing backend shaped; a backend is chosen before the first text"
                                "shaped by" (shaped-text-engine text)))
       (put! ws 7 (handle-id (shaped-text-handle text)) (or (at 2) -1) (at 3) (at 4) (if (at 5) (color-word (at 5)) #xFF000000))]
      [(points)
       (put! ws 27 (if (eq? (at 1) 'square) 1 0) (at 2) (color-word (at 3)) (quotient (flvector-length (at 4)) 2))
       (put-numbers! ws (at 4))]
      [(triangles)
       (put! ws 28 (flvector-length (at 2)))
       (put-numbers! ws (at 1))
       (put-numbers! ws (at 2))
       (put! ws (if (at 3) (flvector-length (at 3)) 0))
       (when (at 3) (put-numbers! ws (at 3)))]
      [(image)
       (define p (at 1))
       (define-values (w h) (picture-size p))
       (define part (or (at 4) (list 0 0 w h)))
       (define size (or (at 5) (cons (third part) (fourth part))))
       (put-picture! ws p (at 2) (at 3) (car size) (cdr size) part)]
      [(image-scaled)
       (define-values (w h) (picture-size (at 1)))
       (put-picture! ws (at 1) (at 2) (at 3) (at 4) (at 5) (list 0 0 w h))]
      [(smoothing) (put! ws 15 (case (at 1) [(aligned) 0] [(smoothed) 1] [else 2]))]
      [(shadow)
       (when (and (> (at 4) 0) (> (at 5) 0))
         (for ([s (in-list (reverse (at 1)))])
           (put! ws 8 (color-word (shadow-color s)) (shadow-x s) (shadow-y s) (shadow-blur s) (shadow-spread s))
           (put-fields! ws op 2)))]
      [(glass)
       (put! ws 14 (at 1) (at 2) (at 3) (at 4) (at 5) (at 6) (at 7) (color-word (at 8)))]
      [(clear) (put! ws 16 (at 1) (at 2) (at 3) (at 4))]
      [(clip) (put! ws 9 (at 1) (at 2) (at 3) (at 4)) (put-group! ws (at 5))]
      [(translate) (put! ws 10 (at 1) (at 2)) (put-group! ws (at 3))]
      [(opacity)
       (cond [(zero? (at 1)) (void)]
             ;; no need of a picture of its own
             [(= (at 1) 1) (put! ws 10 0 0) (put-group! ws (at 6))]
             [else (put! ws 11 (at 1) (at 2) (at 3) (at 4) (at 5)) (put-group! ws (at 6))])]
      [(blend) (put! ws 30 (index-of blend-modes (at 1)) (at 2) (at 3) (at 4) (at 5)) (put-group! ws (at 6))]
      [(corners)
       (put! ws 29 (at 1) (at 2) (at 3) (at 4))
       (for ([i (in-range 5 9)]) (put! ws (car (at i)) (cdr (at i))))
       (put-group! ws (at 9))]
      [(mask)
       (put! ws 23 (if (eq? (at 1) 'lightness) 1 0) (at 2) (at 3) (at 4) (at 5))
       (put-counted! ws (at 6))
       (put-group! ws (at 7))]
      [(part)
       (define numbers (words-numbers ws)) (define before (words-now ws)) (define p (at 1))
       (cond
         [numbers
          (define n (if (eq? p 'decoration) -1 (hash-ref numbers p)))
          (set-words-now! ws n)
          (put! ws 24 n)
          (put-list! ws (at 2))
          (set-words-now! ws before)
          (put! ws 24 before)]
         [else (put-list! ws (at 2))])]
      [(letters) (put-letters! ws (at 1) (at 2))]
      [(link)
       (when (words-numbers ws)
         (define address (string->bytes/utf-8 (at 5)))
         (put! ws 26 (at 1) (at 2) (at 3) (at 4) (bytes-length address))
         (for ([b (in-bytes address)]) (put-word! ws b)))]
      [(layer)
       (define keeper (at 1))
       (put! ws 17 (if keeper (layer-id keeper) 0) (at 2) (at 5) (at 6) (at 7) (at 8))
       (for ([v (in-vector (or (at 4) #(1 0 0 1 0 0)))]) (put-word! ws v))
       (put! ws (length (at 3)))
       (for ([f (in-list (at 3))]) (put-filter! ws f))
       (put-counted! ws (at 9))]
      [else (raise-argument-error 'put-list! "a display-list operation" op)])))
;; Each text of the list, with what its letters belong to before it: at bytes of the text, as the library counts.
(define (put-letters! ws parts ops)
  (define numbers (words-numbers ws))
  (for ([op (in-list ops)])
    (when (and numbers (eq? (vector-ref op 0) 'text))
      (define string (apply string-append (map styled-run-text (shaped-text-runs (vector-ref op 1)))))
      (put! ws 25 (words-now ws) (length parts))
      (for ([p (in-list parts)])
        (put! ws (string-utf-8-length string 0 (min (car p) (string-length string))) (if (cdr p) (hash-ref numbers (cdr p)) (words-now ws)))))
    (put-list! ws (list op))))
;; how many words a list takes, known once they are there, and those
(define (put-counted! ws ops)
  (define count-at (words-count ws))
  (put! ws 0)
  (put-list! ws ops)
  (f64vector-set! (words-data ws) count-at (->fl (- (words-count ws) count-at 1))))
(define (put-filter! ws f)
  (cond [(blur-filter? f) (put! ws 1 (blur-filter-sigma f))]
        [(saturate-filter? f) (put! ws 2 (saturate-filter-amount f))]
        [(tint-filter? f)
         (define c (parse-color (tint-filter-color f)))
         (put! ws 3 (color-word (rgba (rgba-red c) (rgba-green c) (rgba-blue c) (* (tint-filter-amount f) (rgba-alpha c)))))]
        [else (put! ws 4 (fade-filter-opacity f))]))
;; the library's id for the picture that a keeper stands for, good while the keeper is held
(define layers (make-ephemeron-hasheq))
(define (layer-id keeper) (kept-id (hash-ref! layers keeper (lambda () (keep (rs-layer))))))
(define (put-group! ws ops)
  (put-list! ws ops)
  (put! ws 12))

;; a radius below 0 is a part of the shorter side, as racket/draw has it
(define (corner radius w h) (if (negative? radius) (* (- radius) (min w h)) radius))

;; A paint, over the box of the shape it fills.
(define (put-paint! ws paint x y w h)
  ;; a point as the gradient says it, on the surface
  (define (place p) (if (eq? (gradient-units paint) 'surface) (values (car p) (cdr p)) (values (+ x (* w (car p))) (+ y (* h (cdr p))))))
  (define (spread) (case (gradient-spread paint) [(pad) 0] [(repeat) 1] [else 2]))
  (cond
    [(and (linear-gradient? paint) (linear-gradient-to paint))
     (define-values (x0 y0) (place (linear-gradient-from paint)))
     (define-values (x1 y1) (place (linear-gradient-to paint)))
     (put! ws 3 x0 y0 x1 y1 (spread))
     (put-stops! ws paint)]
    [(linear-gradient? paint)
     (define from (linear-gradient-from paint))
     (define-values (x0 dx)
       (case from [(left top-left bottom-left) (values x w)] [(right top-right bottom-right) (values (+ x w) (- w))] [else (values x 0)]))
     (define-values (y0 dy)
       (case from [(top top-left top-right) (values y h)] [(bottom bottom-left bottom-right) (values (+ y h) (- h))] [else (values y 0)]))
     (define across (sqrt (+ (* dx dx) (* dy dy))))
     (define part (if (and (linear-gradient-length paint) (> across 0)) (/ (linear-gradient-length paint) across) 1))
     (define goes-on? (not (eq? (gradient-spread paint) 'pad)))
     (put! ws (if goes-on? 3 1) x0 y0 (+ x0 (* part dx)) (+ y0 (* part dy)))
     (when goes-on? (put! ws (spread)))
     (put-stops! ws paint)]
    [(radial-gradient? paint)
     (define radius (radial-gradient-radius paint))
     (define focus (radial-gradient-focus paint))
     (define-values (cx cy) (place (radial-gradient-center paint)))
     (define-values (rx ry)
       (cond [(eq? (gradient-units paint) 'surface) (if (pair? radius) (values (car radius) (cdr radius)) (values radius radius))]
             [(pair? radius) (values (* w (car radius)) (* h (cdr radius)))]
             [else (values (* (max w h) radius) (* (max w h) radius))]))
     (cond
       [(or focus (pair? radius) (not (eq? (gradient-spread paint) 'pad)))
        (define turn (radial-gradient-rotation paint))
        (define-values (fx fy) (if (and focus (> rx 0) (> ry 0)) (let-values ([(x y) (place focus)]) (in-circle (- x cx) (- y cy) rx ry turn)) (values 0 0)))
        (put! ws 4 cx cy rx ry turn fx fy (spread))]
       [else (put! ws 2 cx cy rx)])
     (put-stops! ws paint)]
    [(sweep-gradient? paint)
     (define-values (cx cy) (place (sweep-gradient-center paint)))
     (put! ws 5 cx cy (sweep-gradient-rotation paint))
     (put-stops! ws paint)]
    [else (put! ws 0 (color-word paint))]))
;; A place dx, dy from an oval's middle as one in a circle of radius 1. One outside is moved to just inside its edge, as browsers do: at the edge
;; and past it there are places that none of the rings goes through.
(define (in-circle dx dy rx ry degrees)
  (define a (* degrees (/ pi 180)))
  (define fx (/ (+ (* (cos a) dx) (* (sin a) dy)) rx))
  (define fy (/ (- (* (cos a) dy) (* (sin a) dx)) ry))
  (define far (/ (sqrt (+ (* fx fx) (* fy fy))) 0.99))
  (if (> far 1) (values (/ fx far) (/ fy far)) (values fx fy)))
;; the stops of gradients that mix as colours look, kept while the gradients are
(define mixed (make-weak-hasheq))
(define (put-stops! ws gradient)
  (define stops (if (eq? (gradient-mix gradient) 'oklab) (hash-ref! mixed gradient (lambda () (oklab-stops (gradient-stops gradient)))) (gradient-stops gradient)))
  (put! ws (length stops))
  (for ([s (in-list stops)]) (put! ws (car s) (color-word (cdr s)))))
;; an outline's paint runs over the box round all of it
(define (put-outline-paint! ws op)
  (define width (vector-ref op 2)) (define half (/ width 2))
  (put-paint! ws (vector-ref op 1) (- (vector-ref op 3) half) (- (vector-ref op 4) half) (+ (vector-ref op 5) width) (+ (vector-ref op 6) width)))

;; A path's words, and the box round its points. Kept while the path is.
(struct outline (words x y w h))
(define outlines (make-weak-hasheq))
(define (outline-of path) (hash-ref! outlines path (lambda () (make-outline (path-steps path) (path-rule path)))))
(define (make-outline steps rule)
  (define ends (for/list ([s (in-list steps)] #:unless (eq? (car s) 'close)) (cdr s)))
  (define-values (xs ys)
    (for*/fold ([xs '()] [ys '()]) ([ns (in-list ends)] [i (in-range 0 (length ns) 2)]) (values (cons (list-ref ns i) xs) (cons (list-ref ns (add1 i)) ys))))
  (define (span vs) (if (null? vs) (values 0 0) (values (apply min vs) (- (apply max vs) (apply min vs)))))
  (define-values (x w) (span xs)) (define-values (y h) (span ys))
  (outline (append* (if (eq? rule 'evenodd) '(4) '()) (for/list ([s (in-list steps)]) (cons (case (car s) [(move) 0] [(line) 1] [(curve) 2] [else 3]) (cdr s)))) x y w h))
(define (path-words p) (list->f64vector (map real->double-flonum (outline-words (outline-of p)))))
(define (put-path! ws paint o dx dy)
  (put! ws 6)
  (put-paint! ws paint (+ dx (outline-x o)) (+ dy (outline-y o)) (outline-w o) (outline-h o))
  (put! ws dx dy (length (outline-words o)))
  (for ([v (in-list (outline-words o))]) (put-word! ws v)))
;; The pen that a stroke has after its other fields, or #f.
(define (pen-of op i) (and (< i (vector-length op)) (vector-ref op i)))
(define (put-pen! ws p)
  (define dash (or (pen-dash p) '()))
  (put! ws (case (pen-cap p) [(butt) 0] [(round) 1] [else 2]) (case (pen-join p) [(miter) 0] [(round) 1] [else 2]) (pen-miter-limit p) (pen-offset p)
        (length dash))
  (for ([v (in-list dash)]) (put-word! ws v)))
(define (put-stroke-path! ws paint width o dx dy pen)
  (define half (/ width 2))
  (put! ws (if pen 22 18))
  (put-paint! ws paint (+ dx (outline-x o) (- half)) (+ dy (outline-y o) (- half)) (+ (outline-w o) width) (+ (outline-h o) width))
  (put! ws width)
  (when pen (put-pen! ws pen))
  (put! ws dx dy (length (outline-words o)))
  (for ([v (in-list (outline-words o))]) (put-word! ws v)))

;; The library's copy of a picture, by what has its pixels. Kept while that is. A large picture has no other (rally #675): its own bytes go,
;; and who asks for them has them read back. A small one keeps them, since it costs little, and two of them are soon compared.
(define pictures (make-ephemeron-hasheq))       ; in a weak table the copy would outlive the picture by a collection
(define small (* 64 1024))
(define (picture-id p) (kept-id (hash-ref! pictures (picture-held p) (lambda () (copy-of p)))))
(define (copy-of p)
  (define wide (picture-wide p)) (define high (picture-high p))
  (define size (* 4 wide high))
  (define copy (keep (rs-image (picture-stored p) wide high) size))
  (when (> size small) (hold-elsewhere! p (lambda () (read-back copy wide high))))
  copy)
;; A photo's, for a page of a PDF: the file it was read from (rally #763).
(define photos (make-ephemeron-hasheq))
(define (photo-id p)
  (define copy
    (hash-ref! photos (picture-held p)
      (lambda ()
        (define file (picture-file p))
        (define id (rs-photo (if (eq? file 'apart) (rs-encode (picture-stored p) (picture-wide p) (picture-high p) #t) file)))
        (and (positive? id) (keep id)))))
  (if copy (kept-id copy) (picture-id p)))
;; Drawn pixel for pixel on nothing, a picture is its own pixels again.
(define (read-back copy wide high)
  (define stored (make-bytes (* 4 wide high)))
  (define words (f64vector 13.0 (->fl (kept-id copy)) 0.0 0.0 (->fl wide) (->fl high) 0.0 0.0 (->fl wide) (->fl high)))
  (rs-paint stored wide high (* 4 wide) 1.0 words (f64vector-length words))
  (void/reference-sink copy)
  stored)
;; part: of the picture, in its own units
(define (put-picture! ws p x y w h part)
  (put! ws 13 (if (and (words-photos? ws) (picture-file p)) (photo-id p) (picture-id p)) x y w h)
  (for ([v (in-list part)]) (put-word! ws (* v (picture-scale p)))))
