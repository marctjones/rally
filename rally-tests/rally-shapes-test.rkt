#lang racket/base
;; More of what Skia can do, for programs: paths joined and asked, many points, triangles in colours, a picture seen from the side, colours that
;; meet those under them, and gradients round a point or mixed as colours look.
(require "temp.rkt" "missing.rkt" rackunit racket/file racket/flonum racket/list racket/match racket/system
         "../rally/draw.rkt" (only-in "../rally/element.rkt" interpolate mixable?) (submod "../rally/private/drawing/gfx.rkt" recording)
         "../rally/private/drawing/display-difference.rkt" "../rally/private/drawing/oklab.rkt" (only-in "../rally/private/drawing/fonts.rkt" ensure-inter!))

(void (ensure-inter!))
(define (square a b) (path `((move ,a ,a) (line ,b ,a) (line ,b ,b) (line ,a ,b) (close))))
(define ramp '((0 . "red") (1 . "blue")))
(define (drawn w h draw #:scale [scale 1])
  (render-picture w h #:scale scale (lambda (g) (gfx-set-smoothing! g 'smoothed) (fill-rect! g "white" 0 0 w h) (draw g))))
(define (pixel p x y)
  (define-values (w _h bs) (picture-pixels p))
  (define i (* 4 (+ x (* y w))))
  (bytes->list (subbytes bs i (+ i 3))))
(define white '(255 255 255)) (define red '(255 0 0))
(define-check (check-near a b by) (unless (<= (abs (- a b)) by) (fail-check (format "~a is not near ~a" a b))))
(define-check (check-colour a b by) (unless (andmap (lambda (x y) (<= (abs (- x y)) by)) a b) (fail-check (format "~a is not near ~a" a b))))

(test-case "paths joined"
  (define-values (a b) (values (square 0 60) (square 40 100)))
  (define (in p) (for/list ([at '(20 50 80)]) (path-contains? p at at)))
  (check-equal? (in (path-union a b)) '(#t #t #t))
  (check-equal? (in (path-intersect a b)) '(#f #t #f))
  (check-equal? (in (path-subtract a b)) '(#t #f #f))
  (check-equal? (in (path-subtract a b (square 10 30))) '(#f #f #f) "any number of them")
  (check-equal? (path-union a) a)
  (check-equal? (path-steps (path-intersect (square 0 10) (square 20 30))) '())
  (define ring (path-subtract (square 0 90) (square 30 60)))
  (check-equal? (map (lambda (at) (path-contains? ring at at)) '(15 45 75)) '(#t #f #t) "a hole stays a hole")
  (check-true (drawing-path? (path (path-steps ring) #:rule (path-rule ring))))
  (check-equal? (pixel (drawn 90 90 (lambda (g) (fill-path! g "red" ring 0 0))) 45 45) white)
  (check-exn #rx"path-union" (lambda () (path-union a 5))))

(test-case "how long a path is, and places along it"
  (check-equal? (path-length (square 0 60)) 240.0)
  (check-equal? (path-length (path '())) 0.0)
  (define (at p d) (call-with-values (lambda () (path-point p d)) list))
  (check-equal? (at (square 0 60) 90) '(60.0 30.0 90.0))
  (check-equal? (at (path '((move 0 0) (line 10 0))) -5) '(0.0 0.0 0.0))
  (check-equal? (at (path '((move 0 0) (line 10 0) (move 0 50) (line 0 20))) 99) '(0.0 20.0 -90.0))
  (define arc (path '((move 0 100) (curve 0 45 45 0 100 0))))
  (match-define (list x y degrees) (at arc (/ (path-length arc) 2)))
  (check-near x y 0.1)
  (check-near degrees -45 0.5))

(test-case "many points, and what they are drawn by"
  (define places (for*/flvector ([y (in-range 10)] [x (in-range 10)] [v (in-list (list (+ 5.0 (* 10 x)) (+ 5.0 (* 10 y))))]) v))
  (define p (drawn 100 100 (lambda (g) (draw-points! g "red" 6 places))))
  (check-equal? (map (lambda (at) (pixel p at at)) '(5 95 0 10)) (list red red white white))
  (define squares (drawn 100 100 (lambda (g) (draw-points! g "red" 6 places #:shape 'square))))
  (check-equal? (pixel squares 3 3) red)
  (check-not-equal? (pixel p 2 2) red "a dot has no corners")
  (define g (make-gfx 10 10 1))
  (draw-points! g "red" 2 places)
  (flvector-set! places 0 50.0)
  (check-equal? (flvector-ref (vector-ref (car (recorded g)) 4) 0) 5.0 "the places are copied")
  (check-exn exn:fail:contract? (lambda () (draw-points! g "red" 2 (flvector 1.0)))))

(test-case "triangles in the colours of their corners"
  (define places (flvector 0.0 0.0 100.0 0.0 100.0 100.0 0.0 100.0))
  (define colours (vector "red" "blue" "blue" "red"))
  (define p (drawn 100 100 (lambda (g) (draw-triangles! g places colours (vector 0 1 2 0 2 3)))))
  (check-colour (pixel p 1 50) red 6)
  (check-colour (pixel p 50 30) '(128 0 128) 6)
  (define one (drawn 100 100 (lambda (g) (draw-triangles! g (flvector 0.0 0.0 90.0 0.0 0.0 90.0) (vector "red" "red" "red")))))
  (check-equal? (list (pixel one 20 20) (pixel one 80 80)) (list red white))
  (define g (make-gfx 10 10 1))
  (for ([bad (list (lambda () (draw-triangles! g places (vector "red"))) (lambda () (draw-triangles! g places colours)) (lambda () (draw-triangles! g places colours (vector 0 1 4))))])
    (check-exn #rx"draw-triangles!: " bad)))

(test-case "a picture with its corners elsewhere"
  (define (seen a b c d) (drawn 200 120 (lambda (g) (call-with-corners g 0 0 100 100 a b c d (lambda () (fill-rect! g "red" 0 0 50 100) (fill-rect! g "blue" 50 0 500 100))))))
  (define flat (seen '(20 . 10) '(120 . 10) '(120 . 110) '(20 . 110)))
  (check-equal? (map (lambda (x) (pixel flat x 50)) '(10 40 100 130)) (list white red '(0 0 255) white))
  (define near-left (seen '(0 . 0) '(200 . 30) '(200 . 90) '(0 . 120)))
  (check-equal? (map (lambda (x) (pixel near-left x 60)) '(110 150)) (list red '(0 0 255)) "the middle of the box is right of the middle of its picture")
  (define flattened (seen '(0 . 0) '(9 . 0) '(20 . 0) '(30 . 0)))
  (check-equal? (pixel flattened 10 0) white))

(test-case "colours that meet those under them"
  (define (under mode) (pixel (drawn 40 40 (lambda (g) (fill-rect! g "#808080" 0 0 40 40) (call-with-blend g mode 5 5 30 30 (lambda () (fill-rect! g "#FF4000" 5 5 30 30))))) 20 20))
  (check-colour (under 'multiply) '(128 32 0) 1)
  (check-colour (under 'screen) '(255 160 128) 1)
  (check-colour (under 'difference) '(127 64 128) 1)
  (check-colour (under 'luminosity) (pixel (drawn 1 1 (lambda (g) (fill-rect! g "#727272" 0 0 1 1))) 0 0) 4)
  (check-exn exn:fail:contract? (lambda () (under 'no-such-mode))))

(test-case "a gradient round a point"
  (define (round . more) (drawn 100 100 (lambda (g) (fill-rect! g (keyword-apply sweep-gradient (map car more) (map cdr more) (list ramp)) 0 0 100 100))))
  (define p (round))
  (check-near (first (pixel p 53 5)) 255 8)
  (check-near (first (pixel p 95 50)) 191 6)
  (check-near (first (pixel p 50 95)) 128 6)
  (check-near (first (pixel p 46 5)) 0 8)
  (check-near (first (pixel (round '(#:rotate . 90)) 95 53)) 255 8)
  (check-equal? (round '(#:center . (50 . 50)) '(#:units . surface)) p)
  (check-equal? (interpolate (sweep-gradient ramp) (sweep-gradient ramp #:rotate 90) 1/2) (sweep-gradient ramp #:rotate 45))
  (check-false (mixable? (sweep-gradient ramp) (radial-gradient ramp))))

(test-case "colours mixed as they look"
  ;; https://www.w3.org/TR/css-color-4/ has the same numbers: halfway from red to blue in Oklab is #8C53A2, and in sRGB #800080
  (check-equal? (oklab-between (rgba 255 0 0) (rgba 0 0 255) 1/2) (rgba 140 83 162))
  (for ([c (list (rgba 0 0 0) (rgba 255 255 255) (rgba 12 200 99))]) (check-equal? (oklab-between c c 1/2) c "there and back"))
  (define (middle mix) (pixel (drawn 101 10 (lambda (g) (fill-rect! g (linear-gradient ramp #:from 'left #:mix mix) 0 0 101 10))) 50 5))
  (check-colour (middle 'rgb) '(128 0 128) 2)
  (check-colour (middle 'oklab) '(140 83 162) 2)
  (check-equal? (map car (oklab-stops (list (cons 0 (rgba 255 0 0)) (cons 1/2 (rgba 0 0 255)) (cons 1/2 (rgba 0 0 0)) (cons 1 (rgba 0 0 0)))))
                (append (for/list ([i 16]) (if (zero? i) 0 (/ i 32.0))) '(1/2 1/2 1)) "none where a colour ends at once, or stays")
  (check-false (mixable? (linear-gradient ramp #:mix 'oklab) (linear-gradient ramp)))
  (check-equal? (gradient-stops (interpolate (linear-gradient ramp #:mix 'oklab) (linear-gradient '((0 . "red") (1/2 . "red") (1 . "blue")) #:mix 'oklab) 1/2))
                (list (cons 0 (rgba 255 0 0)) (cons 1/2 (rgba 198 42 81)) (cons 1 (rgba 0 0 255)))))

(test-case "what changed in a drawing is where the points, the triangles or the group are"
  (define all (rect 0 0 90 90))
  (define (of draw) (define g (make-gfx 90 90 1)) (draw g) (recorded g))
  (define (dots c) (of (lambda (g) (draw-points! g c 4 (flvector 10.0 10.0 30.0 20.0)))))
  (check-equal? (display-difference (dots "red") (dots "red") all) '())
  (check-equal? (display-difference (dots "red") (dots "blue") all) (list (rect 7.0 7.0 26.0 16.0)))
  (define (blended w) (of (lambda (g) (call-with-blend g 'multiply 0 0 40 40 (lambda () (fill-rect! g "red" 5 5 w 5))))))
  (check-equal? (display-difference (blended 5) (blended 9) all) (list (rect 4 4 7 7) (rect 4 4 11 7)))
  (define (seen w) (of (lambda (g) (call-with-corners g 0 0 40 40 '(10 . 10) '(50 . 20) '(50 . 40) '(10 . 50) (lambda () (fill-rect! g "red" 5 5 w 5))))))
  (check-equal? (display-difference (seen 5) (seen 5) all) '())
  (check-equal? (display-difference (seen 5) (seen 9) all) (list (rect 9.0 9.0 42.0 42.0))))

;; ---- on a page ---------------------------------------------------------------------------------------

(define words (lay-out-text (list (styled-run "Seen from the side" (font #:family "Inter" #:size 12) "black"))))
(define (page g)
  (gfx-set-smoothing! g 'smoothed)
  (draw-points! g "red" 5 (for*/flvector ([y (in-range 4)] [x (in-range 8)] [v (in-list (list (+ 5.0 (* 6 x)) (+ 5.0 (* 6 y))))]) v))
  (draw-triangles! g (flvector 60.0 5.0 95.0 5.0 78.0 30.0) (vector "red" "lime" "blue"))
  (fill-rect! g (sweep-gradient ramp #:mix 'oklab) 105 5 40 30)
  (call-with-blend g 'multiply 100 20 20 20 (lambda () (fill-rect! g "yellow" 100 20 20 20)))
  (call-with-corners g 0 0 120 30 '(5 . 45) '(145 . 55) '(145 . 80) '(5 . 95) (lambda () (fill-rect! g "lightblue" 0 0 120 30) (draw-text-layout! g words 5 6))))
(define pdftoppm (find-executable-path "pdftoppm"))
(cond
  [pdftoppm
   (test-case "a PDF looks as the picture does"
     (define folder (make-temporary-file "shapes~a" 'directory))
     (define file (build-path folder "page.pdf"))
     (display-to-file (write-pdf 150 100 page) file)
     (check-true (system* pdftoppm "-r" "288" "-png" "-singlefile" file (build-path folder "page")))
     (define-values (w h theirs) (picture-pixels (read-picture (build-path folder "page.png"))))
     (define-values (w2 h2 ours) (picture-pixels (drawn 150 100 page #:scale 4)))
     (check-equal? (list w h) (list w2 h2))
     (define apart (for/sum ([a (in-bytes theirs)] [b (in-bytes ours)]) (if (> (abs (- a b)) 48) 1 0)))
     (check-true (< apart (* 0.02 (bytes-length ours))) (format "~a of ~a" apart (bytes-length ours))))]
  [else ((if (eq? (system-type 'os) 'unix) missing! skip) "a page with points and triangles: pdftoppm is not installed")])
