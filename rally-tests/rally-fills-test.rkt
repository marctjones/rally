#lang racket/base
;; What a drawing can be filled with and shown through beyond a colour (rally #658): a path by the evenodd rule, gradients between any two
;; points, ovals with a focus, what goes on past the last stop, and masks; the same on a page as in pixels.
(require "temp.rkt" "missing.rkt" rackunit racket/file racket/match racket/port racket/system
         "../rally/draw.rkt" (only-in "../rally/element.rkt" interpolate mixable?) (submod "../rally/private/drawing/gfx.rkt" recording)
         "../rally/private/drawing/display-difference.rkt" (only-in "../rally/private/drawing/fonts.rkt" ensure-inter!))

(void (ensure-inter!))
(define (square a b) `((move ,a ,a) (line ,b ,a) (line ,b ,b) (line ,a ,b) (close)))
(define two-squares (append (square 2 38) (square 12 28)))
(define ramp '((0 . "red") (1 . "blue")))
(define (drawn w h draw #:scale [scale 1])
  (render-picture w h #:scale scale (lambda (g) (gfx-set-smoothing! g 'smoothed) (fill-rect! g "white" 0 0 w h) (draw g))))
(define (pixel p x y)
  (define-values (w _h bs) (picture-pixels p))
  (define i (* 4 (+ x (* y w))))
  (bytes->list (subbytes bs i (+ i 3))))
(define (red-of p x y) (car (pixel p x y)))
(define white '(255 255 255))
(define (near? a b [by 10]) (<= (abs (- a b)) by))
(define-check (check-near a b) (unless (near? a b) (fail-check (format "~a is not near ~a" a b))))

(test-case "a path keeps its rule, and a fill and a clip go by it"
  (define ring (path two-squares #:rule 'evenodd))
  (check-equal? (path-rule (path two-squares)) 'nonzero)
  (check-equal? (path-rule (path-scale ring 2 2)) 'evenodd)
  (check-not-equal? ring (path two-squares))
  (check-equal? (pixel (drawn 40 40 (lambda (g) (fill-path! g "red" (path two-squares) 0 0))) 20 20) '(255 0 0))
  (define filled (drawn 40 40 (lambda (g) (fill-path! g "red" ring 0 0))))
  (check-equal? (map (lambda (x) (pixel filled x x)) '(6 20)) (list '(255 0 0) white))
  (define cut (drawn 40 40 (lambda (g) (call-with-clip-path g ring 0 0 (lambda () (fill-rect! g "red" 0 0 40 40))))))
  (check-equal? (map (lambda (x) (pixel cut x x)) '(0 6 20)) (list white '(255 0 0) white)))

(test-case "a gradient between two points, of the shape or of the surface"
  (define by-shape (drawn 100 20 (lambda (g) (fill-rect! g (linear-gradient ramp #:from '(1/4 . 0) #:to '(3/4 . 0)) 20 0 80 20))))
  (check-near (red-of by-shape 30 5) 255)
  (check-near (red-of by-shape 60 5) 128)
  (check-near (red-of by-shape 85 5) 0)
  (define by-surface (drawn 100 20 (lambda (g) (fill-rect! g (linear-gradient ramp #:from '(0 . 0) #:to '(100 . 0) #:units 'surface) 20 0 80 20))))
  (check-near (red-of by-surface 50 5) 127)
  (define path-too (drawn 100 20 (lambda (g) (fill-path! g (linear-gradient ramp #:from '(0 . 0) #:to '(100 . 0) #:units 'surface) (path (square 0 20)) 40 0))))
  (check-near (red-of path-too 50 5) 127)
  (for ([bad (list (lambda () (linear-gradient ramp #:from '(0 . 0))) (lambda () (linear-gradient ramp #:to '(0 . 0)))
                   (lambda () (linear-gradient ramp #:from '(0 . 0) #:to '(1 . 1) #:length 3)) (lambda () (linear-gradient ramp #:units 'surface)))])
    (check-exn #rx"linear-gradient: a gradient from a" bad)))

(test-case "past the last stop: its colour, the stops again, or there and back"
  (define (at spread x)
    (red-of (drawn 100 10 (lambda (g) (fill-rect! g (linear-gradient ramp #:from 'left #:length 20 #:spread spread) 0 0 100 10))) x 5))
  (check-equal? (map (lambda (s) (list (> (at s 21) 200) (> (at s 38) 200))) '(pad repeat reflect)) '((#f #f) (#t #f) (#f #t))))

(test-case "an oval, turned, with a focus"
  (define (oval . more) (lambda (g) (fill-rect! g (keyword-apply radial-gradient (map car more) (map cdr more) (list ramp)) 0 0 100 100)))
  (define level (drawn 100 100 (oval '(#:radius . (1/2 . 1/4)))))
  (check-near (red-of level 75 50) 128)
  (check-near (red-of level 50 62) 128)
  (define turned (drawn 100 100 (oval '(#:radius . (1/2 . 1/4)) '(#:rotate . 90))))
  (check-near (red-of turned 50 75) 128)
  (check-near (red-of turned 62 50) 128)
  (define placed (drawn 100 100 (oval '(#:center . (50 . 50)) '(#:radius . (50 . 25)) '(#:rotate . 90) '(#:units . surface))))
  (check-equal? placed turned)
  (define aside (drawn 100 100 (oval '(#:focus . (3/4 . 1/2)))))
  (check-near (red-of aside 75 50) 255)
  (check-near (red-of aside 87 50) 128)
  (check-near (red-of aside 37 50) 128)
  ;; the focus is a place of the shape, wherever the oval is turned to
  (define both (drawn 100 100 (oval '(#:focus . (1/2 . 3/4)) '(#:radius . (1/2 . 1/4)) '(#:rotate . 90))))
  (check-near (red-of both 50 75) 255)
  ;; one outside is just inside the edge: every place has a colour
  (define outside (drawn 100 100 (oval '(#:focus . (3 . 1/2)) '(#:radius . 1/4))))
  (check-equal? (map (lambda (x) (pixel outside x 50)) '(5 95)) '((0 0 255) (0 0 255))))

(test-case "a mask by alpha, and by lightness"
  (define (masked by ink) (drawn 40 40 (lambda (g) (call-with-mask g (lambda () (fill-rect! g ink 0 0 20 40)) 0 0 40 40 (lambda () (fill-rect! g "red" 0 0 40 40)) #:by by))))
  (check-equal? (pixel (masked 'alpha "black") 10 10) '(255 0 0))
  (check-equal? (pixel (masked 'alpha "black") 30 10) white)
  (check-near (cadr (pixel (masked 'alpha "#80FFFFFF") 10 10)) 127)
  (check-equal? (pixel (masked 'lightness "black") 10 10) white)
  (check-equal? (pixel (masked 'lightness "white") 10 10) '(255 0 0))
  (check-near (cadr (pixel (masked 'lightness "#808080") 10 10)) 127))

(test-case "what is recorded of a mask, and an error in one leaves the surface as it was"
  (define g (make-gfx 10 10 1))
  (check-equal? (call-with-mask g (lambda () (fill-rect! g "white" 0 0 5 5)) 0 0 10 10 (lambda () (fill-rect! g "red" 0 0 9 9) 'done) #:by 'lightness) 'done)
  (check-match (recorded g) (list (vector 'mask 'lightness 0 0 10 10 (list (vector 'fill-rect "white" 0 0 5 5)) (list (vector 'fill-rect "red" 0 0 9 9)))))
  (check-exn exn:fail? (lambda () (call-with-mask g (lambda () (fill-rect! g "white" 0 0 5 5) (error "no")) 0 0 10 10 void)))
  (check-equal? (length (recorded g)) 1))

(test-case "two masked drawings differ where what is in them does, or all over when the mask does"
  (define (masked ink w) (define g (make-gfx 50 50 1))
    (call-with-mask g (lambda () (fill-rect! g ink 0 0 40 40)) 0 0 40 40 (lambda () (fill-rect! g "red" 5 5 w 5)))
    (recorded g))
  (define all (rect 0 0 50 50))
  (check-equal? (display-difference (masked "white" 5) (masked "white" 5) all) '())
  (check-equal? (display-difference (masked "white" 5) (masked "white" 9) all) (list (rect 4 4 7 7) (rect 4 4 11 7)))
  (check-equal? (display-difference (masked "white" 5) (masked "black" 5) all) (list (rect 0 0 41 41)))
  (check-false (same-drawing? (masked "white" 5) (masked "black" 5))))

(test-case "one gradient turns into another that runs the same way"
  (define (between a b) (interpolate a b 1/2))
  (check-equal? (between (linear-gradient ramp #:from '(0 . 0) #:to '(1 . 0)) (linear-gradient ramp #:from '(0 . 1) #:to '(1 . 1)))
                (linear-gradient ramp #:from '(0 . 1/2) #:to '(1 . 1/2)))
  (check-equal? (between (radial-gradient ramp #:focus '(0 . 1/2)) (radial-gradient ramp #:rotate 90))
                (radial-gradient ramp #:focus '(1/4 . 1/2) #:rotate 45))
  (check-equal? (between (radial-gradient ramp #:radius '(1/2 . 1)) (radial-gradient ramp #:radius '(1 . 1/2))) (radial-gradient ramp #:radius '(3/4 . 3/4)))
  (check-false (mixable? (linear-gradient ramp #:from '(0 . 0) #:to '(1 . 0)) (linear-gradient ramp #:from 'left)))
  (check-false (mixable? (linear-gradient ramp #:spread 'repeat) (linear-gradient ramp))))

;; ---- on a page ---------------------------------------------------------------------------------------

(define words (lay-out-text (list (styled-run "Masked words" (font #:family "Inter" #:size 16) "red"))))
(define (page g)
  (gfx-set-smoothing! g 'smoothed)
  (fill-path! g (linear-gradient ramp #:from '(10 . 10) #:to '(30 . 20) #:units 'surface #:spread 'reflect) (path two-squares #:rule 'evenodd) 0 0)
  (fill-rect! g (radial-gradient ramp #:radius '(1/2 . 1/4) #:focus '(3/4 . 1/2) #:rotate 30) 50 0 40 40)
  (fill-rect! g (radial-gradient ramp #:radius '(1/4 . 1/8) #:focus '(5/8 . 1/2) #:spread 'repeat) 100 0 40 40)
  (for ([by '(alpha lightness)] [y '(50 75)])
    (call-with-mask g (lambda () (fill-rect! g (linear-gradient (if (eq? by 'alpha) '((0 . "black") (1 . "#00000000")) '((0 . "white") (1 . "black"))) #:from 'left) 0 y 120 24)) 0 y 120 24
      (lambda () (draw-text-layout! g words 4 y)) #:by by)))
(define pdftoppm (find-executable-path "pdftoppm"))
(define pdftotext (find-executable-path "pdftotext"))
(cond
  [(and pdftoppm pdftotext)
   (test-case "a PDF looks as the picture does, and what is masked in it is text"
     (define folder (make-temporary-file "fills~a" 'directory))
     (define file (build-path folder "page.pdf"))
     (display-to-file (write-pdf 150 100 page) file)
     (check-true (system* pdftoppm "-r" "288" "-png" "-singlefile" file (build-path folder "page")))
     (define its (read-picture (build-path folder "page.png")))
     (define-values (w h theirs) (picture-pixels its))
     (define-values (w2 h2 ours) (picture-pixels (drawn 150 100 page #:scale 4)))
     (check-equal? (list w h) (list w2 h2))
     ;; an edge may lie a pixel elsewhere, so few places may differ much
     (define apart (for/sum ([a (in-bytes theirs)] [b (in-bytes ours)]) (if (> (abs (- a b)) 48) 1 0)))
     (check-true (< apart (* 0.02 (bytes-length ours))) (format "~a of ~a" apart (bytes-length ours)))
     (check-equal? (length (regexp-match* #rx"Masked words" (with-output-to-string (lambda () (system* pdftotext file "-"))))) 2))]
  [else ((if (eq? (system-type 'os) 'unix) missing! skip) "pages with gradients and masks: pdftoppm is not installed")])
