#lang racket/base
;; The Skia backend (drawing/skia/), with which Rally draws.
(require "temp.rkt" "missing.rkt" rackunit racket/file racket/list racket/port racket/string racket/system
         (only-in (submod "../rally/private/drawing/picture.rkt" stored) picture-stored picture-at-scale) "../rally/draw.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) (except-in "../rally/private/drawing/fonts.rkt" font-names register-font-file!) (only-in "../rally/private/drawing/skia/library.rkt" rs-layer rs-lines rs-paint) (only-in "../rally/private/base/memory.rkt" give-back-memory!) (only-in "../rally/private/base/c-memory.rkt" give-back-c-memory!)
         (only-in ffi/vector f64vector make-f64vector) (only-in racket/flonum ->fl) "../rally/private/drawing/current-backend.rkt" "../rally/private/drawing/drawing-backend.rkt")

(void (ensure-inter!))      ; as a theme does when it is loaded

(define (words text [f (font #:family "Inter" #:size 20)] #:width [width #f])
  (lay-out-text (list (styled-run text f "black")) #:width width))
(define (pixel p x y)
  (define-values (w h bs) (picture-pixels p))
  (define i (* 4 (+ x (* y w))))
  (bytes->list (subbytes bs i (+ i 4))))

(test-case "shapes, a clip and a gradient land where they are asked to"
  (define p
    (render-picture 20 20 (lambda (g)
                            (fill-rect! g "white" 0 0 20 20)
                            (call-with-clip g 0 0 10 20 (lambda () (fill-rect! g "#204060" 5 5 10 10)))
                            (fill-rect! g (linear-gradient '((0 . "red") (1 . "blue"))) 15 0 5 20))))
  (check-equal? (map (lambda (x) (pixel p x 7)) '(4 5 9 10)) '((255 255 255 255) (32 64 96 255) (32 64 96 255) (255 255 255 255)))
  (check-true (> (car (pixel p 17 1)) 220))
  (check-true (> (caddr (pixel p 17 18)) 220)))

(test-case "the parts told to be cleared are, and the rest stays"
  (define b (current-drawing-backend))
  (define f ((drawing-backend-make-frame b) 10 10 1 #t '()))
  (define (paint! draw clear)
    (define g (make-gfx 10 10 1))
    (draw g)
    ((drawing-backend-paint b) f (recorded g) clear))
  (paint! (lambda (g) (fill-rect! g "red" 0 0 10 10)) '())
  (paint! void (list (rect 0 0 5 10)))
  (define p ((drawing-backend-read-frame b) f))
  (check-equal? (list (pixel p 4 4) (pixel p 5 4)) '((0 0 0 0) (255 0 0 255))))

(test-case "a picture comes back from a file, and what is none is #f"
  (define p (render-picture 3 2 (lambda (g) (fill-rect! g "#80204060" 0 0 1 2))))
  (check-equal? (read-picture (write-picture p)) p)
  (check-true (picture? (read-picture (write-picture p 'jpeg))))
  (check-false (read-picture #"not a picture")))

(test-case "a theme's font is known"
  (check-not-false (member "Inter" ((drawing-backend-families (current-drawing-backend)))))
  (check-equal? (text-layout-width (words "word" (font #:family '("No Such Font" "Inter") #:size 20))) (text-layout-width (words "word")))
  (check-true (> (text-layout-width (words "1171" (font #:family "Inter" #:size 20 #:features (hash "tnum" 1)))) (text-layout-width (words "1171")))))

(test-case "a paragraph wraps, every character has a cluster, and right to left is found"
  (define l (words "one two three four" #:width 80))
  (check-true (> (length (text-layout-lines l)) 1))
  (define office (car (text-layout-lines (words "office"))))
  (check-equal? (for/list ([c (in-vector (layout-line-clusters office))]) (list (cluster-from c) (cluster-to c))) '((0 1) (1 2) (2 3) (3 4) (4 5) (5 6)))
  (check-true (text-layout-rtl? (words "\u05E9\u05DC\u05D5\u05DD"))))

(test-case "clusters let go of are read again as they were, after the text was drawn too"
  (for ([text (list "say \u05E9\u05DC\u05D5\u05DD now" "e\u0301 a\tb \u2764\uFE0F \u6F22\u5B57" "one two three four five")])
    (define l (words text #:width 60))
    (define (read) (map layout-line-clusters (text-layout-lines l)))
    (define box (make-weak-box (car (read))))
    (define before (format "~s" (read)))
    (render-picture 80 80 (lambda (g) (draw-text-layout! g l 0 0)))
    (collect-garbage)
    (check-not-false (weak-box-value box) "a key reads the same rows as the one before it: they are held for a while")
    (for ([letter '("a" "b" "c")])      ; three long lines asked for since
      (void (map layout-line-clusters (text-layout-lines (words (string-append* (make-list 11000 letter)))))))
    (collect-garbage)
    (check-false (weak-box-value box) "nothing but its reader holds them")
    (check-equal? (format "~s" (read)) before)))

(test-case "what nothing holds any more is let go of when memory is given back, though nothing new is drawn"
  (define id (add1 (rs-layer)))     ; the library counts, and the text is the next
  (define l (words "held"))
  (define (there?) (positive? (rs-lines id (make-f64vector 40))))
  (define (give-back!) (give-back-memory!) (give-back-c-memory!))    ; as the driver does when nobody is at the program
  (give-back!)
  (check-true (there?))
  (check-equal? (length (text-layout-lines l)) 1)
  (set! l #f)
  (define picture-id (add1 (rs-layer)))
  (define p (pixels->picture 300 200 (make-bytes 240000 90)))
  (render-picture 40 40 (lambda (g) (draw-image! g p 0 0)))
  (define (drawn) (rs-paint (make-bytes 400) 10 10 40 1.0 (f64vector 13.0 (->fl picture-id) 0.0 0.0 9.0 9.0 0.0 0.0 300.0 200.0) 10))
  (check-not-exn drawn)
  (check-equal? (picture? p) #t)
  (set! p #f)
  (give-back!)
  (check-false (there?))
  (check-exn #rx"could not be read" drawn "a picture goes at the same time"))

(test-case "an indent sets in the first line, or below 0 the others"
  (define (starts indent)
    (define l (lay-out-text (list (styled-run "one two three four five six" (font #:family "Inter" #:size 20) "black")) #:width 100 #:indent indent))
    (map layout-line-x (take (text-layout-lines l) 2)))
  (check-equal? (list (starts 20) (starts -20)) '((20.0 0.0) (0.0 20.0))))

(when (eq? (system-type 'os) 'macosx)
  (test-case "a frame on the GPU, where there is one, has what is drawn on it and keeps the rest"
    (define b (current-drawing-backend))
    (define f ((drawing-backend-make-frame b) 10 10 1 #t '(metal)))
    (define (paint! draw clear)
      (define g (make-gfx 10 10 1))
      (draw g)
      (check-true ((drawing-backend-paint b) f (recorded g) clear)))
    (paint! (lambda (g) (fill-rect! g "red" 0 0 10 10)) '())
    (paint! void (list (rect 0 0 5 10)))
    (define p ((drawing-backend-read-frame b) f))
    (check-equal? (list (pixel p 4 4) (pixel p 5 4)) '((0 0 0 0) (255 0 0 255)))))

(test-case "text that another backend shaped is refused"
  (define other (struct-copy drawing-backend (current-drawing-backend) [name 'other]))
  (define l (parameterize ([current-drawing-backend other]) (words "word")))
  (check-exn #rx"another drawing backend" (lambda () (render-picture 9 9 (lambda (g) (draw-text-layout! g l 0 0))))))

(test-case "a large picture that has been drawn is in memory once, and its pixels are the same as before (#675)"
  ;; every alpha, under colours that let it be told whether one was rounded on the way
  (define (some wide high) (pixels->picture wide high (apply bytes (for*/list ([i (* wide high)] [c 4]) (modulo (+ (* 37 i) (* 101 c) (quotient i 251)) 256))) #:scale 2))
  (define p (some 300 200))
  (define before (bytes-copy (picture-stored p)))
  (define shown (picture-at-scale p 1))
  (define (draw! p) (render-picture 40 40 (lambda (g) (draw-image! g p 0 0))))
  (check-eq? (picture-stored p) (picture-stored p))
  (define first-time (draw! p))
  (check-false (eq? (picture-stored p) (picture-stored p)) "they are read back")
  (check-equal? (picture-stored p) before)
  (check-equal? (picture-stored shown) before)
  (check-equal? (draw! p) first-time)
  (check-equal? p (some 300 200))
  (check-equal? (read-picture (write-picture shown)) (read-picture (write-picture (picture-at-scale (some 300 200) 1))))
  (collect-garbage)
  (check-equal? (picture-stored shown) before "for as long as any that shares them is held")
  (define icon (some 64 64))
  (draw! icon)
  (check-eq? (picture-stored icon) (picture-stored icon) "a small one keeps its own"))

(test-case "a picture shown small has all of its pixels in it (#759)"
  ;; one line in eight is black, so an eighth of the light is gone wherever the lines fall
  (define lines (render-picture 400 400 (lambda (g) (fill-rect! g "white" 0 0 400 400) (for ([y (in-range 3 400 8)]) (fill-rect! g "black" 0 y 400 1)))))
  (define small (render-picture 50 50 (lambda (g) (draw-image-scaled! g lines 0 0 50 50))))
  (for ([y (in-range 5 45)]) (check-within (car (pixel small 25 y)) 223 2 (format "row ~a" y))))

;; the Linux machines get it with their packages (.github/workflows/test.yml); the other systems have none of their own
(define pdftotext (find-executable-path "pdftotext"))
(unless pdftotext
  ((if (eq? (system-type 'os) 'unix) missing! skip) "the words of a PDF: pdftotext is not installed"))
(when pdftotext
  (test-case "the words of a PDF are found in it, those with joined letters too (#202)"
    (define (page . texts) (lambda (g) (for ([t (in-list texts)] [i (in-naturals)]) (draw-text-layout! g (words t) 20 (+ 20 (* 40 i))))))
    ;; without a lam and an alef in one glyph, whose letters pdftotext gives the wrong way round; Preview finds those too
    (define arabic "\u0645\u0631\u062D\u0628\u0627")
    (define file (make-temporary-file "skia~a.pdf"))
    (display-to-file (write-pdf 400 300 #:title "Words" (page "office affluent" arabic) (page "second")) file #:exists 'truncate)
    (define text (with-output-to-string (lambda () (check-true (system* pdftotext "-enc" "UTF-8" file "-")))))
    (for ([w (in-list (list "office" "affluent" arabic "second"))]) (check-true (string-contains? text w) w))))
