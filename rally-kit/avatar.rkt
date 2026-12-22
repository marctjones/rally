#lang racket/base
;; An avatar (#246): a person's picture, or the first letters of their name, in a circle.
;;
;;   (avatar "Ada Lovelace")   (avatar "Ada Lovelace" #:picture portrait #:size 48)
;;
;; A screen reader says the name. A picture that is not square is cut to its middle. Drawing clips to rectangles only, so
;; the picture's corners are made clear in a copy of it, at the size it is shown and twice as fine.
(require racket/contract/base racket/math racket/string "../main.rkt" "../draw.rkt" "../element.rkt")
(provide avatar
         (contract-out [initials (-> string? string?)]))

;; The first letter of the first word and of the last
(define (initials name)
  (define words (string-split name))
  (define (letter w) (string-upcase (substring w 0 1)))
  (cond [(null? words) ""]
        [(null? (cdr words)) (letter (car words))]
        [else (string-append (letter (car words)) (letter (car (reverse words))))]))

(define fineness 2)
(define (round-picture p side)
  (define-values (w h) (picture-size p))
  (define enlarged (/ side (min w h)))
  (define-values (pw ph) (values (* w enlarged) (* h enlarged)))
  (define square
    (render-picture side side #:scale fineness
                    (lambda (g) (draw-image-scaled! g p (/ (- side pw) 2) (/ (- side ph) 2) pw ph))))
  (define-values (across down pixels) (picture-pixels square))
  (define r (/ across 2.0))
  (define cut (bytes-copy pixels))
  (for* ([y (in-range down)] [x (in-range across)])
    ;; how much of the pixel is inside the circle
    (define inside (- (+ r 0.5) (sqrt (+ (sqr (- (+ x 0.5) r)) (sqr (- (+ y 0.5) r))))))
    (when (< inside 1)
      (define at (+ 3 (* 4 (+ x (* y across)))))
      (bytes-set! cut at (exact-round (* (bytes-ref cut at) (max 0.0 inside))))))
  (pixels->picture across down cut #:scale fineness))

(define ((draw-avatar name p) g w h look)
  (define side (min w h))
  (define-values (x y) (values (/ (- w side) 2) (/ (- h side) 2)))
  (cond
    [p (draw-image-scaled! g p x y side side)]
    [else
     (fill-rounded-rect! g (look-ref look 'background) x y side side (/ side 2))
     (define font (font-with (look-ref look 'font) #:size (* side 2/5)))
     (define letters (initials name))
     (define-values (tw th) (text-size letters font))
     (draw-label! g letters (+ x (/ (- side tw) 2)) (+ y (/ (- side th) 2)) font (look-ref look 'foreground))]))

(define avatar
  (control-procedure 'avatar canvas-type #:without '(draw on-pointer on-key focus-ring? aspect width height name)
    (properties [picture #f #:contract (or/c #f picture?)] [size 32 #:contract exact-positive-integer?])
    (lambda (opts pass name)
      (define given (hash-ref opts '#:picture))
      (define side (hash-ref opts '#:size))
      (define (shown p) (draw-avatar name (and p (round-picture p side))))
      (pass canvas (if (signal? given) (signal-map shown given) (shown given))
            #:name name #:width side #:height side #:background 'control-pressed))))
