#lang racket/base
;; A star rating (#238): how many stars of a few.
;;
;;   (star-rating #:name "Your rating" #:value stars #:on-change (lambda (n) (signal-set! stars n)))
;;   (star-rating #:value 4 #:read-only? #t)      only shown
;;
;; It is a radio group of stars: one stop for Tab, where the arrows change it, and a screen reader says "3 of 5".
;;
;; Made of Rally's public names alone (rally #635): a program that wants it copies this file.
(require racket/contract/base racket/math "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/element.rkt")
(provide star-rating)

;; The value as a signal, and what a person's choice calls: a signal that was given is the application's to set, one of its own it sets.
(define (choosing given on-change)
  (define current (if (signal? given) given (signal given)))
  (values current
          (lambda (v)
            (unless (equal? v (signal-peek current))
              (unless (signal? given) (signal-set! current v))
              (when on-change (on-change v))))))

(define side 18)
;; The ten corners of a star in a square of this side, the first at the top
(define corners
  (for/list ([i (in-range 10)])
    (define r (if (even? i) (- (/ side 2) 1) (* side 0.2)))
    (define turn (* pi (/ i 5)))
    (cons (+ (/ side 2) (* r (sin turn))) (- (/ side 2) (* r (cos turn))))))
(define star
  (path (append (list (list 'move (caar corners) (cdar corners)))
                (for/list ([c (in-list (cdr corners))]) (list 'line (car c) (cdr c)))
                '((close)))))

;; Filled or an outline, so that the two differ by more than their colour
(define ((draw-star filled?) g w h look)
  (define-values (x y) (values (/ (- w side) 2) (/ (- h side) 2)))
  (gfx-set-smoothing! g 'smoothed)
  (if filled?
      (fill-path! g (look-ref look 'foreground) star x y)
      (for ([a (in-list corners)] [b (in-list (append (cdr corners) (list (car corners))))])
        (stroke-line! g (look-ref look 'border) 1 (+ x (car a)) (+ y (cdr a)) (+ x (car b)) (+ y (cdr b)))))
  (gfx-set-smoothing! g 'aligned))

(define-control star-rating stack-type #:without '(orientation gap padding align roving role)
  (properties [value 0 #:contract exact-nonnegative-integer?] [most 5 #:contract exact-positive-integer?]
              [read-only? #f #:contract boolean?]
              [on-change #f #:contract (or/c #f (takes/c (-> exact-positive-integer? any)))]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass)
    (define most (hash-ref opts '#:most))
    (define name (hash-ref opts '#:name))
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define (said n) (format "~a of ~a" n most))
    (define (star-at n)
      (canvas (signal-map (lambda (now) (draw-star (<= n now))) current) #:width side #:height side #:foreground 'accent #:border 'text-2))
    (define numbers (for/list ([i (in-range most)]) (add1 i)))
    (if (hash-ref opts '#:read-only?)
        (apply pass row #:role 'image #:gap 2 #:align-self 'start
               #:name (signal-map (lambda (now) (if name (string-append name ", " (said now)) (said now))) current)
               (map star-at numbers))
        (apply pass row #:role 'radio-group #:roving 'horizontal #:align-self 'start #:name name
               (for/list ([n (in-list numbers)])
                 (button (star-at n) #:name (said n) #:style-class 'subtle #:role 'radio-button #:toggle? #t #:min-width 0 #:padding-x 2
                         #:checked? (signal-map (lambda (now) (eqv? now n)) current)
                         #:on-change (lambda (_) (choose! n))))))))
