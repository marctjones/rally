#lang racket/base
;; Small pictures of numbers (#244): a chart of bars or a line with its axis and labels, a sparkline, and a ring of how
;; far work has come. Each tells a screen reader its numbers.
;;
;;   (chart '(("Mon" . 3) ("Tue" . 5)) #:name "Letters sent" #:kind 'line)
;;   (sparkline '(3 5 2 8) #:name "Visitors")
;;   (progress-ring done #:name "Copying")        done: a number from 0 to 1, or #f while that is not known
;;
;; In a chart the pointer picks out the value under it. None of them takes the focus (#379).
(require racket/contract/base racket/list racket/math racket/string
         "../main.rkt" "../draw.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide chart sparkline progress-ring)

(define (said-number n) (number->text n 2))
(define (named name rest) (if name (string-append name ": " rest) rest))

;; The span of the values, with zero in it, so that bars start from zero
(define (span values)
  (define low (apply min 0 values))
  (define high (apply max 0 values))
  (values low (if (= low high) (add1 low) high)))

(define ((line-through points) g color)
  (for ([a (in-list points)] [b (in-list (if (null? points) '() (cdr points)))])
    (stroke-line! g color 2 (car a) (cdr a) (car b) (cdr b))))

(define chart
  (control-procedure 'chart canvas-type #:without '(draw on-pointer on-key focus-ring? aspect name)
    (properties [kind 'bar #:contract (or/c 'bar 'line)]
                [name #f #:contract (or/c #f string?)])
    (lambda (opts pass data)
      (define kind (hash-ref opts '#:kind))
      (define name (hash-ref opts '#:name))
      (define all (->signal data))
      (define under (signal #f))   ; the index of the value under the pointer
      (define width 0) (define left 0)   ; as last drawn
      (define ((draw now at) g w h look)
        (define numbers (map cdr now))
        (define-values (low high) (span numbers))
        (define font (look-ref look 'font))
        (define ink (look-ref look 'border))
        (define-values (_w line-height) (text-size "0" font))
        (define margin (+ 6 (for/fold ([m 0]) ([v (in-list (list low high))])
                              (define-values (tw _th) (text-size (said-number v) font))
                              (max m tw))))
        (set! width w) (set! left margin)
        (define top (+ line-height 2))
        (define bottom (- h line-height 2))
        (define (y-of v) (- bottom (* (- bottom top) (/ (- v low) (- high low)))))
        (define n (length now))
        (define step (if (zero? n) 0 (/ (- w margin) n)))
        (define (x-of i) (+ margin (* step (+ i 0.5))))
        (define (label! s x y) (draw-label! g s x y font ink))
        (define (centred! s i y)
          (define-values (tw _th) (text-size s font))
          (label! s (- (x-of i) (/ tw 2)) y))
        ;; the axes and what the value axis runs from and to
        (stroke-line! g ink 1 margin top margin bottom)
        (stroke-line! g ink 1 margin (y-of 0) w (y-of 0))
        (label! (said-number high) 0 (- top (/ line-height 2)))
        (label! (said-number low) 0 (- bottom (/ line-height 2)))
        (gfx-set-smoothing! g 'smoothed)
        (define color (look-ref look 'foreground))
        (cond
          [(eq? kind 'bar)
           (for ([v (in-list numbers)] [i (in-naturals)])
             (define bar (max 1 (* step 0.7)))
             (fill-rect! g color (- (x-of i) (/ bar 2)) (min (y-of v) (y-of 0)) bar (abs (- (y-of v) (y-of 0)))))]
          [else
           (define points (for/list ([v (in-list numbers)] [i (in-naturals)]) (cons (x-of i) (y-of v))))
           ((line-through points) g color)
           (for ([p (in-list points)]) (fill-rounded-rect! g color (- (car p) 3) (- (cdr p) 3) 6 6 3))])
        (gfx-set-smoothing! g 'aligned)
        ;; a label where there is room for it; the one under the pointer always, with its value
        (for ([entry (in-list now)] [i (in-naturals)])
          (define-values (tw _th) (text-size (car entry) font))
          (define chosen? (eqv? at i))
          (when (or chosen? (and (not at) (< tw step))) (centred! (car entry) i (+ bottom 1)))
          (define value (said-number (cdr entry)))
          (define-values (vw _vh) (text-size value font))
          (when (or chosen? (and (not at) (< vw step)))
            (centred! value i (- (min (y-of (cdr entry)) (y-of 0)) line-height 1)))))
      (define (pointer! e)
        (cond [(wheel-event? e) (void)]
              [(eq? (pointer-event-type e) 'pointer-leave) (signal-set! under #f)]
              [else (define n (length (signal-peek all)))
                    (define x (- (pointer-event-x e) left))
                    (define i (and (positive? n) (> width left) (exact-floor (/ x (/ (- width left) n)))))
                    (signal-set! under (and i (< -1 i n) i))]))
      (pass canvas (computed (lambda () (draw (signal-ref all) (signal-ref under))))
            #:on-pointer pointer! #:width 320 #:height 180 #:foreground 'accent #:border 'text-2
            #:name (signal-map (lambda (now)
                                 (named name (string-join (for/list ([e (in-list now)])
                                                            (string-append (car e) " " (said-number (cdr e))))
                                                          ", ")))
                               all)))))

(define ((draw-spark numbers) g w h look)
  (define-values (low high) (if (null? numbers) (values 0 1) (values (apply min numbers) (apply max numbers))))
  (define n (length numbers))
  (define points
    (for/list ([v (in-list numbers)] [i (in-naturals)])
      (cons (+ 2 (* (- w 4) (/ i (max 1 (sub1 n)))))
            (if (= low high) (/ h 2) (- h 2 (* (- h 4) (/ (- v low) (- high low))))))))
  (gfx-set-smoothing! g 'smoothed)
  ((line-through points) g (look-ref look 'foreground))
  (gfx-set-smoothing! g 'aligned))

(define sparkline
  (control-procedure 'sparkline canvas-type #:without '(draw on-pointer on-key focus-ring? aspect name)
    (properties [name #f #:contract (or/c #f string?)])
    (lambda (opts pass numbers)
      (define name (hash-ref opts '#:name))
      (define all (->signal numbers))
      (pass canvas (signal-map draw-spark all) #:width 100 #:height 24 #:foreground 'accent
            #:name (signal-map (lambda (now) (named name (string-join (map said-number now) ", "))) all)))))

(define thickness 4)
;; The part of a ring from the top, clockwise, as a path
(define (ring side part)
  (define centre (/ side 2))
  (define outer (- centre 0.5))
  (define inner (- outer thickness))
  (define steps (max 1 (exact-ceiling (* 64 part))))
  (define (at r i)
    (define turn (* 2 pi part (/ i steps)))
    (list (+ centre (* r (sin turn))) (- centre (* r (cos turn)))))
  (path (append (list (cons 'move (at outer 0)))
                (for/list ([i (in-range 1 (add1 steps))]) (cons 'line (at outer i)))
                (for/list ([i (in-range steps -1 -1)]) (cons 'line (at inner i)))
                '((close)))))

(define ((draw-ring-of value) g w h look)
  (define side (min w h))
  (define-values (x y) (values (/ (- w side) 2) (/ (- h side) 2)))
  (gfx-set-smoothing! g 'smoothed)
  (fill-path! g (look-ref look 'background) (ring side 1) x y)
  (define part (if value (max 0 (min 1 value)) 1/4))   ; not known: a quarter, which no value is told as
  (when (> part 0) (fill-path! g (look-ref look 'foreground) (ring side part) x y))
  (gfx-set-smoothing! g 'aligned))

(define progress-ring
  (control-procedure 'progress-ring canvas-type #:without '(draw on-pointer on-key focus-ring? aspect name role)
    (properties [name #f #:contract (or/c #f string?)])
    (lambda (opts pass value)
      (define name (hash-ref opts '#:name))
      (define current (->signal value))
      (pass canvas (signal-map draw-ring-of current) #:role 'progress #:width 32 #:height 32
            #:foreground 'accent #:background 'control-pressed
            #:name (signal-map (lambda (v)
                                 (named (or name (kit-word 'progress))
                                        (if v (kit-word 'percent (number->string (exact-round (* 100 v)))) (kit-word 'busy))))
                               current)))))
