#lang racket/base
;; Where a window is, as a value a program can keep and give back (layer 3; rally #252), and where one opens.
;;
;; A place is measured from the top left corner of a display, in that display's own points, y down. Displays may have
;; different scales, and then no one desktop is measured in points: a place in it could not be given back exactly.
;;
;;   (placement screen x y width height state)
;;       screen: the display's rectangle, by which it is known again. x y: the window's top left corner, frame and all, or
;;       #f where the system does not say (Wayland). width height: its content's. state: 'normal, 'maximized or
;;       'fullscreen; the other fields are then those the window goes back to
;;   (placement->datum p)  (datum->placement v)   for a file; #f for anything the second does not know
;;   (placement-screen-index p screens)           which of the displays' rectangles is p's: the same one, or the first
;;   (fit-window x y w h work #:frame-width #:frame-height #:min-width #:min-height) -> x y w h
;;       a window brought wholly into the work area
;;   (centred-in p w h) -> x y                    the corner of a w x h window over the middle of p, or #f #f
(require racket/contract/base racket/match "../../base/geom.rkt")
(define state/c (or/c 'normal 'maximized 'fullscreen))
(define extent/c (and/c rational? positive?))
(define least/c (and/c rational? (>=/c 0)))
(provide
 (contract-out
  [struct placement ([screen rect?] [x (or/c #f rational?)] [y (or/c #f rational?)]
                     [width extent/c] [height extent/c] [state state/c])]
  [placement->datum (-> placement? list?)]
  [datum->placement (-> any/c (or/c #f placement?))]
  [placement-screen-index (-> placement? (listof rect?) exact-nonnegative-integer?)]
  [fit-window (->* ((or/c #f rational?) (or/c #f rational?) extent/c extent/c rect?)
                   (#:frame-width least/c #:frame-height least/c #:min-width least/c #:min-height least/c)
                   (values rational? rational? extent/c extent/c))]
  [centred-in (-> placement? extent/c extent/c (values (or/c #f rational?) (or/c #f rational?)))]))

(struct placement (screen x y width height state) #:transparent)

(define (placement->datum p)
  (match-define (placement (rect sx sy sw sh) x y w h state) p)
  `(placement (,sx ,sy ,sw ,sh) ,x ,y ,w ,h ,state))

(define (datum->placement v)
  (define (place? n) (or (not n) (rational? n)))
  (define (extent? n) (and (rational? n) (positive? n)))
  (match v
    [(list 'placement (list (? rational? sx) (? rational? sy) (? extent? sw) (? extent? sh))
           (? place? x) (? place? y) (? extent? w) (? extent? h) (and state (or 'normal 'maximized 'fullscreen)))
     (placement (rect sx sy sw sh) x y w h state)]
    [_ #f]))

(define (placement-screen-index p screens)
  (define (same? a b)   ; 0 and 0.0 are one place
    (for/and ([get (in-list (list rect-x rect-y rect-w rect-h))]) (= (get a) (get b))))
  (or (for/first ([s (in-list screens)] [i (in-naturals)] #:when (same? s (placement-screen p))) i) 0))

;; x y: the frame's corner, w h: the content's size, both given and answered; #f for x or y is the middle. A window that
;; is larger than the work area gets smaller, but not than its least size; then its top left corner is what shows.
(define (fit-window x y w h work #:frame-width [fw 0] #:frame-height [fh 0] #:min-width [mw 0] #:min-height [mh 0])
  (define (extent v least room) (if (> v room) (max least room 1) v))
  (define (corner v start room) (max start (min (or v (+ start (/ room 2))) (+ start room))))
  (define w1 (extent w mw (- (rect-w work) fw)))
  (define h1 (extent h mh (- (rect-h work) fh)))
  (values (corner x (rect-x work) (- (rect-w work) w1 fw)) (corner y (rect-y work) (- (rect-h work) h1 fh)) w1 h1))

(define (centred-in p w h)
  (define (middle at extent v) (and at (+ at (/ (- extent v) 2))))
  (if (eq? (placement-state p) 'normal)
      (values (middle (placement-x p) (placement-width p) w) (middle (placement-y p) (placement-height p) h))
      (values #f #f)))   ; over a window that fills the display: the display's middle

(module+ test
  (require rackunit)
  (define work (rect 0 25 1000 700))
  (define-syntax-rule (check-fit (arg ...) expected)
    (check-equal? (call-with-values (lambda () (fit-window arg ...)) list) expected))
  (test-case "a window that fits stays where it was"
    (check-fit (100 100 400 300 work) '(100 100 400 300))
    (check-fit (100 100 400 300 work #:frame-height 30) '(100 100 400 300)))
  (test-case "one that is partly or wholly outside comes in, its frame too"
    (check-fit (900 600 400 300 work #:frame-width 10 #:frame-height 30) '(590 395 400 300))
    (check-fit (-500 -500 400 300 work) '(0 25 400 300))
    (check-fit (5000 5000 400 300 work) '(600 425 400 300)))
  (test-case "one that is too large gets smaller, but not than its least size"
    (check-fit (0 0 4000 3000 work #:frame-height 30) '(0 25 1000 670))
    (check-fit (50 50 4000 3000 work #:min-width 1200 #:min-height 100) '(0 25 1200 700))
    ;; a small window the program asked for is not made larger
    (check-fit (10 30 50 50 work #:min-width 100) '(10 30 50 50)))
  (test-case "with no place it is in the middle"
    (check-fit (#f #f 400 300 work) '(300 225 400 300))
    (check-fit (7 #f 400 300 work) '(7 225 400 300)))
  (test-case "wherever it was, the result is inside, and fits itself"
    (for* ([x '(-3000 -1 0 500 9999)] [y '(-3000 24 25 9999)] [w '(1 400 1000 5000)] [h '(1 300 700 5000)])
      (define-values (x1 y1 w1 h1) (fit-window x y w h work #:frame-height 28))
      (check-true (and (<= 0 x1 (+ x1 w1) 1000) (<= 25 y1 (+ y1 h1 28) 725)))
      (check-equal? (call-with-values (lambda () (fit-window x1 y1 w1 h1 work #:frame-height 28)) list) (list x1 y1 w1 h1))))
  (define p (placement (rect 0 0 1440.0 900.0) 10.5 20 400 300 'normal))
  (test-case "a placement goes through a file"
    (for ([p (list p (placement (rect -5 0 10 10) #f #f 1 1 'maximized))])
      (define out (open-output-string))
      (write (placement->datum p) out)
      (check-equal? (datum->placement (read (open-input-string (get-output-string out)))) p)))
  (test-case "anything else in the file is no placement"
    (for ([v (list #f 'x '() '(placement) '(placement (0 0 1 1) 0 0 0 5 normal) '(placement (0 0 1 1) 0 0 5 5 minimized)
                   '(placement (0 0 1 1) +nan.0 0 5 5 normal) '(placement (0 0 1 1) 0 0 +inf.0 5 normal)
                   '(placement (0 0 1 1) 0 "0" 5 5 normal) '(placement (0 0 1 1) 0 0 5 5 normal extra) '(placement . 3))])
      (check-false (datum->placement v) (format "~s" v))))
  (test-case "its display is the one with the same rectangle, or else the main one"
    (define screens (list (rect 5 5 5 5) (rect 0.0 0 1440 900)))
    (check-equal? (placement-screen-index p screens) 1)
    (check-equal? (placement-screen-index p (list (rect 5 5 5 5))) 0))
  (test-case "a window goes over the middle of another"
    (check-equal? (call-with-values (lambda () (centred-in p 200 100)) list) '(110.5 120))
    (check-equal? (call-with-values (lambda () (centred-in (struct-copy placement p [state 'maximized]) 200 100)) list) '(#f #f))))
