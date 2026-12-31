#lang racket/base
;; The first program of Rally's for a phone (rally #957): text, a button, a field, a list that scrolls, and a second window that Back closes.
;; What it does it also says on its output, which run.sh reads in the system's log.
;; On a computer: racket native/rally-phone/trial/trial.rkt
(require rally (only-in rally/element element-absolute-bounds) (only-in rally/draw rect-x rect-y rect-w rect-h))
(define (say . args) (printf "trial: ~a\n" (apply format args)) (flush-output))

(define pressed (signal 0))
(define name (signal ""))
(define rows (for/list ([i (in-range 1 201)]) (text (format "Row ~a" i))))
(define list-of-rows (scroll-area (apply column #:gap 14 rows) #:grow 1))

(define (open-second)
  (void (open-window (column #:padding 24 #:gap 16 (text "A second window") (text "Back closes it.")) #:title "Second" #:width 300 #:height 200))
  (say "second window"))

(define press (button "Press" #:action (lambda () (signal-update! pressed add1) (say "pressed ~a" (signal-ref pressed)))))
(define second (button "Second window" #:action open-second))
(define field (text-field "" #:name "Your name" #:placeholder "Your name" #:on-change (lambda (v) (signal-set! name v) (say "typed ~s" v))))

(void
  (open-window
   (column #:padding 16 #:gap 14
           (text "Rally on a phone")
           (text (signal-map (lambda (n) (format "Pressed ~a times" n)) pressed))
           (row #:gap 12
                press second)
           field
           (text (signal-map (lambda (n) (if (equal? n "") "Hello" (string-append "Hello, " n))) name))
           list-of-rows)
   #:title "Rally" #:width 390 #:height 780))
(say "started")
;; for run.sh: the middle of each, in points; and how far the list is scrolled, when that has changed
(define (whole v) (inexact->exact (round v)))
(define (middle-of el) (define r (element-absolute-bounds el)) (list (whole (+ (rect-x r) (/ (rect-w r) 2))) (whole (+ (rect-y r) (/ (rect-h r) 2)))))
(define (tell-places)
  (if (positive? (rect-w (element-absolute-bounds press)))
      (for ([el (list press second field list-of-rows)] [name '(press second field list)]) (say "at ~a ~a" name (apply format "~a ~a" (middle-of el))))
      (void (call-after 200 tell-places))))      ; there is no surface yet
(void (call-after 500 tell-places))
(define first-row #f)
(define (watch)
  (define y (whole (- (rect-y (element-absolute-bounds (car rows))) (rect-y (element-absolute-bounds list-of-rows)))))
  (unless (equal? y first-row) (set! first-row y) (say "first row at ~a" y))
  (void (call-after 200 watch)))
(watch)
(wait-for-windows)
