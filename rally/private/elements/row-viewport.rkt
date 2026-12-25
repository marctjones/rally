#lang racket/base
;; The view on a list of rows, of which only those in view are looked at (rally #470): where it stands, what moves it, its scroll bar,
;; and a wheel's notch gone over a while. The list and the grid scroll by it. Where a move leads is base/row-scroll.rkt's; here is what
;; an element needs around that.
;;
;; A row-viewport is what the element says of its rows as they are now, made anew each time it is asked for:
;;   el                 the element
;;   n height           how many rows scroll, and row -> its height. A grid's frozen rows aren't among them
;;   view               the height that shows them, which is the scroll bar's track too
;;   room               the height that they are kept within: view, and never less than a usual row, so that a low view still scrolls
;;   top shift          the place as the element keeps it: the first row in view and how much of it is above the view, in pixels and
;;                      parts of one (a trackpad moves by less than a pixel at a time). There may be fewer rows now than when it was kept
;;   keep!              (keep! top shift): keeps another place
;;   changed!           (changed!): other rows are in view now, or will be after the next layout
;;   by-layout?         whether rows are as high as a layout finds them. What moves the view then waits for the next layout
;;
;; A move is data:
;;   (list 'by pixels)      (list 'rows count)
;;   (list 'at f)           f of the way from the start to the end
;;   (list 'show find)      as little as shows the whole of the row that (find) gives; #f, there is no such row any more
;;
;;   (viewport-move! v move)         moves it, now or at the next layout, and lets go of what a wheel had still to go
;;   (viewport-wheel! v e)           a wheel event: a trackpad's step at once, a notch over a while, where the element's style has a
;;                                   transition of 'scroll
;;   (viewport-glide-on! el now)     for the element's layout: goes on with that. -> whether the rows moved, by-layout? ones not yet.
;;                                   (now) gives the viewport, and is not asked where nothing is on its way, as in nearly every layout
;;   (viewport-lay-out! v height)    for the layout of by-layout? rows: carries out what waited, by the heights that height finds, and
;;                                   keeps the place. -> the rows in view
;;   (viewport-place v)              -> top and shift, kept to what there is to scroll now
;;   (viewport-rows v)               the rows in view, as placed-rows with y from the view's start. What is drawn, and what the
;;                                   pointer is on, is at whole pixels
;;   (viewport-seen v)               rows-seen of row-scroll.rkt, for a scroll bar
;;   (viewport-bar el now page #:shown? shown?)   the scroll bar down the side: (now) gives the viewport as it is, (page v way) the
;;                                   move that a page back (-1) or on (1) is
(require racket/math "../base/row-scroll.rkt" "../tree/element.rkt" "../runtime/element-services.rkt"
         "../runtime/moving.rkt" "../mechanisms/input.rkt" "../paint-kit/scroll-bar.rkt")
(provide (struct-out row-viewport) viewport-move! viewport-wheel! viewport-glide-on! viewport-lay-out! viewport-place viewport-rows viewport-seen
         viewport-bar)

(struct row-viewport (el n height view room top shift keep! changed! by-layout?))

;; What is on its way, kept in the element's data.
(struct on-the-way
  (moves      ; what waits for the next layout, first to last
   glide)     ; (cons to gone), while a notch of a wheel is on its way: the pixels asked for since the rows last stood still, and gone
  #:mutable #:authentic)
(define (way-of v) (hash-ref! (element-data (row-viewport-el v)) 'row-viewport (lambda () (on-the-way '() #f))))
(define (glide-of el) (let ([way (hash-ref (element-data el) 'row-viewport #f)]) (and way (on-the-way-glide way))))

(define (viewport-place v)
  (define-values (top shift) (values (row-viewport-top v) (row-viewport-shift v)))
  (if (row-viewport-by-layout? v)
      (values top shift)
      (settle top shift (row-viewport-n v) (row-viewport-height v) (row-viewport-room v))))
(define (viewport-rows v)
  (define-values (top shift) (viewport-place v))
  (rows-from top (exact-round shift) (row-viewport-n v) (row-viewport-height v) (row-viewport-view v)))
(define (viewport-seen v)
  (define-values (top shift) (viewport-place v))
  (rows-seen top (exact-round shift) (row-viewport-n v) (row-viewport-height v) (row-viewport-view v)))

;; Where a move from a place leads.
(define (moved move top shift n height room)
  (define what (cadr move))
  (case (car move)
    [(by) (settle top (+ shift what) n height room)]
    [(rows) (if (< (+ top what) 0) (values 0 0) (settle (+ top what) shift n height room))]
    [(at) (settle-at (max 0 (min 1 what)) n height room)]
    [else
     (define-values (t s) (settle top shift n height room))
     (define i (what))
     (if (and i (< i n)) (settle-to-show i t s n height room) (values t s))]))
;; -> whether that moved the rows by a pixel
(define (move-now! v move)
  (define-values (top shift) (viewport-place v))
  (define-values (t s) (moved move top shift (row-viewport-n v) (row-viewport-height v) (row-viewport-room v)))
  ((row-viewport-keep! v) t s)
  (not (and (= t top) (= (exact-round s) (exact-round shift)))))
(define (wait! v move)
  (define way (way-of v))
  ;; one that says where to be, whatever came before, leaves nothing of that to do
  (set-on-the-way-moves! way (if (eq? (car move) 'at) (list move) (append (on-the-way-moves way) (list move)))))

(define (viewport-move! v move)
  (set-on-the-way-glide! (way-of v) #f)
  (cond [(row-viewport-by-layout? v) (wait! v move) ((row-viewport-changed! v))]
        [(move-now! v move) ((row-viewport-changed! v))])
  (void))

(define (viewport-wheel! v e)
  (define by (* wheel-step (wheel-event-dy e)))
  (cond [(zero? by) (void)]
        [(and (not (wheel-event-phase e)) (motion-takes-time? (row-viewport-el v) 'scroll)) (glide! v by)]
        [else (viewport-move! v (list 'by by))]))
;; A notch the other way turns from where the rows are.
(define (glide! v by)
  (define way (way-of v)) (define el (row-viewport-el v))
  (define now (on-the-way-glide way))
  (define gone (if now (cdr now) 0))
  (define left (if now (- (car now) gone) 0))
  (define left* (if (negative? (* left by)) 0 left))
  (when (zero? left*) (motion-value! el 'scroll gone))
  (set-on-the-way-glide! way (cons (+ gone left* by) gone))
  (invalidate! el '(arrange)))
(define (viewport-glide-on! el now)
  (define glide (glide-of el))
  (cond
    [(and glide (element-frame-time el))
     (define v (now))
     (define to (car glide))
     (define at (motion-value el 'scroll to #:affects '(arrange)))
     (define by (- at (cdr glide)))
     (set-on-the-way-glide! (way-of v) (if (= at to) #f (cons to at)))
     (cond
       [(zero? by) #f]
       [else
        (invalidate! el '(paint accessibility))
        (cond [(row-viewport-by-layout? v) (wait! v (list 'by by)) #f]
              [else (move-now! v (list 'by by))])])]
    [else #f]))

(define (viewport-lay-out! v height)
  (define way (way-of v))
  (define-values (n room) (values (row-viewport-n v) (row-viewport-room v)))
  (define-values (top1 shift1)
    (for/fold ([t (row-viewport-top v)] [s (row-viewport-shift v)]) ([move (in-list (on-the-way-moves way))])
      (moved move t s n height room)))
  (define-values (top shift) (settle top1 shift1 n height room))
  ((row-viewport-keep! v) top shift)
  (set-on-the-way-moves! way '())
  (rows-from top (exact-round shift) n height (row-viewport-view v)))

;; It counts rows (rows-seen), so it needs the height of none but those in view.
(define (viewport-bar el now page #:shown? [shown? (lambda () #t)])
  (define (seen v) (and (shown?) (viewport-seen v)))
  (scroll-bar 'vertical
              (lambda () (row-viewport-view (now)))
              (lambda ()
                (define v (now))
                (define s (seen v))
                (and s (scroll-thumb (row-viewport-view v) (cdr s) (row-viewport-n v) (or (scroll-bar-dragged el 'vertical) (car s)))))
              (lambda (f) (viewport-move! (now) (list 'at f)))
              (lambda (way)
                (define v (now))
                (define s (seen v))
                (when (and s (not (= (car s) (if (< way 0) 0 1))))
                  (viewport-move! v (page v way))
                  (when (row-viewport-by-layout? v) 'later)))))
