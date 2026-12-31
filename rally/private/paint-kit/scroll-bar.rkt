#lang racket/base
;; One scroll bar for every element that scrolls (layer 4; rally #176): the thumb's place, dragging it, and a
;; press beside it that goes a page and goes on while it is held. The scroll area, the text
;; view, the data grid and the list share it.
;;
;; The bar knows nothing of what is scrolled. An element describes its bar as a `scroll-bar` value of four
;; procedures, and hands the bar the pointer events that fall on it:
;;
;;   (scroll-bar axis track place to-fraction! page!)
;;       axis                'vertical or 'horizontal: an element may have one of each, and holds one at a time
;;       (track)             the length the thumb moves in: the view's height, or its width
;;       (place)             (cons start length) of the thumb now, from the track's start, or #f when there is
;;                           nothing to scroll
;;       (to-fraction! f)    scroll so that the thumb is f of the way along, 0 to 1
;;       (page! way)         scroll one view back (-1) or on (1); 'later when the element's next layout does it, so that
;;                           place cannot tell yet whether it moved
;;   (scroll-thumb track visible total fraction)   -> (cons top length): the thumb for a view of `visible` out of
;;                                                    `total`, at `fraction` of the way
;;   (scroll-bar-press! el bar at)    a press on the bar, `at` along the track from its start (y for a vertical
;;                                    bar, x for a horizontal one): on the thumb it takes hold, beside it it pages
;;   (scroll-bar-move! el bar at)     the pointer moved while pressed; -> whether this bar is what is held
;;   (scroll-bar-release! el)         let go; -> whether a thumb was held
;;   (scroll-bar-dragged el [axis])   while that bar's thumb is held, the fraction the pointer has it at, else #f
;;   (scroll-bar-held? el)            whether a press on one of its bars is held, on the thumb or beside it
;;   (bars-scrolling view by! #:down bar #:y at #:y-max most #:across bar #:x at #:x-max most #:mirrored? flag)
;;                                    a type's #:scrolls (tree/scrolling.rkt) by its bars. view: the rectangle that shows what scrolls;
;;                                    (by! dx dy) scrolls by that many points; mirrored?: the bar along the bottom counts from the right
;;
;; What is held is kept in the element's data. Paging while held uses element-services.rkt's element-wake!, of which an
;; element has one: an element that wakes itself for something else does not do both at once.
(require "../base/contract.rkt" "../base/geom.rkt" "../tree/element.rkt" "../tree/scrolling.rkt" (only-in "../mechanisms/revealing.rkt" reveal-by) "../runtime/element-services.rkt")
(provide
 (contract-out
  [struct scroll-bar ([axis (or/c 'vertical 'horizontal)] [track (-> real?)] [place (-> (or/c #f (cons/c real? real?)))]
                      [to-fraction! (-> real? any)] [page! (-> (or/c -1 1) any)])]
  [scroll-thumb (-> real? real? real? real? (cons/c real? real?))]
  [scroll-bar-press! (-> element? scroll-bar? real? void?)]
  [scroll-bar-move! (-> element? scroll-bar? real? boolean?)]
  [scroll-bar-release! (-> element? boolean?)]
  [scroll-bar-dragged (->* (element?) ((or/c 'vertical 'horizontal)) (or/c #f real?))]
  [bars-scrolling (->* (rect? (-> real? real? any))
                       (#:down (or/c #f scroll-bar?) #:y real? #:y-max real? #:across (or/c #f scroll-bar?) #:x real? #:x-max real? #:mirrored? any/c)
                       scrolling?)]
  [scroll-bar-held? (-> element? boolean?)]
  [scroll-bar-reach (and/c real? positive?)]
  [scroll-thumb-inset (and/c real? positive?)]
  [scroll-hold-delay (and/c real? positive?)]
  [scroll-hold-step (and/c real? positive?)]))

(define scroll-bar-reach 12)    ; how near the view's edge a press is on the bar
(define scroll-thumb-inset 2)   ; the thumb is drawn this far in from its place, at each end
(define scroll-hold-delay 400)  ; ms before a press held beside the thumb repeats
(define scroll-hold-step 50)    ; ms between repeats
(define least-thumb 24)
(define (thumb-drawn-start place) (+ (car place) scroll-thumb-inset))
(define (thumb-drawn-end place) (- (+ (car place) (cdr place)) scroll-thumb-inset))

(struct scroll-bar (axis track place to-fraction! page!))

;; What is held, of the bar on `axis`: the thumb, `grip` past its start, at `fraction` of the way; or the
;; track, at `at`.
(struct on-thumb (axis grip fraction))
(struct on-track (axis at))
(define (of? h bar) (eq? (if (on-thumb? h) (on-thumb-axis h) (on-track-axis h)) (scroll-bar-axis bar)))
(define (hold! el v) (hash-set! (element-data el) 'scroll-bar v))
;; A hold lasts as long as the press: an element that lost the pointer without hearing it let go (it left the
;; tree and came back, a popup took the pointer) holds nothing.
(define (held el)
  (define h (hash-ref (element-data el) 'scroll-bar #f))
  (cond [(or (not h) (has-state? el 'pressed)) h]
        [else (hold! el #f) #f]))

;; Never less than a finger can take, never the whole track: a thumb that fills it cannot be moved, and one that is longer is
;; drawn outside its view, where nothing paints it again.
(define (scroll-thumb track visible total fraction)
  (define len (max (min least-thumb (* 9/10 track)) (* track (min 9/10 (/ visible (max visible total 1))))))
  (cons (* (max 0 (min 1 fraction)) (max 0 (- track len))) len))

(define (scroll-bar-dragged el [axis 'vertical])
  (define h (held el))
  (and (on-thumb? h) (eq? (on-thumb-axis h) axis) (on-thumb-fraction h)))

(define (scroll-bar-held? el) (and (held el) #t))

(define (scroll-bar-press! el bar y)
  (claim-press! el)
  (define axis (scroll-bar-axis bar))
  (define place ((scroll-bar-place bar)))
  (when place
    (define top (car place)) (define len (cdr place))
    (cond [(and (>= y top) (< y (+ top len)))
           (hold! el (on-thumb axis (- y top) (/ top (max 1 (- ((scroll-bar-track bar)) len)))))]
          [else
           (define h (on-track axis y))
           (hold! el h)
           (page-on! el bar h (current-inexact-milliseconds) scroll-hold-delay)])))

(define (scroll-bar-move! el bar y)
  (define h (held el))
  (cond
    [(not (and h (of? h bar))) #f]
    [(on-thumb? h)
     (define place ((scroll-bar-place bar)))
     (when place
       (define fraction (max 0 (min 1 (/ (- y (on-thumb-grip h)) (max 1 (- ((scroll-bar-track bar)) (cdr place)))))))
       (hold! el (on-thumb (on-thumb-axis h) (on-thumb-grip h) fraction))
       ;; the thumb is drawn where the pointer has it, which may move while what is scrolled, counted in
       ;; whole pixels or rows, does not
       (unless (= fraction (on-thumb-fraction h)) (invalidate! el '(paint)))
       ((scroll-bar-to-fraction! bar) fraction))
     #t]
    [else (hold! el (on-track (on-track-axis h) y)) #t]))

(define (scroll-bar-release! el)
  (define h (hash-ref (element-data el) 'scroll-bar #f))
  (when h
    (hold! el #f)
    (element-wake! el 0 #f))
  (on-thumb? h))

;; A bar is asked only where there is something to scroll its way.
(define (bars-scrolling view by! #:down [down #f] #:y [y 0] #:y-max [y-max 0] #:across [across #f] #:x [x 0] #:x-max [x-max 0] #:mirrored? [mirrored? #f])
  (define (go! bar to most) (when (and bar (positive? most)) ((scroll-bar-to-fraction! bar) (max 0 (min 1 (/ to most))))))
  (define (page! bar way most) (when (and bar (positive? most)) ((scroll-bar-page! bar) way)))
  (define onward (if mirrored? -1 1))
  (scrolling (max 0 (min x x-max)) (max 0 x-max) (max 0 (min y y-max)) (max 0 y-max)
             (lambda (x* y*) (go! down y* y-max) (go! across x* x-max))
             (lambda (way)
               (case way
                 [(up) (page! down -1 y-max)] [(down) (page! down 1 y-max)]
                 [(left) (page! across (- onward) x-max)] [else (page! across onward x-max)]))
             (lambda (r) (reveal-by view r by!))))

;; A press beside the thumb goes a view towards it, again and again while it is held, until the thumb is there.
(define (page-on! el bar h now wait)
  (define place ((scroll-bar-place bar)))
  (when (and (on-track? h) (of? h bar) place (element-enabled? el))
    (define y (on-track-at h))
    ;; until the thumb as drawn is under the pointer, not only the place it is drawn from
    (define way (cond [(< y (thumb-drawn-start place)) -1] [(>= y (thumb-drawn-end place)) 1] [else 0]))
    (unless (= way 0)
      (define went ((scroll-bar-page! bar) way))
      ;; at the end a page moves nothing, and there is nothing to go on with
      (when (or (eq? went 'later) (not (equal? ((scroll-bar-place bar)) place)))
        (element-wake! el wait (lambda (now) (page-on! el bar (held el) now scroll-hold-step)) #:from now)))))

(module+ test
  (require rackunit)
  (check-equal? (scroll-thumb 100 50 200 0) (cons 0 25))
  (check-equal? (scroll-thumb 100 50 200 1) (cons 75 25))
  (check-equal? (scroll-thumb 100 50 200 1/3) (cons 25 25))
  (check-equal? (cdr (scroll-thumb 100 1 100000 0)) 24 "never too small to take")
  (check-equal? (cdr (scroll-thumb 100 99 100 0)) 90 "never the whole track")
  (check-equal? (scroll-thumb 100 50 200 7) (cons 75 25) "a fraction past the end is the end"))
