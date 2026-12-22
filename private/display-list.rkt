#lang racket/base
;; Display lists as text, for tests (layer 3; docs/DESIGN.md §6 and §10, rally #134). Display lists are
;; internal to Rally: how the root replays an element that did not change. A test asserts on what an
;; element draws by reading its list here, as data, instead of on pixels.
;;
;;   (element-display-list el)  what el's painter draws now, at its size, under its theme: a list of
;;                              operations, each a list that starts with its name (gfx.rkt lists them).
;;                              A colour is a string "#rrggbb" (with a fourth pair for an alpha below
;;                              1), a gradient or a shadow a list of its fields, a font is (font face size weight), an image is the symbol image,
;;                              a path the symbol path; clip, translate and opacity end with a list.
;;   (element-replayed? el)     whether el's next paint replays what it drew last, running no painter
;;   (element-kept-display-list el)  the list kept for el from its last paint, or #f: what a replay draws
;;   (call-with-replay-check thunk)  runs thunk, and after each paint in it compares every kept list on
;;                              screen with what its painter draws now; -> the stale ones, each
;;                              (list element kept now), and how many were compared. Painters run
;;                              more often under it, so a test that counts painter runs cannot.
(require racket/class racket/draw racket/contract/base
         "element.rkt" "../geom.rkt" "../gfx.rkt" "../paint.rkt" (submod "../gfx.rkt" recording) "../theme.rkt" "../root.rkt"
         (submod "../root.rkt" checking))
(provide
 (contract-out
  [element-display-list (-> element? list?)]
  [element-replayed? (-> element? boolean?)]
  [element-kept-display-list (-> element? (or/c #f list?))]
  [call-with-replay-check (-> (-> any) (values list? exact-nonnegative-integer?))]))

(define (element-kept-display-list el)
  (define kept (element-painted el))
  (and kept (map readable (cdr kept))))

(define (call-with-replay-check thunk)
  (define stale '())
  (define compared 0)
  (define (check el kept now)
    (set! compared (add1 compared))
    (define k (map comparable kept)) (define n (map comparable now))
    (unless (or (equal? k n) (assq el stale)) (set! stale (cons (list el k n) stale))))
  (parameterize ([current-replay-check check]) (thunk))
  (values (reverse stale) compared))
;; As readable, with a path as what it holds and each number inexact (14 and 14.0 draw the same).
(define (comparable op)
  (let inexact ([v (readable op path-datum)])
    (cond [(pair? v) (cons (inexact (car v)) (inexact (cdr v)))]
          [(real? v) (exact->inexact v)]
          [else v])))

(define (element-display-list el)
  (define b (element-bounds el))
  (define recorder (recording-gfx (measure-gfx)))
  (call-with-theme (element-theme el)
                   (lambda ()
                     (define bd (property el 'backdrop))
                     (when bd (bd el recorder (rect-w b) (rect-h b)))
                     ((element-type-paint (element-type el)) el recorder (rect-w b) (rect-h b))))
  (map readable (recorded recorder)))

(define (element-replayed? el)
  (and (element-painted el) (not (flag? el 'paint)) (not (flag? el 'repaint))
       (let up ([a (element-parent el)])
         (or (not a)
             (and (element-painted a) (not (flag? a 'paint))
                  (>= (car (element-painted el)) (car (element-painted a)))
                  (up (element-parent a)))))))

(define (readable op [path (lambda (p) 'path)])
  (for/list ([v (in-vector op)])
    (let value ([v v])
    (cond
      [(is-a? v color%) (color->string v)]
      [(is-a? v font%) (list 'font (send v get-face) (send v get-size) (send v get-weight))]
      [(is-a? v bitmap%) 'image]
      [(gfx-path? v) (path v)]
      [(or (gradient? v) (shadow? v)) (value (cdr (vector->list (struct->vector v))))]
      [(procedure? v) 'draw]
      [(and (pair? v) (vector? (car v))) (for/list ([o (in-list v)]) (readable o path))]
      [(pair? v) (cons (value (car v)) (value (cdr v)))]   ; what a text layout was made from
      [else v]))))
(define (color->string c)
  (define (hex n) (string-append (if (< n 16) "0" "") (number->string n 16)))
  (define a (send c alpha))
  (string-append "#" (hex (send c red)) (hex (send c green)) (hex (send c blue))
                 (if (< a 1) (hex (inexact->exact (round (* 255 a)))) "")))
