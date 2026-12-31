#lang racket/base
;; Display lists as text, for tests (layer 3; docs/DESIGN.md §6 and §10, rally #134). Display lists are
;; internal to Rally: how the root replays an element that did not change. A test asserts on what an
;; element draws by reading its list here, as data, instead of on pixels.
;;
;;   (element-display-list el)  what el draws now, below its children and then above, at its size, under its theme: a list of
;;                              operations, each a list that starts with its name (gfx.rkt lists them).
;;                              A colour is a string "#rrggbb" (with a fourth pair for an alpha below
;;                              1), a gradient, a shadow or a pen a list of its fields, a font is (font face size weight), an image is the symbol image,
;;                              a path the symbol path, a shaped text a list of what it was made from, each run as (text font ink),
;;                              with underline, wavy, that line's own colour, strike and a baseline that is not normal, or a box's width, ascent and descent, after it; clip, translate and opacity end with a list, and a mask with two.
;;   (element-replayed? el)     whether el's next paint replays what it drew last, running no painter
;;   (element-kept-display-list el)  the list kept for el from its last paint, or #f: what a replay draws
;;   (call-with-replay-check thunk)  runs thunk, and after each paint in it compares every kept list on
;;                              screen with what its painter draws now; -> the stale ones, each
;;                              (list element kept now), and how many were compared. Painters run
;;                              more often under it, so a test that counts painter runs cannot.
;;   (comparable-display-list ops)   what a drawing backend is given to paint, as such text, each number inexact and each path as what
;;                              it holds: two that are equal draw the same (rally-tools/behaviour.rkt compares old and new code so)
(require "../base/contract.rkt"
         "../tree/element.rkt" "../drawing/color.rkt" "../drawing/font.rkt" "../base/geom.rkt" "../drawing/gfx.rkt" "../drawing/paint.rkt" "../drawing/path.rkt" "../drawing/picture.rkt" (submod "../drawing/gfx.rkt" recording) "../drawing/text-layout.rkt" "../drawing/theme.rkt" "root.rkt"
         "../drawing/shaped-text.rkt"
         (submod "root.rkt" checking))
(provide
 (contract-out
  [element-display-list (-> element? list?)]
  [element-replayed? (-> element? boolean?)]
  [element-kept-display-list (-> element? (or/c #f list?))]
  [comparable-display-list (-> list? list?)]
  [call-with-replay-check (-> (-> any) (values list? exact-nonnegative-integer?))]))

(define (element-kept-display-list el)
  (define kept (element-painted el))
  (and kept (map readable (painted-ops kept))))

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
  (let inexact ([v (readable op (lambda (p) (if (eq? (path-rule p) 'nonzero) (path-steps p) (cons (path-rule p) (path-steps p)))))])
    (cond [(pair? v) (cons (inexact (car v)) (inexact (cdr v)))]
          [(real? v) (exact->inexact v)]
          [else v])))

(define (comparable-display-list ops) (map comparable ops))

(define (element-display-list el)
  (map readable (painted-ops (call-with-theme (element-theme el) (lambda () (record-element el (measure-gfx)))))))

(define (element-replayed? el)
  (and (element-painted el) (not (flag? el 'paint)) (not (flag? el 'repaint))
       (let up ([a (element-parent el)])
         (or (not a)
             (and (element-painted a) (not (flag? a 'paint))
                  (>= (painted-stamp (element-painted el)) (painted-stamp (element-painted a)))
                  (up (element-parent a)))))))

(define (readable op [path (lambda (p) 'path)])
  (for/list ([v (in-vector op)])
    (let value ([v v])
    (cond
      [(rgba? v) (color->string v)]
      [(font? v) (list 'font (car (font-families v)) (font-size v) (font-weight v))]
      [(picture? v) 'image]
      [(drawing-path? v) (path v)]
      [(gradient? v) (value (remq 'rgb (cdr (vector->list (struct->vector v)))))]      ; the usual way to mix goes without saying
      [(or (shadow? v) (pen? v)) (value (cdr (vector->list (struct->vector v))))]
      [(shaped-text? v) (value (shaped-text-source v))]
      [(styled-run? v)
       (append (map value (list (styled-run-text v) (styled-run-font v) (styled-run-ink v)))
               (if (styled-run-underline? v) '(underline) '())
               (if (eq? (styled-run-underline v) 'wavy) '(wavy) '())
               (if (styled-run-underline-ink v) (list (value (styled-run-underline-ink v))) '())
               (if (styled-run-strike? v) '(strike) '())
               (if (eqv? (styled-run-baseline v) 'normal) '() (list (styled-run-baseline v)))
               (if (box-run? v) (list (box-run-width v) (box-run-ascent v) (box-run-descent v)) '()))]
      [(and (pair? v) (vector? (car v))) (for/list ([o (in-list v)]) (readable o path))]
      [(pair? v) (cons (value (car v)) (value (cdr v)))]   ; what a text layout was made from
      [else v]))))
(define (color->string c)
  (define (hex n) (string-append (if (< n 16) "0" "") (number->string n 16)))
  (define a (rgba-alpha c))
  (string-append "#" (hex (rgba-red c)) (hex (rgba-green c)) (hex (rgba-blue c))
                 (if (< a 1) (hex (inexact->exact (round (* 255 a)))) "")))
