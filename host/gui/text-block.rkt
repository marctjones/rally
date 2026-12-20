#lang racket/base
;; A block of read-only text, wrapped at word boundaries in a box (docs/TEXT-ENGINE-DESIGN.md §8,
;; "The chrome", step 5): a panel's detail for the selected row, which was a locked multi-line
;; text-field%. Its colors are read from the theme each time it is drawn, so a change of View >
;; Editor Theme reaches it with no restyling (the native field kept the appearance it was made in).
;;
;; It takes no focus. The wheel scrolls it by whole lines; lines that do not fit are not drawn, so
;; no text is drawn under a clip (look.rkt says why).
(require racket/class racket/gui/base racket/list racket/string racket/math
         "../../gfx.rkt" "../../look.rkt" "control.rkt")
(provide text-block-control% draw-text-block wrap-lines)

(define pad 6)

;; s broken into lines no wider than w: at its own line breaks, then between words; a word wider
;; than w alone is shortened with "…".
(define (wrap-lines g0 s w [font control-font])
  (define g (->gfx g0))
  (append*
   (for/list ([para (in-list (string-split s "\n" #:trim? #f))])
     (define words (string-split para))
     (cond
       [(null? words) (list "")]
       [else
        (let loop ([ws (cdr words)] [line (car words)] [acc '()])
          (cond
            [(null? ws) (reverse (cons (fit-text g line w font) acc))]
            [else
             (define next (string-append line " " (car ws)))
             (if (<= (text-width g next font) w)
                 (loop (cdr ws) next acc)
                 (loop (cdr ws) (car ws) (cons (fit-text g line w font) acc)))]))]))))

;; roles: (list fill line text) -- 'surface 'stroke 'text on paper, the bench's on the bench.
(define (draw-text-block g0 w h s first st #:roles [roles '(surface stroke text)])
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (draw-box! g 0 0 w h #:fill (car roles) #:line (cadr roles) #:radius 0)
  (define lh (exact-ceiling (text-height)))
  (define lines (wrap-lines g s (- w (* 2 pad))))
  (define room (max 1 (quotient (- h (* 2 pad)) lh)))
  (for ([ln (in-list (drop lines (min first (length lines))))] [k (in-range room)])
    (draw-text! g ln pad (+ pad (* k lh)) control-font
                (if (cstate-enabled? st) (ink (caddr roles)) (ink 'text-disabled)))))

(define text-block-control%
  (class control%
    (init [min-height 96] [roles '(surface stroke text)])
    (define s "")
    (define first 0)
    (define rs roles)
    (super-new [takes-focus? #f] [min-height min-height] [stretchable-width #t] [stretchable-height #f])
    (inherit refresh get-width)
    (define/public (get-value) s)
    (define/public (set-value v) (set! s v) (set! first 0) (refresh))
    (define/public (get-roles) rs)
    (define/public (set-roles! r) (set! rs r) (refresh))
    (define/override (hit? x y) #f)
    (define/override (handle-key e)
      (case (send e get-key-code)
        [(wheel-up) (set! first (max 0 (sub1 first))) (refresh) #t]
        [(wheel-down)
         (define n (length (wrap-lines (measure-gfx) s (max 1 (- (get-width) (* 2 pad))))))
         (set! first (min (max 0 (sub1 n)) (add1 first))) (refresh) #t]
        [else #f]))
    (define/override (draw-control g w h st) (draw-text-block g w h s first st #:roles rs))))
