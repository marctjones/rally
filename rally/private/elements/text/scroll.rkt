#lang racket/base
;; What scrolls a text view besides its caret: the bar, the wheel, a finger; and a change of the text's size, which keeps what is at the pointer there.
(require racket/math "../../base/text-lib.rkt" "../../tree/element.rkt" "../../mechanisms/input.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" "../../runtime/behavior.rkt" "../../paint-kit/base.rkt" "../../paint-kit/scroll-bar.rkt"
         "state.rkt" "document.rkt" "geometry.rkt" "bar.rkt" "change.rkt")
(provide bar-of pans wheel! zoom settle-zoom!)

;; The view's bar, for paint-kit/scroll-bar.rkt, which drags the thumb and pages while a press is held.
(define (bar-of el)
  (scroll-bar 'vertical (lambda () (full-height el))
              (lambda () (bar-place el))
              (lambda (fraction) (set-view! el #:reveal? #f (scroll-to-fraction el fraction)))
              (lambda (way)
                (define page (* way (max wheel-step (- (view-height el) (* 2 wheel-step)))))
                (set-view! el #:reveal? #f (view-scroll (text-view-state-of el) (flow-of el) page (view-height el))))))

;; How far a text that does not wrap is scrolled sideways at most: to the end of the widest row in view, or as far as it is.
(define (max-scroll-x el)
  (define-values (_x w) (text-column el))
  (for/fold ([most (text-view-state-scroll-x (view el))]) ([r (in-list (placement-rows (placed el)))])
    (max most (- (flow-row-right (placed-row-row r)) w))))
;; The ways a finger scrolls the text now; any other way it selects.
(define (pans el)
  (append (if (more-text? el) '(y) '())
          (if (and (not (property el 'wrap?)) (> (max-scroll-x el) 0)) '(x) '())))
;; -> whether there is text out of sight. When there is none the wheel is for what is around the view (#505).
(define (wheel! el e)
  (define s (text-view-state-of el))
  (define moved (view-scroll s (flow-of el) (* wheel-step (wheel-event-dy e)) (view-height el)))
  (set-view! el #:reveal? #f
             (if (property el 'wrap?) moved
                 (struct-copy text-view-state moved [scroll-x (max 0 (min (max-scroll-x el) (+ (text-view-state-scroll-x moved) (* wheel-step (wheel-event-dx e)))))])))
  (pair? (pans el)))

;; ---- zooming (#384) ---------------------------------------------------------------------------------

;; Whether e asks for another size of text, which is the program's to give.
(define (zoom el e)
  (and (property el 'on-zoom)
       (zoom-behavior el e (lambda (by) (pin! el (event-x e) (event-y e)) (run-callback! el 'on-zoom by)))))
;; The state's pinned: what was at the pointer before the text changed its size, until the next layout has put it
;; there again. A position; where across the view it was; and the point of its line, as a part of its height, that was at y.
(struct pinned (position side x part y))
(define (pin! el x y)
  (define s (text-view-state-of el))
  (when (and (laid-out? el) (not (text-state-pinned (state el))) (not (text-view-state-preedit s)))
    (define f (flow-of el))
    (define-values (p side) (position-at el x y))
    (define l (placement-line-of (placed el) (flow-place-at f p side)))
    (when l
      (define across (- (+ (flow-place-x (placed-line-place l)) (flow-caret-x f (placed-line-line l) p side)) (text-view-state-scroll-x s)))
      (set-text-state-pinned! (state el) (pinned p side across (/ (- y (placed-line-top l)) (max 1 (placed-line-height l))) y))
      (invalidate! el '(arrange)))))
(define (settle-zoom! el)
  (define was (text-state-pinned (state el)))
  (when was
    (set-text-state-pinned! (state el) #f)
    (define s (text-view-state-of el))
    (define f (flow-of el))
    (define p (min (pinned-position was) (rope-length (text-flow-text f))))
    (define place (flow-place-at f p (pinned-side was)))
    (define line (flow-place-line place))
    (define down (+ pad (flow-place-y place) (flow-row-space-before line) (* (pinned-part was) (flow-row-line-height line)) (- (pinned-y was))))
    (define scrolled (view-scroll (struct-copy text-view-state s [top (flow-row-start (flow-place-row place))] [offset 0]) f down (view-height el)))
    (set-text-state-revealed?! (state el) #f)
    (keep-view! el (if (property el 'wrap?) scrolled
                       (struct-copy text-view-state scrolled [scroll-x (max 0 (- (+ (flow-place-x place) (flow-caret-x f line p (pinned-side was))) (pinned-x was)))])))))
