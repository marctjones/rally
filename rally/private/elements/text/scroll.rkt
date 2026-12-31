#lang racket/base
;; What scrolls a text view besides its caret: the bar, the wheel, a finger; and a change of the text's size, which keeps what is at the pointer there.
(require racket/math "../../base/geom.rkt" "../../base/text-lib.rkt" "../../tree/element.rkt" "../../mechanisms/input.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" "../../runtime/behavior.rkt" "../../paint-kit/base.rkt" "../../paint-kit/scroll-bar.rkt"
         "state.rkt" "document.rkt" "geometry.rkt" "sheets.rkt" "bar.rkt" "change.rkt")
(provide bar-of pans wheel! scrolls zoom settle-zoom!)

;; The view's bar, for paint-kit/scroll-bar.rkt, which drags the thumb and pages while a press is held.
(define (bar-of el)
  (scroll-bar 'vertical (lambda () (bar-track el))
              (lambda () (bar-place el))
              (lambda (fraction) (set-view! el #:reveal? #f (scroll-to-fraction el fraction)))
              (lambda (way)
                (define page (* way (max wheel-step (- (view-height el) (* 2 wheel-step)))))
                (set-view! el #:reveal? #f (scrolled el (text-view-state-of el) page)))))

;; The ways a finger scrolls the text now; any other way it selects.
(define (pans el)
  (if (margin-view? el) '() (pans-of el)))
(define (pans-of el)
  (append (if (more-text? el) '(y) '())
          (if (> (max-scroll-x el) 0) '(x) '())))
;; For a type's #:scrolls. A long text's height is an estimate until all of it was measured, as for its bar.
(define (scrolls el)
  (cond
    [(or (margin-view? el) (not (laid-out? el)) (null? (pans el))) #f]
    [else
     (define z (sheet-zoom el))
     (define s (text-view-state-of el))
     (define-values (y y-max) (how-far-down el))
     (define across (max-scroll-x el))
     (define (across! x) (set-view! el #:reveal? #f (struct-copy text-view-state (text-view-state-of el) [scroll-x (max 0 (min across x))])))
     (bars-scrolling (rect 0 0 (* z (view-width el)) (* z (full-height el)))
                     (lambda (dx dy)
                       (unless (zero? dy) (set-view! el #:reveal? #f (scrolled el (text-view-state-of el) (/ dy z))))
                       (unless (zero? dx) (across! (+ (text-view-state-scroll-x (text-view-state-of el)) (/ dx z)))))
                     #:down (bar-of el) #:y (* z y) #:y-max (* z y-max)
                     #:across (scroll-bar 'horizontal (lambda () (view-width el)) (lambda () #f) (lambda (f) (across! (* f across)))
                                          (lambda (way) (across! (+ (text-view-state-scroll-x (text-view-state-of el)) (* way (max wheel-step (- (view-width el) (* 2 wheel-step))))))))
                     #:x (* z (text-view-state-scroll-x s)) #:x-max (* z across))]))
;; -> whether there is text out of sight. When there is none the wheel is for what is around the view (#505).
(define (wheel! el e)
  (and (not (margin-view? el)) (scroll-by-wheel! el e)))
(define (scroll-by-wheel! el e)
  (define s (text-view-state-of el))
  (define step (unzoomed el wheel-step))
  (define moved (scrolled el s (* step (wheel-event-dy e))))
  (set-view! el #:reveal? #f
             (if (not (sideways? el)) moved
                 (struct-copy text-view-state moved [scroll-x (max 0 (min (max-scroll-x el) (+ (text-view-state-scroll-x moved) (* step (wheel-event-dx e)))))])))
  (pair? (pans el)))

;; ---- zooming (#384) ---------------------------------------------------------------------------------

;; Whether e asks for another size of text, which is the program's to give.
(define (zoom el e)
  (and (property el 'on-zoom)
       (zoom-behavior el e (lambda (by) (pin! el (event-x e) (event-y e)) (run-callback! el 'on-zoom by)))))
;; The state's pinned: what was at the pointer before the text changed its size, until the next layout has put it
;; there again. A position; where across the view it was; the point of its line, as a part of its height, that was at the pointer; how far from the
;; sheet's left edge that is; and where in the element the pointer was.
(struct pinned (position side x part from-sheet px py))
(define (pin! el px py)
  (define-values (x y) (values (unzoomed el px) (unzoomed el py)))
  (define s (text-view-state-of el))
  (when (and (laid-out? el) (not (text-state-pinned (state el))) (not (text-view-state-preedit s)))
    (define f (flow-of el))
    (define-values (p side) (position-at el x y))
    (define l (placement-line-of (placed el) (flow-place-at f p side)))
    (when l
      (define across (- (+ (flow-place-x (placed-line-place l)) (flow-caret-x f (placed-line-line l) p side)) (text-view-state-scroll-x s)))
      (set-text-state-pinned! (state el) (pinned p side across (/ (- y (placed-line-top l)) (max 1 (placed-line-height l))) (if (paper el) (- x (sheet-left el (page-of el p side))) 0) px py))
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
    (define part (* (pinned-part was) (flow-row-line-height line)))
    (define y (unzoomed el (pinned-py was)))
    (set-text-state-revealed?! (state el) #f)
    (keep-view! el
      (cond
        [(paper el)
         (define-values (page top) (line-on-desk el place))
         (define over (sheet-overflow el))
         (define across (- (sheet-lead el page) (- (unzoomed el (pinned-px was)) (pinned-from-sheet was))))
         (struct-copy text-view-state (state-at-desk el s (+ top part (- y))) [scroll-x (max 0 (min over across))])]
        [else
         (define down (+ pad (flow-place-y place) (flow-row-space-before line) part (- y)))
         (define moved (view-scroll (struct-copy text-view-state s [top (flow-row-start (flow-place-row place))] [offset 0]) f down (view-height el)))
         (if (wraps? el) moved
             (struct-copy text-view-state moved
                          [scroll-x (max 0 (- (+ (flow-place-x place) (flow-caret-x f line p (pinned-side was))) (pinned-x was)))]))]))))
