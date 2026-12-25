#lang racket/base
;; The text view's scroll bar, and how high the text is that it speaks of (rally #467).
(require racket/list "../../base/geom.rkt" "../../base/text-lib.rkt" "../../tree/element.rkt" "../../drawing/look.rkt" "../../runtime/element-services.rkt"
         "../../mechanisms/text-flow.rkt" "../../mechanisms/flow-heights.rkt" "../../mechanisms/placed-text.rkt" "../../mechanisms/text-view-state.rkt"
         "../../paint-kit/base.rkt" "../../paint-kit/scroll-bar.rkt" "state.rkt" "document.rkt" "geometry.rkt")
(provide more-text? scroll-to-fraction on-bar? bar-place paint-bar measure-later!)

;; How high all of the text of f is (flow-heights.rkt). They go from flow to flow with what an edit left alone, so they are known soon
;; after a text opens, and stay so.
(define (heights-of el f)
  (define held (text-state-heights (state el)))
  (cond
    [(and held (eq? (flow-heights-flow (heights-of-flow held)) f)) (heights-of-flow held)]
    [else
     (define t (editor-state-text (text-view-document el)))
     (define here? (eq? t (text-flow-text f)))   ; not so while an input method composes
     (define h (cond [(not held) (make-flow-heights f)]
                     [(and here? (heights-edits held)) => (lambda (c) (flow-heights-next (heights-of-flow held) f c))]
                     [else (flow-heights-next (heights-of-flow held) f)]))
     (set-text-state-heights! (state el) (heights h (and here? (changes-empty (rope-length t)))))
     h]))

;; What was not laid out yet is measured a little at a time once nothing has changed for a while, so that the scroll bar comes to say
;; what is so. Not in a text so long that this takes a computer many seconds: its bar goes on by what was measured, and a guess for the rest.
(define measure-delay 300)     ; ms after the last layout
(define measure-pause 12)      ; between two slices, for what the person does meanwhile
(define measure-slice 4)
(define measured-most 1000000) ; characters
(define (measure-later! el [wait measure-delay] [from (current-inexact-milliseconds)])
  (unless (or (text-state-drag (state el)) (scroll-bar-held? el))   ; those have the element's one call to come; let-go! asks again
    (define f (flow-of el))
    (if (and (<= (rope-length (text-flow-text f)) measured-most) (bar-shown? el (placed el)) (not (heights-known? (heights-of el f))))
        (element-wake! el wait (lambda (now) (measure-some! el now)) #:from from)
        (element-wake! el 0 #f))))
(define (measure-some! el now)
  (define before (bar-place el))
  (define end (+ (current-inexact-milliseconds) measure-slice))
  (heights-measure! (heights-of el (flow-of el)) (lambda () (>= (current-inexact-milliseconds) end)))
  (define after (bar-place el))
  (unless (equal? before after) (invalidate! el '(paint)))
  (measure-later! el measure-pause now))
;; Whether some of the text is above what the view shows, and whether some is below it. p: the rows in view.
(define (above-and-below el p)
  (define s (view el))
  (define rows (placement-rows p))
  (values (or (> (text-view-state-top s) 0) (> (text-view-state-offset s) 0))
          (and (pair? rows)
               (let* ([r (last rows)] [row (placed-row-row r)])
                 (or (flow-row-after (placement-flow p) row) (> (+ (placed-row-y r) (flow-row-height row)) (add1 (full-height el)))))
               #t)))
(define (more-text? el [p (placed el)]) (let-values ([(above? below?) (above-and-below el p)]) (or above? below?)))
;; Whether there is a bar: not when all of the text is in view.
(define (bar-shown? el p) (and (> (full-height el) 30) (more-text? el p)))
;; The thumb's top and height, or #f when there is no bar. In half pixels, so that not every row that is measured moves it.
(define (bar-place el [p (placed el)])
  (cond
    [(bar-shown? el p)
     (define f (placement-flow p))
     (define-values (above? below?) (above-and-below el p))
     (define hs (heights-of el f))
     (for ([r (in-list (placement-rows p))]) (heights-note! hs (placed-row-row r)))
     (define visible (view-height el))
     (define total (max visible (heights-total hs)))
     (define s (view el))
     (define fraction
       (cond [(scroll-bar-dragged el)]   ; while it is dragged, where the pointer has it
             [(not below?) 1]
             [(not above?) 0]
             [else (/ (+ (heights-row-top hs (flow-top-row f (text-view-state-top s))) (text-view-state-offset s)) (max 1 (- total visible)))]))
     (define thumb (scroll-thumb (full-height el) visible total fraction))
     (define (halves x) (/ (round (* 2 x)) 2))
     (cons (halves (car thumb)) (halves (cdr thumb)))]
    [else #f]))
;; The state scrolled to a fraction of the way from the text's start to its end.
(define (scroll-to-fraction el fraction)
  (define f (flow-of el))
  (define hs (heights-of el f))
  (define h (view-height el))
  (define-values (r off)
    (if (>= fraction 1)
        (values (flow-row-at f (rope-length (text-flow-text f))) 0)
        (heights-row-at hs (* fraction (max 0 (- (heights-total hs) h))))))
  (view-scroll-to-row (text-view-state-of el) f r off h))
;; Whether a press at x is on the bar.
(define (on-bar? el x)
  (and (if (bar-left? el) (< x scroll-bar-reach) (>= x (- (view-width el) scroll-bar-reach))) (bar-place el) #t))
(define (paint-bar el g p w)
  (define place (bar-place el p))
  (when place
    (draw-scroll-thumb! g el (if (bar-left? el) 2 (- w bar-width -2)) (+ (car place) 2) 4 (- (cdr place) 4)
                        (look-ref (element-look el) 'foreground))))
