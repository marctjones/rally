#lang racket/base
;; slider (layer 4; primitive): a value picked along a track. The pointer drags the thumb, or moves it to where the
;; track is pressed; Left and Right (Up and Down) move it a step, Page Up and Page Down a tenth of the range, Home and
;; End to the ends. Right to left, the least is at the right; a vertical slider's least is at the bottom.
;;
;;   (slider #:name "Volume" #:value volume #:on-change (lambda (v) (signal-set! volume v)))
;;   (slider #:name "Zoom" #:value 1 #:min 0.5 #:max 4 #:step 0.5 #:format (lambda (v) (format "~a%" (* 100 v))))
;;
;; It goes from #:min to #:max, 0 to 100 at first, by #:step (1; #f for any value between). #:value follows a signal
;; it is given (one way: the change is reported through on-change and shows when the caller stores it) or, given a plain
;; value, its own. A value that is not on a step shows as the nearest that is. #:format says a value in words, for
;; assistive technology.
;; Element style 'slider: the part 'track is the line, 'fill the line up to the thumb, 'thumb the thumb and its dot.
(require "../base/contract.rkt" racket/math "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" (only-in "../tree/action.rkt" perform) "../base/range.rkt"
         "../tree/semantics.rkt" "../mechanisms/input.rkt" "../paint-kit/base.rkt")
(provide slider slider-type slider-style-names
         (contract-out
          [slider? (-> any/c boolean?)]
          [slider-value (-> slider? rational?)]
          [draw-slider! (->* (gfx? rect? (real-in 0 1) (and/c hash? immutable?) (and/c hash? immutable?) (and/c hash? immutable?))
                             (#:horizontal? any/c #:from-end? any/c) any)]))

;; The thumb is as big as its part's control-height, which a theme sets by its metric mark-size. The slider's padding-x is how
;; far to each side of the thumb a finger still hits it.
(define (thumb-of look) (look-ref look 'control-height))
(define (thumb-size el) (thumb-of (element-look el 'thumb)))
(define line 4)
(define length-at-least 160)

(define (h? el) (eq? (property el 'orientation) 'horizontal))
(define (limits el) (values (property el 'min) (property el 'max) (property el 'step)))
(define (slider-value el) (define-values (lo hi step) (limits el)) (range-snap lo hi step (property el 'value)))
(define (fraction el) (define-values (lo hi step) (limits el)) (range-fraction lo hi (slider-value el)))
;; Whether the least is at the right or the bottom.
(define (from-end? el) (or (not (h? el)) (eq? (property el 'direction) 'rtl)))

(define (set-value! el v)
  (when (and (element-enabled? el) (not (= v (slider-value el))))
    (set-uncontrolled! el 'value v)
    (run-callback! el 'on-change v)))
(define (step! el n) (define-values (lo hi step) (limits el)) (set-value! el (range-step lo hi step (slider-value el) n)))

;; ---- the pointer ------------------------------------------------------------------------------------

;; The thumb's middle goes from the first to the second of these along the slider.
(define (travel extent thumb) (values (/ thumb 2) (max (/ thumb 2) (- extent (/ thumb 2)))))
(define (along el e) (if (h? el) (event-x e) (event-y e)))
(define (extent el) (let ([b (element-bounds el)]) (if (h? el) (rect-w b) (rect-h b))))
(define (place f a b end?) (+ a (* (if end? (- 1 f) f) (- b a))))
(define (middle el) (define-values (a b) (travel (extent el) (thumb-size el))) (place (fraction el) a b (from-end? el)))
(define (move-to! el at)
  (define-values (a b) (travel (extent el) (thumb-size el)))
  (define-values (lo hi step) (limits el))
  (define f (if (> b a) (max 0 (min 1 (/ (- at a) (- b a)))) 0))
  (set-value! el (range-at lo hi step (if (from-end? el) (- 1 f) f))))

(define (on-event el e)
  (case (event-type e)
    [(pointer-down)
     (cond
       [(eq? (pointer-event-button e) 'left)
        (claim-press! el)
        ;; a press on the thumb takes hold of it where it is; one on the track brings it there
        (define off (- (middle el) (along el e)))
        (define held (if (<= (abs off) (/ (thumb-size el) 2)) off 0))
        (hash-set! (element-data el) 'held held)
        (move-to! el (+ (along el e) held)) #t]
       [else #f])]
    [(pointer-move)
     (define held (hash-ref (element-data el) 'held #f))
     (and held (has-state? el 'pressed) (begin (move-to! el (+ (along el e) held)) #t))]
    [(pointer-up) (hash-remove! (element-data el) 'held) #f]
    [(key-down) (and (null? (event-mods e)) (on-key el (key-event-key e)))]
    [else #f]))
(define (on-key el k)
  (define rtl? (and (h? el) (from-end? el)))
  (define n (case k [(up) 1] [(down) -1] [(right) (if rtl? -1 1)] [(left) (if rtl? 1 -1)] [(page-up) 'page] [(page-down) 'page-back] [else #f]))
  (define-values (lo hi step) (limits el))
  (cond [n (step! el n) #t]
        [(eq? k 'home) (set-value! el lo) #t]
        [(eq? k 'end) (set-value! el (range-top lo hi step)) #t]
        [else #f]))

;; ---- drawing ----------------------------------------------------------------------------------------

;; box: the slider's own rectangle, the thumb a fraction f of the way along it.
(define (draw-slider! g box f track fill knob #:horizontal? [horizontal? #t] #:from-end? [from-end? #f])
  (define-values (x y w h) (values (rect-x box) (rect-y box) (rect-w box) (rect-h box)))
  (define thumb (thumb-of knob))
  (define-values (a b) (travel (if horizontal? w h) thumb))
  (define at (round (place f a b from-end?)))
  (define across (floor (/ (if horizontal? h w) 2)))
  (define (bar look from to)
    (when (< from to)
      (if horizontal?
          (draw-look! g (+ x from) (+ y across (- (/ line 2))) (- to from) line look (fill-ground (/ line 2)))
          (draw-look! g (+ x across (- (/ line 2))) (+ y from) line (- to from) look (fill-ground (/ line 2))))))
  (define-values (start end) (values (- a (/ thumb 2)) (+ b (/ thumb 2))))
  (bar track start end)
  (if from-end? (bar fill at end) (bar fill start at))
  (draw-look! g (- (+ x (if horizontal? at across)) (/ thumb 2)) (- (+ y (if horizontal? across at)) (/ thumb 2)) thumb thumb
              knob draw-thumb!))
(define (draw-thumb! g x y w h look)
  (define (dot c d) (when c (fill-rounded-rect! g c (+ x (/ (- w d) 2)) (+ y (/ (- h d) 2)) d d (/ d 2))))
  (dot (look-ref look 'border) w)
  (dot (look-ref look 'background) (- w 2))
  (dot (look-ref look 'foreground) (/ w 2)))

(define-element slider
  #:style-names (#:parts (track fill thumb))
  #:properties (append look-properties
                  (properties [padding-x 'thumb-reach measure paint]
                              [value 0 paint accessibility #:contract rational?]
                              [min 0 paint accessibility #:contract rational?] [max 100 paint accessibility #:contract rational?]
                              [step 1 paint accessibility #:contract (or/c #f (and/c rational? positive?))]
                              [orientation 'horizontal measure paint accessibility #:contract (or/c 'horizontal 'vertical)]
                              [format #f accessibility #:contract (or/c #f (takes/c (-> rational? string?)))]
                              [on-change #f #:contract (or/c #f (takes/c (-> rational? any)))]))
  #:intrinsic (lambda (el)
                (define across (+ (thumb-size el) (* 2 (look-ref (element-look el) 'padding-x))))
                (if (h? el) (size length-at-least across) (size across length-at-least)))
  #:paint (lambda (el g w h)
            (draw-slider! g (rect 0 0 w h) (fraction el) (element-look el 'track) (element-look el 'fill) (element-look el 'thumb)
                          #:horizontal? (h? el) #:from-end? (from-end? el))
            (when (focused? el)
              (draw-ring! g el 0 0 w h)))
  #:overflow ring-overflow
  #:hit (lambda (el x y) #t)
  #:on-event on-event
  #:focusable? #t
  #:role 'slider
  #:semantics (lambda (el)
                (define-values (lo hi step) (limits el))
                (define v (slider-value el))
                (define words (property el 'format))
                (semantics #:role 'slider #:value v
                           #:states (list (property el 'orientation))
                           #:extras (append (list (cons 'min lo) (cons 'max (range-top lo hi step)))
                                            (if step (list (cons 'step step)) '())
                                            (let ([said (and words (perform #:default #f #:element el #:kind 'semantics #:name 'format words v))]) (if said (list (cons 'value-text said)) '())))
                           #:actions (hasheq 'increment (lambda (_) (step! el 1)) 'decrement (lambda (_) (step! el -1))
                                             'set-value (lambda (v) (when (rational? v) (set-value! el (range-snap lo hi step v))))))))
