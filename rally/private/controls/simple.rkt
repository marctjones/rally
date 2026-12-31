#lang racket/base
;; Checkboxes, switches and radio buttons (layer 4): functions over the button primitive, with no event handler of
;; their own. The text and button primitives are re-exported here.
;;
;;   (button "Save" #:action (lambda () ...) #:style-class 'accent)
;;   (checkbox "Wrap lines" #:checked? wrap #:on-change (lambda (on?) (signal-set! wrap on?)))
;;       with 'mixed, for a box over several things of which some are on, it shows a dash, and a press turns it on
;;   (switch "Dark" #:checked? dark? #:on-change (lambda (on?) (signal-set! dark? on?)))    a setting, on or off at once
;;   (radio-group '("Small" "Medium" "Large") #:name "Size" #:selected size #:on-change (lambda (s) (signal-set! size s)))
;;
;; A radio group takes a choice's keywords (controls/choice.rkt) and shows every choice: one stop in the Tab order, at
;; the chosen one, where the arrows choose (root.rkt, for the role 'radio-group). It is a stack, and takes its keywords.
;; Each of the others accepts, besides its own keywords, every keyword of a button (#:name, #:enabled?,
;; #:tooltip, #:style-class, #:grow ...). The element styles 'checkbox, 'switch and 'radio-button style them.
(require "../base/contract.rkt" "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/signal.rkt" "../mechanisms/layout.rkt" "../tree/element.rkt" "choices.rkt" "../elements/text.rkt"
         "../elements/button.rkt" "../elements/image.rkt" "../runtime/moving.rkt" "../mechanisms/style.rkt" "../paint-kit/base.rkt")
(provide text text-type text? draw-text!
         button button? checkbox switch radio-group draw-focus-ring! draw-box!
         checkbox-style-names switch-style-names radio-button-style-names
         (contract-out
          [checkbox? (-> any/c boolean?)]
          [switch? (-> any/c boolean?)]
          [radio-group? (-> any/c boolean?)]
          [radio-group-selected (-> radio-group? any/c)]
          [draw-switch-mark! (->* (gfx? real? real? (and/c hash? immutable?) #:on real? #:from-end? any/c) (#:mark (and/c hash? immutable?)) any)]
          [draw-radio-mark! (->* (gfx? real? real? (and/c hash? immutable?) #:checked? any/c) (#:mark (and/c hash? immutable?)) any)]
          [draw-check-mark! (->* (gfx? real? real? (and/c hash? immutable?) #:checked? any/c) (#:mark (and/c hash? immutable?)) any)]))

(define-style-names checkbox #:from button #:parts (box mark))
(define-style-names switch #:from checkbox)
(define-style-names radio-button #:from checkbox)

;; ---- checkbox -------------------------------------------------------------------------------------

;; The checkbox's mark: its box, and the check when the checkbox is checked, or a dash when it is 'mixed. Drawn in the checkbox's
;; 'box part, whose rules see the checkbox's states. mark: the look of the part 'mark, which is what is in the box, and is
;; the box's look but for the part's own rules.
(define (draw-check-mark! g w h look #:checked? checked? #:mark [mark (hash-remove look 'draw)])
  (draw-look! g 0 0 w h look)
  (when checked? (draw-look! g 0 0 w h mark (if (eq? checked? 'mixed) draw-dash! draw-check!))))
(define (draw-dash! g x y w h look)
  (define at (+ y (/ h 2)))
  (stroke-line! g (look-ref look 'foreground) 2 (+ x (* w 2/7)) at (+ x (* w 5/7)) at))
(define (draw-check! g x y w h look)
  (define ink (look-ref look 'foreground))
  (define (line! x1 y1 x2 y2)
    (define (at from n) (+ from (* w (/ n 14))))
    (stroke-line! g ink 2 (at x x1) (at y y1) (at x x2) (at y y2)))
  (gfx-set-smoothing! g 'smoothed)
  (line! 3 7 6 10)
  (line! 6 10 11 4)
  (gfx-set-smoothing! g 'aligned))
;; A switch's knob, or the dot of a radio button.
(define (draw-dot! g x y w h look)
  (fill-rounded-rect! g (look-ref look 'foreground) x y w h (/ w 2)))

;; A toggle: a mark that reads its button's state when it draws, and a label. draw: (g w h look mark el shown) -> any, where
;; look and mark are those of the parts 'box and 'mark and shown is the element that draws. It is as high as the theme's metric mark-size says (the 'box part's control-height), and
;; aspect times as wide
(define (toggle pass style draw label #:aspect [aspect 1])
  (define shown (canvas (lambda (g w h look) (draw g w h look (look-over look (element-look el 'mark #:draws shown)) el shown)) #:aspect aspect #:look-from 'box))
  (define el (pass button #:style style #:min-width 0 #:role style #:toggle? #t #:center? #f shown label))
  el)

(define-control checkbox button-type '()
  (lambda (opts pass content)
    (toggle pass 'checkbox
            (lambda (g w h look mark el shown) (draw-check-mark! g w h look #:mark mark #:checked? (property el 'checked?)))
            content)))
(define (checkbox? v) (control? v 'checkbox))

;; ---- switch ---------------------------------------------------------------------------------------

;; A pill with a knob: on says how far the knob is from the start, where it is off (0), to the end (1), or a little
;; past them, where a transition's curve goes.
(define (draw-switch-mark! g w h look #:on on #:from-end? from-end? #:mark [mark (hash-remove look 'draw)])
  (draw-look! g 0 0 w h (hash-set look 'radius (/ h 2)))
  (define d (- h 8))
  (gfx-set-smoothing! g 'smoothed)   ; on its way the knob is between two pixels
  (draw-look! g (+ 4 (* (if from-end? (- 1 on) on) (- w h))) 4 d d mark draw-dot!)
  (gfx-set-smoothing! g 'aligned))
(define-control switch button-type '()
  (lambda (opts pass content)
    (toggle pass 'switch #:aspect 2
            (lambda (g w h look mark el shown)
              (draw-switch-mark! g w h look #:mark mark
                                #:on (motion-value el 'position (if (property el 'checked?) 1 0) #:part 'box #:draws shown)
                                #:from-end? (eq? (property el 'direction) 'rtl))) content)))
(define (switch? v) (control? v 'switch))

;; ---- radio buttons --------------------------------------------------------------------------------

(define (draw-radio-mark! g w h look #:checked? checked? #:mark [mark (hash-remove look 'draw)])
  (draw-look! g 0 0 w h (hash-set look 'radius (/ w 2)))
  (when checked? (draw-look! g 4 4 (- w 8) (- h 8) mark draw-dot!)))

;; Calls a button's constructor with these two more keywords.
(define (passing-with #:checked? checked? #:on-change on-change)
  (make-keyword-procedure
   (lambda (ks vs ctor . xs)
     (keyword-apply ctor #:checked? checked? #:on-change on-change ks vs xs))))

(define-control radio-group stack-type
  (properties [selected the-first #:contract any/c]
              [label default-label #:contract (takes/c (-> any/c string?))]
              [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))])
  (lambda (opts pass choices)
    (define given (first-if-none (hash-ref opts '#:selected the-first) choices))
    (define label-of (hash-ref opts '#:label default-label))
    (define current (if (signal? given) given (signal given)))
    (define on-change (hash-ref opts '#:on-change #f))
    ;; pressing the chosen one changes nothing, so its own report that it is now off is not passed on
    (define (choose! c on?)
      (when on?
        (unless (signal? given) (signal-set! current c))
        (when on-change (on-change c))))
    (define el
      (apply pass stack #:role 'radio-group #:roving 'vertical #:align 'start
             (for/list ([c (in-list choices)])
               (toggle (passing-with #:checked? (signal-map (lambda (s) (equal? s c)) current)
                                    #:on-change (lambda (on?) (choose! c on?)))
                       'radio-button
                       (lambda (g w h look mark el shown) (draw-radio-mark! g w h look #:mark mark #:checked? (property el 'checked?))) (label-of c)))))
    (hash-set! (element-data el) 'radio-selected current)
    (unless (signal? given) (own-signal! el 'selected current))
    el))
(define (radio-group? v) (control? v 'radio-group))
(define (radio-group-selected g) (signal-ref (hash-ref (element-data g) 'radio-selected)))
