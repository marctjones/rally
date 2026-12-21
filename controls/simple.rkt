#lang racket/base
;; Checkboxes (layer 4): a function over the button primitive, with no painter or event handler of
;; its own. The text and button primitives are re-exported here.
;;
;;   (button "Save" #:action (lambda () ...) #:style-class 'accent)
;;   (checkbox "Wrap lines" #:checked? wrap #:on-change (lambda (on?) (signal-set! wrap on?)))
;;
;; Each accepts, besides its own keywords, every keyword of a button (#:name, #:enabled?,
;; #:tooltip, #:style-class, #:grow ...). The element style 'checkbox styles it.
(require racket/contract/base "../gfx.rkt" "../element.rkt" "../elements/text.rkt"
         "../elements/button.rkt" "../elements/image.rkt" "base.rkt")
(provide text text-type text? draw-text*
         button button? checkbox checkbox? draw-check-mark draw-focus-ring* draw-box*)

;; ---- checkbox -------------------------------------------------------------------------------------

(define check-size 14)

;; The checkbox's mark: its box, and the check when the checkbox is checked. Drawn in the checkbox's
;; 'box part, whose rules see the checkbox's states.
(define (draw-check-mark g w h look #:checked? checked?)
  (draw-box* g 0 0 w h look)
  (when checked?
    (define ink (look-ref look 'foreground))
    (gfx-set-smoothing! g 'smoothed)
    (stroke-line! g ink 2 3 7 6 10)
    (stroke-line! g ink 2 6 10 11 4)
    (gfx-set-smoothing! g 'aligned)))

(define checkbox
  (control-procedure 'checkbox button-type '()
    (lambda (opts pass content)
      (define box (canvas #f #:width check-size #:height check-size #:look-from 'box))
      (define el
        (pass button #:style 'checkbox #:min-width 0 #:role 'checkbox #:toggle? #t #:center? #f
              box content))
      ;; the mark reads its checkbox's state when it draws
      (set-prop! box 'draw (lambda (g w h look) (draw-check-mark g w h look #:checked? (prop-ref el 'checked?))))
      el)))
(define (checkbox? v) (and (button? v) (eq? (prop-ref v 'style) 'checkbox)))
