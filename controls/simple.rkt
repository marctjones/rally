#lang racket/base
;; Buttons and checkboxes (layer 4): functions over the pressable primitive, with no painter or event
;; handler of their own. A label is the text primitive (elements/text.rkt), re-exported here.
;;
;;   (button "Save" #:on-press (lambda () ...) #:style-class 'accent)
;;   (checkbox "Wrap lines" #:checked? wrap #:on-change (lambda (on?) (:= wrap on?)))
;;
;; Each accepts, besides its own keywords, every keyword of a pressable (#:name, #:enabled?,
;; #:tooltip, #:style-class, #:grow ...). The control themes 'button and 'checkbox style them.
(require racket/contract/base "../gfx.rkt" "../element.rkt" "../elements/text.rkt"
         "../elements/pressable.rkt" "../elements/graphic.rkt" "base.rkt")
(provide label label-class label? draw-label*
         button button? checkbox checkbox? draw-check-mark draw-focus-ring* draw-box*)

;; ---- button ---------------------------------------------------------------------------------------

;; (button text #:on-press thunk ...): text is a string or an observable of one.
(define button
  (control-procedure 'button pressable-class '()
    (lambda (opts pass text)
      (pass pressable #:control 'button #:role 'button #:min-width 64
            (label text #:look-from 'parent)))))
(define (button? v) (and (pressable? v) (eq? (prop-ref v 'control) 'button)))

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
  (control-procedure 'checkbox pressable-class '()
    (lambda (opts pass text)
      (define box (graphic #f #:size check-size #:look-from 'box))
      (define el
        (pass pressable #:control 'checkbox #:role 'checkbox #:toggle? #t #:center? #f
              box (label text #:look-from 'parent)))
      ;; the mark reads its checkbox's state when it draws
      (set-prop! box 'picture (lambda (g w h look) (draw-check-mark g w h look #:checked? (prop-ref el 'checked?))))
      el)))
(define (checkbox? v) (and (pressable? v) (eq? (prop-ref v 'control) 'checkbox)))
