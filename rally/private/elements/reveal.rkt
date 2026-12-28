#lang racket/base
;; reveal (layer 4; primitive): content that opens and closes: the inside of an expander, a line that says what is wrong.
;;
;;   (reveal #:open? open? (checkbox "Keep a copy") (checkbox "Tell me when it is done"))
;;
;; open?: a boolean, or a signal of one. The content, a column of what it is given, slides out from under what is
;; above it, and what is below makes room. While it is closed it takes no room, and neither the focus nor a screen reader comes to it.
;; Element style 'reveal: the 'transition that covers 'open says how long it takes; with none it is open or closed at once.
(require "../base/contract.rkt" "../base/geom.rkt" "../mechanisms/layout.rkt" "../runtime/element-services.rkt" "../runtime/moving.rkt" "../tree/element.rkt" "../paint-kit/base.rkt")
(provide (rename-out [make-reveal reveal]) reveal-type
         (contract-out [reveal? (-> any/c boolean?)]))

(define (content el) (car (element-children el)))

;; The content has the height it asks for all the time, and shows its lower part: only its place changes on the way.
(define (layout el c)
  (define k (content el))
  (define open (max 0 (motion-value el 'open (if (property el 'open?) 1 0) #:affects '(measure))))
  (define s (layout-child! k (constraints (constraints-min-w c) (constraints-max-w c) 0 +inf.0)))
  (define h (* open (size-h s)))
  (place-child! k 0 (- h (size-h s)))
  (when (and (eqv? open 0) (property k 'visible?))
    (element-after-layout! el (lambda () (unless (property el 'open?) (set-property! k 'visible? #f)))))
  (constraints-clamp c (size (size-w s) h)))

(define-element reveal
  #:properties (properties [open? #f measure accessibility #:contract boolean?])
  #:intrinsic (lambda (el)
                (define s (intrinsic-size (content el)))
                (size (size-w s) (if (property el 'open?) (size-h s) 0)))
  #:layout layout
  #:repaint-boundary? #t
  #:hit (lambda (el x y) #f))

(define-properties own-properties
  [gap 0 #:contract (>=/c 0)] [padding 0 #:contract (>=/c 0)] [align 'stretch #:contract (or/c 'stretch 'start 'center 'end)])
(define-constructor make-reveal reveal-type own-properties '()
  (control-procedure 'reveal reveal-type own-properties
    (lambda (opts pass . children)
      (define inside
        (apply column #:gap (hash-ref opts '#:gap) #:padding (hash-ref opts '#:padding) #:align (hash-ref opts '#:align) children))
      (define el (pass reveal inside))
      (set-property! inside 'visible? (property el 'open?))
      (watch-properties! el '(open?) (lambda () (when (property el 'open?) (set-property! inside 'visible? #t))))
      el)))
