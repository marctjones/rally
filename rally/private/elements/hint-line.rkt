#lang racket/base
;; hint-line (layer 4; primitive; rally #655): one line that says what a click and the keys will do on what is under the pointer, or has
;; the focus while the person uses the keyboard. It reads the declared commands (#:commands), so nobody writes it, and it is empty
;; where nothing is declared. It keeps its height, so nothing moves as it comes and goes.
;;
;;   (hint-line)      at the foot of a window; it takes what every element does
;;
;; It looks once in a frame, and only after the pointer moved or something in the window changed. Assistive technology is told the
;; same as the description of what has the focus (mechanisms/accessibility.rkt), so the line itself is left out for it.
(require "../base/geom.rkt" "../tree/element.rkt" "../mechanisms/command-hints.rkt" "../mechanisms/layout.rkt" "../runtime/root.rkt" "../runtime/element-services.rkt"
         "../runtime/shown-objects.rkt" "../paint-kit/base.rkt" "text.rkt" (only-in "../tree/owner.rkt" check-program))
(provide (rename-out [make-hint-line hint-line]) hint-line-type)

(define-element hint-line
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:layout (lambda (el c)
             (define line (car (element-children el)))
             (follow-hints! el (lambda (hint) (set-property! line 'text (or hint ""))))
             (define s (layout-child! line c))
             (place-child! line 0 0)
             s)
  #:hit (lambda (el x y) #f)
  #:exclude-children? #t)

(define-constructor make-hint-line hint-line-type '() '()
  (control-procedure 'hint-line hint-line-type '()
    (lambda (opts pass)
      (check-program 'hint-line)      ; it reads what others show
      (pass hint-line (text "" #:style-class 'secondary)))))
