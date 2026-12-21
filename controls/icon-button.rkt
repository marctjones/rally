#lang racket/base
;; Icons and icon buttons (layer 4): functions over the graphic and pressable primitives.
;;
;;   (icon 'folder #:size 16 #:name "Folder")             a graphic; decorative unless it has a name
;;   (icon-button 'save #:name "Save" #:on-press ...)      a subtle button: the icon alone, or with
;;                                                         #:text beside it; the name is its tooltip
;;   (icon-button 'text-bold #:name "Bold" #:toggle? #t #:checked? bold #:on-change (lambda (on?) ...))
;;
;; An icon-only button has no visible text, so it must have a name: assistive technology reads it,
;; and it is the tooltip unless #:tooltip says otherwise. The control theme 'icon-button styles it;
;; a toggle shows 'checked to its rules and reads as a toggle button.
(require racket/contract/base "../element.rkt" "../elements/text.rkt" "../elements/graphic.rkt"
         "../elements/pressable.rkt" "base.rkt")
(provide icon icon-button icon-button?)

(define icon-button
  (control-procedure 'icon-button pressable-class '(#:text)
    (lambda (opts pass name)
      (define text (hash-ref opts '#:text #f))
      (define el
        (pass pressable #:control 'icon-button #:style-class 'subtle
              (graphic name #:look-from 'parent)
              (and text (label text #:look-from 'parent))))
      (when (prop-ref el 'toggle?) (set-prop! el 'role 'toggle-button))
      (when (and (not (prop-ref el 'tooltip)) (prop-ref el 'name) (not text))
        (set-prop! el 'tooltip (prop-ref el 'name)))
      el)))
(define (icon-button? v) (and (pressable? v) (eq? (prop-ref v 'control) 'icon-button)))
