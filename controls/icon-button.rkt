#lang racket/base
;; Icons and icon buttons (layer 4): functions over the image and button primitives.
;;
;;   (icon 'folder #:size 16 #:name "Folder")             an image; decorative unless it has a name
;;   (icon-button 'save #:name "Save" #:action ...)      a subtle button: the icon alone, or with
;;                                                         #:text beside it; the name is its tooltip
;;   (icon-button 'text-bold #:name "Bold" #:toggle? #t #:checked? bold #:on-change (lambda (on?) ...))
;;
;; Given an action (action.rkt), its title is the name when none is given, and the button is enabled
;; while the action is.
;;
;; An icon-only button has no visible text, so it must have a name: assistive technology reads it,
;; and it is the tooltip unless #:tooltip says otherwise. The element style 'icon-button styles it;
;; a toggle shows 'checked to its rules and reads as a toggle button.
(require racket/contract/base "../private/element.rkt" "../action.rkt" (only-in "../menu-bar.rkt" menu-label-text) "../elements/text.rkt" "../elements/image.rkt"
         "../elements/button.rkt" "../style.rkt" "base.rkt")
(provide icon icon-button icon-button-style-names (contract-out [icon-button? (-> any/c boolean?)]))

(define-style-names icon-button #:from button)

(define icon-button
  (control-procedure 'icon-button button-type
    (properties [text #f #:contract (or/c #f string?)] [name #f #:contract (or/c #f string?)]
                [toggle? #f #:contract boolean?] [action #f #:contract (or/c #f (takes/c (-> any)))])
    (lambda (opts pass name)
      (define caption (hash-ref opts '#:text #f))
      (define act (hash-ref opts '#:action #f))
      (define label (or (hash-ref opts '#:name #f)
                        (and (action? act) (menu-label-text (action-title act)))))
      (define toggle? (hash-ref opts '#:toggle? #f))
      ;; the name is the tooltip of an icon alone; a caller's #:tooltip wins
      (pass button #:style 'icon-button #:min-width 0
            #:name label #:action act #:toggle? toggle? #:role (if toggle? 'toggle-button 'button)
            #:tooltip (and label (not caption) label)
            (image name #:look-from 'parent)
            (and caption (text caption #:look-from 'parent))))))
(define (icon-button? v) (and (button? v) (eq? (property v 'style) 'icon-button)))
