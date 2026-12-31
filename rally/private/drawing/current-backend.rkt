#lang racket/base
;; The drawing backend in use (layer 0): Skia's (drawing/skia/). It is opened when it is first asked for, and not when this module is
;; required: code that only names what is drawn, as a module that uses rally/private/description/describe does while it compiles, needs no library
;; (rally #428). Without the library nothing can be drawn, so asking for the backend then raises, with the reason. Rally's
;; themes ask as they are made, and a host before it opens a window.
;;
;;   current-drawing-backend         a parameter. What one backend shaped another cannot draw
;;   (add-font-file! path family)    as the backend's add-font!
(require "../base/contract.rkt" racket/lazy-require "drawing-backend.rkt" (only-in "../base/text-words.rkt" set-text-breaks!))
(lazy-require ["skia/backend.rkt" (open-skia)] ["skia/breaks.rkt" (text-breaks)])
;; So that `raco make` of a program compiles these too (#506). A submodule, since it is not loaded with the module: what is required for-label is.
(module compiled-too racket/base
  (require (for-label (only-in "skia/backend.rkt") (only-in "skia/breaks.rkt"))))
(provide (contract-out
          [current-drawing-backend (parameter/c drawing-backend?)]
          [add-font-file! (-> path? string? boolean?)]))

(define skia #f)
(define (opened-skia)
  (unless skia
    (define opened (open-skia))
    (when (string? opened) (error 'rally "cannot draw without Skia: ~a" opened))
    (set! skia opened))
  skia)

(define current-drawing-backend
  (make-derived-parameter (make-parameter #f) values (lambda (chosen) (or chosen (opened-skia)))))

;; Where words and sentences end is in the same library, and the text's own layer is under this one (base/text-words.rkt).
(set-text-breaks! (lambda (kind s) (text-breaks kind s)))

(define (add-font-file! path family)
  ((drawing-backend-add-font! (current-drawing-backend)) path family))
