#lang racket/base
;; The graphics card on Linux (layer 3, Linux only): OpenGL, in a context that GTK makes and that only Rally's drawing backend uses. It is a
;; trial, and off unless RALLY_GPU says on.
;;
;;   (gl-wanted)     #f, 'card, or 'any: also a driver that draws on the processor, for tests. By RALLY_GPU: on or any. GTK has to be told before
;;                   it starts whether it may load OpenGL, so this is asked then
;;   (start-gl!)     once GTK has started: offers the card to the drawing backend (drawing/card.rkt), unless GTK is older than 4.14, whose
;;                   renderer this was made with, or has no OpenGL. -> whether it did
;;
;; Whether there is a card behind it and not the processor is known only from the context, so the backend's first look at it is made here,
;; before the first window: GTK picks what it draws windows with at that one, and without a card that is to be Cairo.
(require ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "../../drawing/card.rkt" "../../drawing/current-backend.rkt" "../../drawing/drawing-backend.rkt"
         "../../../platform/private/system-library.rkt")
(provide gl-wanted start-gl!)

(define (gl-wanted)
  (case (getenv "RALLY_GPU")
    [("on") 'card]
    [("any") 'any]
    [else #f]))

(define (say fmt . args) (log-message (current-logger) 'info 'rally (apply format fmt args) #f))

;; Mesa's and NVIDIA's libEGL give every function of OpenGL by its name, for a context of GLX too, since both stand behind the same dispatcher
(define (load-pointer)
  (define egl (with-handlers ([exn:fail? (lambda (e) #f)]) (system-library "libEGL" '("1" ""))))
  (and egl (get-ffi-obj "eglGetProcAddress" egl _fpointer (lambda () #f))))

(define (start-gl!)
  (define load (load-pointer))
  (define context
    (and load (>= (gtk_get_minor_version) 14)
         (call-as-atomic
          (lambda ()
            (define c (gdk_display_create_gl_context (gdk_display_get_default)))
            (and c (gdk_gl_context_realize c) c)))))
  (cond
    [context
     (define address (cast context _pointer _intptr))
     (define (current!)
       (gdk_gl_context_make_current context)
       (define now (gdk_gl_context_get_current))
       (and now (= address (cast now _pointer _intptr))))
     (offer-card! (card 'gl current! load (eq? (gl-wanted) 'any) context))
     ;; a small frame has the backend open the card, or take the offer away
     ((drawing-backend-make-frame (current-drawing-backend)) 16 16 1 #t '(gl))
     (and (offered-card) #t)]
    [else
     (say "Rally draws on the processor: ~a" (if (>= (gtk_get_minor_version) 14) "GTK has no OpenGL here" "OpenGL needs GTK 4.14 or later"))
     #f]))
