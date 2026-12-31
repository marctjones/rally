#lang racket/base
;; The graphics card on Linux (layer 3, Linux only): OpenGL, in a context that GTK makes and that only Rally's drawing backend uses.
;; GTK has to be told before it starts whether it may load OpenGL.
;;
;;   (gl-worth-trying? renderer)   before GTK starts: whether the system has a card, and RALLY_GPU does not say off. Looking for one in OpenGL itself takes
;;                   40 ms and 25 MB, so a computer that has none is not to pay for that. renderer: GSK_RENDERER as a person set it, or #f. One without
;;                   OpenGL would have to read every texture back from the card
;;   (start-gl!)     once GTK has started: offers the card to the drawing backend (drawing/card.rkt), unless GTK is older than 4.14, whose
;;                   renderer this was made with, or has no OpenGL. -> whether it did
;;
;; Whether there is a card behind it and not the processor is known only from the context, so the backend's first look at it is made here,
;; before the first window: GTK picks what it draws windows with at that one, and without a card that is to be Cairo.
(require ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "../../drawing/card.rkt" "../../drawing/current-backend.rkt" "../../drawing/drawing-backend.rkt"
         "../../../platform/private/system-library.rkt")
(provide gl-worth-trying? start-gl!)

;; A card's driver in the kernel has a node for programs that only draw. NVIDIA's own has another, and so has Windows' Linux
(define (card-seen?)
  (or (file-exists? "/dev/nvidiactl") (file-exists? "/dev/dxg")
      (for/or ([f (in-list (with-handlers ([exn:fail:filesystem? (lambda (e) '())]) (directory-list "/dev/dri")))])
        (regexp-match? #rx"^renderD" (path->string f)))))
(define (gl-worth-trying? renderer)
  (define wanted (card-wanted))
  (cond
    [(not wanted) (no-card "RALLY_GPU is off")]
    [(not (member renderer '(#f "gl" "ngl" "opengl"))) (no-card (format "GSK_RENDERER is ~a" renderer))]
    [(and (eq? wanted 'card) (not (card-seen?))) (no-card "there is no graphics card here")]
    [else #t]))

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
     (offer-card! (card 'gl current! load (eq? (card-wanted) 'any) context))
     ;; a small frame has the backend open the card, or take the offer away
     ((drawing-backend-make-frame (current-drawing-backend)) 16 16 1 #t '(gl))
     (and (offered-card) #t)]
    [else
     (no-card (if (>= (gtk_get_minor_version) 14) "GTK has no OpenGL here" "OpenGL needs GTK 4.14 or later"))]))
