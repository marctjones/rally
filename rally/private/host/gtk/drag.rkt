#lang racket/base
;; Drag and drop as GDK has it (layer 3, Linux only; rally #16): what a drop carries as Rally's drag-data and back,
;; GdkDragAction as actions, and the start and end of a drag. backend.rkt keeps a window's state and tells the driver.
;; Everything here is called in atomic mode.
;;
;;   (mask->actions m) (actions->mask as) (action->mask a)      a: 'move, 'copy or #f
;;   (read-drop! drop read done)     reads what text and files drop carries, as GTK gets them; then (done data) once, in a
;;                               callback: a drag-data with the forms it has besides, which (read wanted folder on-answer)
;;                               gets, or #f when it has nothing that Rally knows
;;   (own-drop? drop)            whether a window of this process began it
;;   (begin-gdk-drag! surface device made actions picture)      made: the made-parts of its clip (clip-parts.rkt)
;;                               -> a GdkDrag, ours to unref, or #f. picture: a picture or #f
;;   (keyboard-state)            the modifiers held now, as a GdkModifierType: GTK's drag events do not say
(require ffi/unsafe (only-in "../../drawing/picture.rkt" picture-size) (submod "../../drawing/picture.rkt" stored) "../../tree/drag.rkt" "clip.rkt" "ffi.rkt")
(provide mask->actions actions->mask action->mask read-drop! own-drop? begin-gdk-drag! keyboard-state)

(define GDK_ACTION_COPY 1) (define GDK_ACTION_MOVE 2)
(define (mask->actions m)
  (append (if (zero? (bitwise-and m GDK_ACTION_MOVE)) '() '(move)) (if (zero? (bitwise-and m GDK_ACTION_COPY)) '() '(copy))))
(define (action->mask a) (case a [(move) GDK_ACTION_MOVE] [(copy) GDK_ACTION_COPY] [else 0]))
(define (actions->mask as) (for/fold ([m 0]) ([a (in-list as)]) (bitwise-ior m (action->mask a))))

(define (keyboard-state)
  (define seat (gdk_display_get_default_seat (gdk_display_get_default)))
  (define keyboard (and seat (gdk_seat_get_keyboard seat)))
  (if keyboard (gdk_device_get_modifier_state keyboard) 0))

;; ---- what a drop carries ------------------------------------------------------------------------------
(define (own-drop? drop) (and (gdk_drop_get_drag drop) #t))

(define (read-drop! drop read done)
  (define from (drop-source drop))
  (define forms (formats->forms (gdk_drop_get_formats drop)))
  (if (null? forms)
      (done #f)
      (read-forms! from '(files)
        (lambda (_ files)
          (read-forms! from '(text)
            (lambda (_ text) (done (arriving-drag-data #:text text #:files (or files '()) #:forms forms #:read read))))))))

;; ---- a drag of our own ---------------------------------------------------------------------------------
;; What only a drag from Rally has: one with nothing for other applications is still a drag.
(define rally-type "application/x-rally-drag")

(define preview-offset 12)   ; right of and below the pointer, as the root shows a preview
(define (begin-gdk-drag! surface device made actions picture)
  (define content (made->content made rally-type))
  (define drag (gdk_drag_begin surface device content (actions->mask actions) 0.0 0.0))
  (g_object_unref content)
  (when (and drag picture)
    (define paintable (picture->paintable picture))
    (gtk_drag_icon_set_from_paintable drag paintable (- preview-offset) (- preview-offset))
    (g_object_unref paintable))
  drag)

;; A picture at its size in logical pixels, whatever its scale. It is stored in the layout GDK calls
;; its default: premultiplied, in the byte order of a little-endian machine.
(define (picture->paintable p)
  (define-values (w h stride) (values (picture-wide p) (picture-high p) (* 4 (picture-wide p))))
  (define bytes (g_bytes_new (picture-stored p) (* stride h)))
  (define texture (gdk_memory_texture_new w h GDK_MEMORY_DEFAULT bytes stride))
  (g_bytes_unref bytes)
  (define snapshot (gtk_snapshot_new))
  (define-values (pw ph) (picture-size p))
  (define-values (lw lh) (values (exact->inexact pw) (exact->inexact ph)))
  (gtk_snapshot_append_texture snapshot texture (list 0.0 0.0 lw lh))
  (g_object_unref texture)
  (gtk_snapshot_free_to_paintable snapshot (list lw lh)))
