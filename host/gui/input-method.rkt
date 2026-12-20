#lang racket/base
;; Input methods drawn inline (docs/TEXT-ENGINE-DESIGN.md §6, criterion 3): while a Japanese, Chinese
;; or Korean input method (or a dead key such as Option-E) composes text, the text being composed is
;; drawn in the text itself at the caret, underlined, as every native text view does, not in a
;; separate panel. A canvas that draws text asks for it once:
;;
;;   (attach-input-method! canvas client)   #t when the system's input method will talk to it inline
;;   (input-method-caret! canvas x y w h)  where the caret is now, canvas coordinates (the candidate
;;                                          window opens just below it)
;;   (discard-composition! canvas)         drop a composition without committing it (a click elsewhere)
;;
;; and client answers (composition-changed! text sel-start sel-len): the composition now ("" when it
;; ended), and the part the input method has selected in it (the clause being converted), in
;; characters. Committed text is not reported here: it still arrives as on-char events, one per
;; character, as it always has, so a view's typing path is unchanged.
;;
;; `compose-into` is the pure part a view draws from: the text it shows with the composition in
;; place of its selection.
;;
;; Platforms: macOS through input-method-cocoa.rkt. Windows and Linux: attach answers #f and the
;; system's own composition window is shown, as before; committed text arrives the same way. (Inline
;; composition there needs racket/gui to pass WM_IME_COMPOSITION and GtkIMContext's preedit on.)
(require racket/class "input-method-cocoa.rkt")
(provide attach-input-method! input-method-attached? input-method-caret! discard-composition!
         compose-into utf16-length utf16->index)

(define carets (make-weak-hasheq))      ; canvas -> (x y w h -> void)

(define (attach-input-method! canvas client)
  (define set-caret! (cocoa-attach! canvas client))
  (when set-caret! (hash-set! carets canvas set-caret!))
  (and set-caret! #t))

(define (input-method-attached? canvas) (hash-has-key? carets canvas))

(define (input-method-caret! canvas x y w h)
  (define f (hash-ref carets canvas #f))
  (when f (f x y w h)))

(define (discard-composition! canvas)
  (when (input-method-attached? canvas) (cocoa-discard! canvas)))

;; s shown with composition comp in place of [from, to): the text to draw, where the composition
;; starts and ends in it, and the caret (the start of the input method's selection within it).
(define (compose-into s from to comp sel-start)
  (define shown (string-append (substring s 0 from) comp (substring s to)))
  (values shown from (+ from (string-length comp)) (+ from (min sel-start (string-length comp)))))
