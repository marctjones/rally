#lang racket/base
;; Keys and the input method (layer 3, Linux only): what is typed over a window, as its events.
(require "../../../platform/private/system-library.rkt" ffi/unsafe ffi/unsafe/atomic racket/math "ffi.rkt" "../native/backend.rkt" "../../base/geom.rkt" (only-in "pointer.rkt" mods-of)
         "loop.rkt" "gwin.rkt")
(provide hear-keys! hear-input-method! set-input-rect! set-input-enabled! end-composition! set-secure-input!)

(define named-keys
  (hash #xff0d 'enter #xff8d 'enter #xff08 'backspace #xff09 'tab #xfe20 'tab #xff1b 'escape
        #xffff 'delete #xff9f 'delete #xff50 'home #xff57 'end #xff51 'left #xff52 'up #xff53 'right
        #xff54 'down #xff55 'page-up #xff56 'page-down #xff67 'menu #xff63 'insert
        #xff95 'home #xff9c 'end #xff96 'left #xff97 'up #xff98 'right #xff99 'down
        ;; Alt alone is a key of its own: pressed and released, it enters the drawn menu bar (rally #37)
        #xffe9 'alt #xffea 'alt))
;; A GDK keyval as Rally's key: a named symbol, a character, or #f (a modifier alone).
(define (keyval->key kv)
  (cond
    [(hash-ref named-keys kv #f)]
    [(<= #xffbe kv #xffc9) (string->symbol (format "f~a" (+ 1 (- kv #xffbe))))]
    [(<= #xffe1 kv #xffee) #f]
    [else (define u (gdk_keyval_to_unicode kv))
          (and (positive? u) (not (<= #xd800 u #xdfff)) (integer->char u))]))

;; What the key at code types with no modifier held, in the layout group in use, or #f.
(define (unshifted-char code group)
  (define-values (found? kv) (gdk_display_translate_key (gdk_display_get_default) code 0 group #f #f #f))
  (define k (and found? (keyval->key kv)))
  (and (char? k) k))

(define pango-attr-list-unref
  (let ([f (with-handlers ([exn:fail? (lambda (e) #f)])
             (get-ffi-obj "pango_attr_list_unref" (system-library "libpango-1.0" '("0" "")) (_fun _pointer -> _void)))])
    (or f void)))

;; Keys, through the input method while a text field has the focus. A key the input method took is
;; not told as pressed, so it is not told as released either (rally #60).
(define (hear-keys! gw)
  (define key (gwin-key gw))
  (define down (make-hasheqv))   ; keycode -> the key told as pressed
  (connect! key "key-pressed" key-type
            (lambda (c kv code state data)
              (define k (keyval->key kv))
              (define mods (mods-of state))
              (define unshifted
                (and (char? k) (memq 'shift mods) (unshifted-char code (gtk_event_controller_key_get_group c))))
              (and k (begin (hash-set! down code k) (post! (host-key gw 'key-down k mods unshifted)) #t))))
  (connect! key "key-released" key-up-type
            (lambda (c kv code state data)
              ;; the key as it was pressed: a modifier let go first must not change its name
              (define k (hash-ref down code #f))
              (when k (hash-remove! down code) (post! (host-key gw 'key-up k (mods-of state) #f)))))
  (gtk_widget_add_controller (gwin-area gw) key))

;; What the input method commits and composes, and that the field it is for has the focus with the window.
(define (hear-input-method! gw)
  (define-values (im area) (values (gwin-im gw) (gwin-area gw)))
  (gtk_im_context_set_client_widget im area)
  (gtk_im_context_set_use_preedit im #t)
  (connect! im "commit" commit-type
            (lambda (ctx s data) (unless (gwin-muted? gw) (set-gwin-composing?! gw #f) (post! (host-text gw 'commit s 0 0)))))
  ;; GTK ends a composition with an empty change and then an end: one empty 'compose says it
  (define (compose! s start len)
    (when (and (not (gwin-muted? gw)) (or (gwin-composing? gw) (not (string=? s ""))))
      (set-gwin-composing?! gw (not (string=? s "")))
      (post! (host-text gw 'compose s start len))))
  (connect! im "preedit-changed" void-type
            (lambda (ctx data)
              (define-values (p attrs cursor) (gtk_im_context_get_preedit_string ctx))
              (define s (cast p _pointer _string/utf-8))
              (g_free p)
              (define-values (start len) (if attrs (clause attrs s cursor) (values cursor 0)))
              (when attrs (pango-attr-list-unref attrs))
              (compose! s start len)))
  (connect! im "preedit-end" void-type (lambda (ctx data) (compose! "" 0 0)))
  (define focus (gtk_event_controller_focus_new))
  (connect! focus "enter" void-type (lambda (c data) (when (gwin-input? gw) (gtk_im_context_focus_in im))))
  (connect! focus "leave" void-type (lambda (c data) (when (gwin-input? gw) (gtk_im_context_focus_out im))))
  (gtk_widget_add_controller area focus))

;; The part of a composition that is being converted, as its start and length in characters: GTK says only the cursor, and
;; the input methods show the clause by a background, or, on Wayland with an older GTK, in bold. One that is the whole
;; composition is no part of it, and then the cursor says more: Korean marks the syllable it is making.
(define-cstruct _PangoAttribute ([class _pointer] [start _uint] [end _uint]))
(define-pango pango_attr_list_get_attributes (_fun _pointer -> _pointer))   ; a GSList of copies, ours
(define-pango pango_attribute_destroy (_fun _pointer -> _void))
(define PANGO_ATTR_WEIGHT 4) (define PANGO_ATTR_BACKGROUND 10)
(define (clause attrs s cursor)
  (define bytes (string->bytes/utf-8 s))
  (define end (bytes-length bytes))
  (define all (pango_attr_list_get_attributes attrs))
  (define marks                    ; (list type from to), in bytes
    (let loop ([l all])
      (cond [l (define a (cast (ptr-ref l _pointer 0) _pointer _PangoAttribute-pointer))
               (define mark (list (ptr-ref (PangoAttribute-class a) _int) (min end (PangoAttribute-start a)) (min end (PangoAttribute-end a))))
               (pango_attribute_destroy a)
               (cons mark (loop (ptr-ref l _pointer 'abs NEXT-AT)))]
            [else '()])))
  (when all (g_slist_free all))
  (define (range type)
    (define those (filter (lambda (m) (and (= (car m) type) (< (cadr m) (caddr m)))) marks))
    (and (pair? those) (cons (apply min (map cadr those)) (apply max (map caddr those)))))
  (define r (or (range PANGO_ATTR_BACKGROUND) (range PANGO_ATTR_WEIGHT)))
  (define (characters n) (bytes-utf-8-length bytes #\? 0 n))
  (if (and r (not (equal? r (cons 0 end))))
      (values (characters (car r)) (- (characters (cdr r)) (characters (car r))))
      (values cursor 0)))

(define (set-input-rect! gw r)
  (when r
    (gtk_im_context_set_cursor_location
     (gwin-im gw) (make-GdkRectangle (exact-round (rect-x r)) (exact-round (rect-y r))
                                     (max 1 (exact-round (rect-w r))) (max 1 (exact-round (rect-h r)))))))

(define (set-input-enabled! gw on?)
  (unless (eq? on? (gwin-input? gw))
    (set-gwin-input?! gw on?)
    (call-as-atomic
     (lambda ()
       (cond [on? (gtk_event_controller_key_set_im_context (gwin-key gw) (gwin-im gw))
                  (gtk_im_context_focus_in (gwin-im gw))]
             [else ;; the field has lost the focus already, so what the input method still says would go to the next one
                   (set-gwin-muted?! gw #t)
                   (gtk_im_context_reset (gwin-im gw))
                   (gtk_im_context_focus_out (gwin-im gw))
                   (gtk_event_controller_key_set_im_context (gwin-key gw) #f)
                   (set-gwin-composing?! gw #f)
                   (set-gwin-muted?! gw #f)])))))
;; Before a press is told, as GTK's own text field does: the input method commits or gives up its composition while the field
;; it is for still has the focus, and its events come before the press.
(define (end-composition! gw)
  (when (and (gwin-input? gw) (gwin-composing? gw)) (gtk_im_context_reset (gwin-im gw))))

;; An input method learns and suggests what is typed: it is told of a password (rally #339). An on-screen keyboard hears of
;; it too. Other programs do not see a window's keys on Wayland; on X11 there is no way to keep them out.
(define GTK_INPUT_PURPOSE_FREE_FORM 0) (define GTK_INPUT_PURPOSE_PASSWORD 8)
(define GTK_INPUT_HINT_NONE 0) (define GTK_INPUT_HINT_PRIVATE 2048)
(define (set-secure-input! gw on?)
  (unless (gwin-closed? gw)
    (call-as-atomic
     (lambda ()
       (set-int-property! (gwin-im gw) "input-purpose" (if on? GTK_INPUT_PURPOSE_PASSWORD GTK_INPUT_PURPOSE_FREE_FORM))
       (set-int-property! (gwin-im gw) "input-hints" (if on? GTK_INPUT_HINT_PRIVATE GTK_INPUT_HINT_NONE))))))
