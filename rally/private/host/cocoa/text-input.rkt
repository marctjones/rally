#lang racket/base
;; Keys and the input method, and the keyboard kept from other programs while a password is typed (layer 3, macOS only).
(require ffi/unsafe "ffi.rkt" "app.rkt" "../native/backend.rkt" "secure-input.rkt"
         (only-in ffi/unsafe/custodian register-custodian-shutdown) (only-in "../../tree/key-profile.rkt" profile-uses?) "window-state.rkt" "pointer.rkt")
(provide current-key composing? key-down key set-composition! insert-text! utf16-length utf16->index set-input-enabled! secure
         set-secure-input!)

(import-class NSArray)

;; ---- keys and the input method ----------------------------------------------------------------------
;; A key that types (no Command or Control, not a named key), and every key while a composition is
;; in progress, goes through the input method ([view interpretKeyEvents:]), which answers with
;; insertText: (text: an ordinary key's character, a dead key's letter, a conversion's result),
;; setMarkedText: (the composition so far, which the text field draws inline) or
;; doCommandBySelector: (not text: delivered as the key it was). Other keys go straight to Rally.
;; Option types signs of its own, dead keys among them. Where the key profile has a use for Option with a key (tree/key-profile.rkt),
;; that key goes to Rally as itself instead: Option-F is f with alt, not ƒ. Not so a later key of a sequence.

(define current-key #f) ; the key event being interpreted

(define (composing? view) (let ([w (owner-of view)]) (and w (window-composition w) #t)))

(define (key-down view e)
  (define mods (event-mods e))
  (define typing? (and (null? (remq 'shift (remq 'alt mods))) (not (mac-key->rally (tell #:type _ushort e keyCode)))))
  (cond
    [(and typing? (memq 'alt mods) (not (composing? view)) (without-option e mods))
     => (lambda (c) (queue-event! (host-key (owner-of view) 'key-down c mods (and (memq 'shift mods) (typed-with e 0)))))]
    [(or (composing? view)
         typing?)
     (set! current-key e)
     (tellv view interpretKeyEvents: (tell NSArray arrayWithObject: e))
     (set! current-key #f)]
    [else (key view e 'key-down)]))

;; What the key types without Option, where the profile in use wants that; else #f
(define (without-option e mods)
  (define c (typed-with e (if (memq 'shift mods) shift-flag 0)))
  (and c (profile-uses? c mods) c))
(define shift-flag (arithmetic-shift 1 17))
(define (typed-with e flags) (one-character (tell #:type _NSString e charactersByApplyingModifiers: #:type _NSUInteger flags)))
(define (one-character s) (and (string? s) (= 1 (string-length s)) (string-ref s 0)))

;; e as Rally's key: a named key, the character typed, or (with Command or Control) the key's own
;; character, so Command-Shift-Z is z with shift. A key with Shift also says what it types without it, in the
;; layout in use, so Shift-Command-7 is heard as that whatever Shift makes the 7.
(define (key view e type)
  (define w (owner-of view))
  (when w
    (define mods (event-mods e))
    (define named (mac-key->rally (tell #:type _ushort e keyCode)))
    (define k (cond [named named]
                    [(or (memq 'control mods) (memq 'meta mods))
                     (let ([c (one-character (tell #:type _NSString e charactersIgnoringModifiers))]) (and c (char-downcase c)))]
                    [else (one-character (tell #:type _NSString e characters))]))
    (define unshifted
      (and (not named) (memq 'shift mods) (typed-with e 0)))
    (when k (queue-event! (host-key w type k mods unshifted)))))

(define (set-composition! view text start len)
  (define w (owner-of view))
  (when w
    (set-window-composition! w (and (positive? (string-length text)) (vector text start len)))
    (queue-event! (host-text w 'compose text start len))))

(define (insert-text! view s)
  (define w (owner-of view))
  (when w
    (define had? (and (window-composition w) #t))
    (set-window-composition! w #f)
    (define e current-key)
    (cond
      ;; an ordinary key: its own key-down, so key bindings see it
      [(and e (not had?) (= 1 (string-length s)) (equal? s (tell #:type _NSString e characters)))
       (key view e 'key-down)]
      [(or had? (positive? (string-length s))) (queue-event! (host-text w 'commit s 0 0))]
      [else (void)])))

;; The input method's ranges count UTF-16 units; Racket strings count characters.
(define (char-units c) (if (> (char->integer c) #xFFFF) 2 1))
(define (utf16-length s) (for/sum ([c (in-string s)]) (char-units c)))
(define (utf16->index s u)
  (let loop ([k 0] [at 0])
    (if (or (>= k (string-length s)) (>= at u)) k (loop (add1 k) (+ at (char-units (string-ref s k)))))))

;; Every typing key goes through the input method anyway; what ends with a field is its composition.
(define (set-input-enabled! w on?)
  (when (and (not on?) (not (window-closed? w)) (window-composition w))
    (set-window-composition! w #f)
    (with-autorelease (tellv (tell (window-ns-view w) inputContext) discardMarkedText))))

;; ---- passwords -----------------------------------------------------------------------------------------

(define-carbon EnableSecureEventInput (_fun -> _int32))
(define-carbon DisableSecureEventInput (_fun -> _int32))
(define secure (make-secure-input EnableSecureEventInput DisableSecureEventInput))
(add-active-hook! (lambda (on?) (secure-input-active! secure on?)))
(void (register-custodian-shutdown secure secure-input-off! #:at-exit? #t))

;; As AppKit's own password field: other programs do not see the keys, and only keyboards that type letters as they are
;; can be chosen, not an input method, which shows what is typed.
(define-appkit NSAllRomanInputSourcesLocaleIdentifier _id)
(define (set-secure-input! w on?)
  (unless (window-closed? w)
    (secure-input-wanted! secure w on?)
    (with-autorelease
      (tellv (tell (window-ns-view w) inputContext) setAllowedInputSourceLocales:
             (and on? (tell NSArray arrayWithObject: NSAllRomanInputSourcesLocaleIdentifier))))))
