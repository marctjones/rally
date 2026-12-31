#lang racket/base
;; The overlays, opened and closed, and the focus, which each of the two moves of the other's: a menu takes the focus and gives it
;; back, and suggestions close when it goes elsewhere.
(require "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt" "state.rkt" "damage.rkt" "route.rkt" "contacts.rkt"
         "popups.rkt" "../../base/geom.rkt" "../../mechanisms/tooltip.rkt" (only-in "../../mechanisms/menu-bar.rkt" shortcut->string) (only-in "../../base/words.rkt" word)
         (only-in "../../tree/keys.rkt" pressed-chord pressed-chords)
         (only-in "../../tree/owner.rkt" current-owner))
(provide root-focused root-focus! note-input! root-open-overlay! root-close-overlay! dismiss! root-dismiss-overlay! dismiss-suggestions!
  root-dismiss-overlays! hide-tooltip! (struct-out tip-wait) wait-for-tip! show-tip! tooltip-delay off-tip-text (struct-out keys-held) keys-awaited hold-keys! end-keys! tell-of-keys!)

;; The element with the focus: in the tree, or awaited there by the next frame.
(define (root-focused r) (if (root-focus-awaited? r) (root-focus r) (still-in r (root-focus r))))

;; el may be one that the next frame adds (a view a signal was just set to, which its signal-view makes
;; or places in layout): it has the focus from now, keys included, and keeps it if that frame adds it.
;; Suggestions leave the focus where it is, so nothing in them takes it; and they go when it goes elsewhere.
(define (root-focus! r el)
  (unless (and el (for/or ([o (in-list (root-overlays r))]) (and (eq? (overlay-kind o) 'suggestions) (within? el (overlay-element o)))))
    (move-focus! r el)))
(define (move-focus! r el)
  (set-root-focus-awaited?! r (and el (not (still-in r el))))
  (unless (eq? el (root-focus r))
    (define old (root-focus r))
    (set-root-focus! r el)
    (end-keys! r)
    (set-root-accessibility-dirty?! r #t)      ; the two elements are marked as their states change
    ((root-request r))
    (when (and old (let ([t (or (root-tip r) (let ([p (root-tip-pending r)]) (and p (list (tip-wait-owner p)))))]) (and t (eq? (car t) old)))) (hide-tooltip! r))
    (when old (remove-state! old 'focused) (remove-state! old 'focus-visible) (route! r old (make-focus-event 'blur)))
    (when el
      (for ([a (in-list (element-ancestors el))] #:when (property a 'roving))
        (hash-set! (element-data a) 'roving-current el))
      (add-state! el 'focused)
      (when (root-keyboard? r) (add-state! el 'focus-visible))
      (route! r el (make-focus-event 'focus))
      ;; the keyboard came to something that is off: it says why, as it does to a pointer that rests on it
      (define why (and (root-keyboard? r) (element-off-because el)))
      (when why (wait-for-tip! r el (off-tip-text (property el 'tooltip) why) (lambda () (element-absolute-bounds el)) 'below (current-inexact-milliseconds))))
    (dismiss-suggestions! r el)))

;; The person used the keyboard, or the pointer. The focus shows its ring ('focus-visible) to who is moving it with
;; keys, and one a press gave does not (#269); a program that moves it leaves this as it is, so a dialog opened by a
;; click starts without a ring and one opened by a key with it.
(define (note-input! r keyboard?)
  (unless (eq? keyboard? (root-keyboard? r))
    (set-root-keyboard?! r keyboard?)
    (define f (root-focus r))
    (when f (if keyboard? (add-state! f 'focus-visible) (remove-state! f 'focus-visible)))))

;; An overlay is a tree of its own, so it is under the window's theme and direction, not those of the part of
;; the window it belongs to. from is the element it opens for: el takes its theme and its direction, unless el
;; was given its own. What was taken is remembered, so that the next opening, from elsewhere, takes anew.
(define (take-context! el from)
  (define given (hash-ref (element-data el) 'overlay-context (hasheq)))
  (define now
    (for/fold ([h given]) ([name (in-list '(theme direction))])
      (define-values (own src) (property-source el name))
      (cond
        [(and (eq? src 'argument) (not (eq? own (hash-ref given name (void))))) h]   ; its own
        [else
         (define v (if (eq? name 'theme) (element-theme from) (property from name)))
         (unless (and (eq? src 'argument) (eq? own v)) (set-property! el name v))
         (hash-set h name v)])))
  (hash-set! (element-data el) 'overlay-context now))

;; Opens el as an overlay beside anchor by placement. focus: an element in it to focus, or #f. from: the element
;; it opens for, whose theme and direction it takes. pass-through: the element that hears the moves over it meanwhile.
(define (root-open-overlay! r el #:anchor anchor #:placement [placement 'below] #:kind [kind 'menu]
                            #:on-dismiss [on-dismiss void] #:focus [focus #f] #:from [from #f]
                            #:pass-through [pass-through #f])
  (check-free! 'root-open-overlay! el)
  ;; an overlay is a tree of its own; what may be done in it by a door's client goes by the element it was opened for (rally #526)
  (when from (take-context! el from) (hash-set! (element-data el) 'opened-for from))
  (set-element-host! el (root-host r))
  (set-root-overlays! r (cons (overlay el anchor placement kind on-dismiss (root-focus r) from pass-through (current-owner))
                              (root-overlays r)))
  (mark-opener! r from)
  (invalidate-subtree! el '(measure paint style accessibility))
  (set-root-layout?! r #t)
  ;; nothing is under the pointer in a tooltip, so what it is said of stays what the pointer is over
  (unless (eq? kind 'tooltip) (set-hover! r #f))
  ;; nothing behind a modal one keeps the keys, also when nothing in it takes them
  (when (or focus (eq? kind 'modal)) (root-focus! r focus))
  ((root-request r)))
(define (root-close-overlay! r el)
  (define o (overlay-of r el))
  (when o
    ;; what was said of something in it goes with it
    (let ([tip (root-tip r)]) (when (and tip (within? (car tip) el)) (hide-tooltip! r)))
    (let ([said (root-explained r)])
      (when said
        (cond [(eq? (cdr said) el) (set-root-explained! r #f)]
              [(within? (car said) el) (root-close-overlay! r (cdr said))])))
    (leave-surface! r el)
    (set-root-overlays! r (remq o (root-overlays r)))
    (mark-opener! r (overlay-from o))
    (note-damage! r el)
    (hash-remove! (element-data el) 'effect)      ; opened again, it arrives again
    (hash-remove! (element-data el) 'opened-for)
    ;; a press inside the popup ends with it; one elsewhere (a thumb held while a tooltip goes) goes on
    (release-captures! r (lambda (cap) (within? cap el)))
    (unless ((of-kind? 'tooltip) o) (set-hover! r #f))
    (set-element-host! el #f)
    (let ([at (element-datum el 'opened-at #f)]) (when at (remove-state! at 'menu)))
    (set-root-accessibility-dirty?! r #t)
    (when (let ([f (root-focus r)]) (if f (within? f el) ((of-kind? 'modal) o)))
      (root-focus! r (still-in r (overlay-return-focus o))))
    ((root-request r))))
;; What opened an overlay may say that it is open: the element it opens for, the one that is in, and the field that keeps the
;; focus while its suggestions show.
(define (mark-opener! r from)
  (for ([el (in-list (list from (and from (element-parent from)) (root-focus r)))] #:when el) (mark-accessibility! r el)))
;; Closes one that the person, or the host, is done with, and tells whoever opened it.
(define (dismiss! r o)
  (root-close-overlay! r (overlay-element o))
  (perform #:name 'on-dismiss #:element (overlay-element o) #:owner (overlay-owner o) (overlay-on-dismiss o)))
(define (root-dismiss-overlay! r el) (let ([o (overlay-of r el)]) (when o (dismiss! r o))))
;; What an overlay opened for. An element that takes no room (a popup) stands for the one it is in.
(define (opened-for o)
  (define from (overlay-from o))
  (if (and from (element-type-out-of-flow? (element-type from))) (element-parent from) from))
;; Closes the suggestions that el, where the pointer or the focus now is (or #f), is outside of.
(define (dismiss-suggestions! r el)
  (for ([o (in-list (filter (of-kind? 'suggestions) (root-overlays r)))])
    (define for-it (opened-for o))
    (unless (and el (or (within? el (overlay-element o)) (and for-it (within? el for-it))))
      (dismiss! r o))))

;; What a person's turning to something else does, as a press on the title bar or in another program: menus and
;; suggestions close, as for a press outside them, and so does a tooltip.
(define (root-dismiss-overlays! r)
  (hide-tooltip! r)
  (end-keys! r)
  (for ([o (in-list (filter (of-kind? 'menu 'suggestions) (root-overlays r)))]) (root-dismiss-overlay! r (overlay-element o))))
;; What rests until due, and is then shown beside anchor
(struct tip-wait (owner text anchor placement due))
(define tooltip-delay 500)
(define (wait-for-tip! r owner text anchor placement now)
  (hide-tooltip! r)
  (set-root-tip-pending! r (tip-wait owner text anchor placement (+ now tooltip-delay)))
  ((root-request r)))      ; the host is to know when it is due
;; live?: assistive technology says it, as it stands for something that the person did and not for what they came to
(define (show-tip! r owner text anchor placement #:live? [live? #f])
  (hide-tooltip! r)
  (define tip (make-tooltip text (element-theme owner) #:live (and live? 'polite)))
  (set-root-tip! r (cons owner tip))
  (root-open-overlay! r tip #:anchor anchor #:placement placement #:kind 'tooltip #:from owner
                      #:on-dismiss (lambda () (set-root-tip! r #f))))
;; What the tooltip of something that is off says: its own, and why
(define (off-tip-text tooltip why)
  (define own (and (string? tooltip) (not (string=? tooltip "")) tooltip))
  (if own (string-append own "\n" (off-because-why why)) (off-because-why why)))
(define (hide-tooltip! r)
  (set-root-tip-pending! r #f)
  (define shown (root-tip r))
  (when shown (root-dismiss-overlay! r (cdr shown))))

;; The keys of a sequence that were pressed so far (rally #573), while the root waits for the next. pressed: each as pressed-chords has it,
;; for current-keys-before; chords: each as it is shown; from: where the next one goes in place of the element with the focus, or #f; sign: the
;; box at the window's foot that shows them.
(struct keys-held (pressed chords from sign))
(define (hold-keys! r before key mods from)
  (define chords (append (if before (keys-held-chords before) '()) (list (pressed-chord key mods))))
  (define sign (show-sign! r (word 'keys-so-far (chords->string chords))))
  (set-root-keys-held! r (keys-held (append (if before (keys-held-pressed before) '()) (list (pressed-chords key mods))) chords from sign)))
(define (chords->string chords) (shortcut->string (if (null? (cdr chords)) (car chords) (cons 'sequence chords))))
;; They were all, or the person went elsewhere.
(define (end-keys! r)
  (define held (root-keys-held r))
  (when held
    (set-root-keys-held! r #f)
    (root-close-overlay! r (if (keys-held? held) (keys-held-sign held) held))))
(define (keys-awaited r) (let ([held (root-keys-held r)]) (and (keys-held? held) held)))
;; Says for a moment that nothing goes by these keys, or until the next key or press. The root holds the sign alone then.
(define told-ms 1500)
(define (tell-of-keys! r before key mods)
  (define sign (show-sign! r (word 'keys-do-nothing (chords->string (append (keys-held-chords before) (list (pressed-chord key mods)))))))
  (set-root-keys-held! r sign)
  (element-wake! sign told-ms (lambda (_now) (when (eq? sign (root-keys-held r)) (end-keys! r)))))
;; At the foot of the window, where the reading begins. It is told to a screen reader.
(define (show-sign! r text)
  (define theme (root-theme* r))
  (define sign (make-tooltip text theme #:live 'polite))
  (define at (rect 8 (max 0 (- (root-height r) (tooltip-height theme) 8)) 0 0))
  (root-open-overlay! r sign #:anchor at #:placement 'pointer #:kind 'tooltip #:from (root-element r))
  sign)
