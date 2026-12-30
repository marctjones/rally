#lang racket/base
;; Why something is off (rally #697): where #:enabled? has an off-because (tree/action.rkt), the root shows the reason, in the program's
;; words, and the step that it offers.
;;
;;   the pointer rests on it, or the keyboard comes to it     the reason, as its tooltip (press.rkt, overlays.rkt)
;;   it is pressed, by the pointer or with Space or Return    the reason at once; with an offer, in a small panel with a button for that
;;                                                            step, which has the focus until it is used or left with Escape
;;   the shortcut of a command that is off                    the same where the caret is, but the focus stays, so that what the person
;;                                                            types next goes where it did. The next key takes it away
;;
;; An element whose parts are off by themselves, as a menu's rows, keeps under 'off-at in its data a procedure of a point in it that gives
;; #f, or the part's off-because and its box, in its own coordinates.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" "../../tree/owner.rkt" "../../mechanisms/input.rkt" (only-in "../../tree/keys.rkt" key-lookup)
         "../menu-service.rkt" "state.rkt" "scene.rkt" "offers.rkt" "overlays.rkt" "commands.rkt")
(provide off-at root-note-off! root-explain! root-explain-here! root-explain-element! explain-key! close-explained! note-off-press! off-pressed!)

;; -> what is off at (x, y) over el, its off-because and where it is, or three times #f
(define (off-at r el x y)
  (let up ([a el])
    (define at (and a (element-datum a 'off-at #f)))
    (define found
      (and at (let ([b (element-absolute-bounds a)])
                (define-values (ax ay) (point-within r a x y))
                (at (- ax (rect-x b)) (- ay (rect-y b))))))
    (cond [found (define b (element-absolute-bounds a)) (values a (car found) (rect-translate (cdr found) (rect-x b) (rect-y b)))]
          [a (up (element-parent a))]
          [(and el (element-off-because el)) => (lambda (why) (values el why (element-absolute-bounds el)))]
          [else (values #f #f #f)])))

(define (close-explained! r)
  (define said (root-explained r))
  (when said (root-close-overlay! r (cdr said))))

;; Says why at once. el: what it is said of. before-offer: called once the step is chosen, before it is taken: a menu closes.
(define (root-explain! r el why #:anchor [anchor (lambda () (element-absolute-bounds el))] #:placement [placement 'below] #:focus? [focus? #t]
                       #:before-offer [before-offer void])
  (close-explained! r)
  (define offer (let ([a (off-because-offer why)]) (and a (action-enabled-now? a) a)))
  (cond
    [(and offer (root-menus r))
     (hide-tooltip! r)
     (define (take!)
       (root-close-overlay! r panel)
       (before-offer)
       (root-perform! r offer))
     ;; it is Rally's own, whosever code said that something is off
     (define panel
       (run-as #f (lambda () ((menu-service-explanation (root-menus r)) (off-because-why why) offer take! (lambda () (close-explained! r)) (not focus?)))))
     (root-open-overlay! r panel #:anchor anchor #:placement placement #:kind (if focus? 'menu 'suggestions) #:from el
                         #:focus (and focus? (for/first ([e (in-list (element-descendants panel))] #:when (element-focusable? e)) e)))
     (set-root-explained! r (cons el panel))]
    [else (show-tip! r el (off-tip-text (and (element-off-because el) (property el 'tooltip)) why) anchor placement #:live? #t)])
  (void))
;; The keyboard came to a part of el that is off for why, or that isn't (#f), at where: what was said of another part goes, and what is to be
;; said of this one waits as a tooltip does. With the pointer, 'off-at does that.
(define (root-note-off! r el why where)
  (let ([said (root-explained r)]) (when (and said (eq? (car said) el)) (close-explained! r)))
  (when (root-keyboard? r)
    (if why
        (wait-for-tip! r el (off-because-why why) where 'right (current-inexact-milliseconds))
        (hide-tooltip! r))))
(define (root-explain-element! r el)
  (define why (element-off-because el))
  (when why (root-explain! r el why))
  (and why #t))
;; Of nothing that is shown, as a command that a shortcut named: by the caret, or at what has the focus
(define (root-explain-here! r why)
  (define el (or (root-focused r) (root-element r)))
  (define (where)
    (define all (element-absolute-bounds el))
    (define b (rect-intersect all (rect 0 0 (root-width r) (root-height r))))      ; what of it is in view
    (define c (element-datum el 'caret-rect #f))
    (define caret (and c (rect-intersect b (rect-translate c (rect-x all) (rect-y all)))))
    (if (and caret (not (rect-empty? caret))) caret (rect (+ (rect-x b) 4) (rect-y b) 0 (rect-h b))))
  (root-explain! r el why #:anchor where #:focus? #f))

;; A key that nothing took, which came as pressed with held and stands for e under the key profile (menu bars hear what came): when it is that of a command which is off, says why. -> whether it was
(define (explain-key! r target e pressed held)
  (define why (and (eq? (key-event-type e) 'key-down) (why-key-is-off r target e pressed held)))
  (when why (root-explain-here! r why))
  (and why #t))
;; The nearest from target up: its #:keys, its #:commands, and for a menu bar's shortcuts what is under 'off-key in its data, a procedure of a
;; key and its modifiers.
(define (why-key-is-off r target e pressed held)
  (define-values (key mods) (values (key-event-key e) (key-event-mods e)))
  (let up ([a target])
    (and a
         (or (let ([f (key-lookup (property a 'keys) key mods)]) (and (action? f) (action-off-because f)))
             (key-off-because r a e)
             (let ([bar (element-datum a 'off-key #f)]) (and bar (bar pressed held)))
             (up (element-parent a))))))

;; A press on what is off: it is said on the release, over the same place, as a click is.
(define (note-off-press! r target x y)
  (define-values (el why where) (off-at r target x y))
  (set-root-off-pressed! r (and el (not (element-enabled? el)) el)))
(define (off-pressed! r target)
  (define el (root-off-pressed r))
  (set-root-off-pressed! r #f)
  (when (and el (eq? el target) (still-in r el)) (root-explain-element! r el)))
