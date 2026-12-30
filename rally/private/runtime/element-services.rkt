#lang racket/base
;; What an element asks of the root it is in (layer 5; docs/DESIGN.md section 5): the focus, overlays, time, the theme it is drawn
;; with. Primitives, controls and the paint kit require this; what a host does with a root is in root.rkt.
;;
;;   element-root-of el -> the root el's tree is in, or #f (a tree no root holds)
;;   fire!  (an element sends itself an event, routed as input is)
;;   root-focus!  root-focused  root-hit
;;   element-frame-time el  the time of the frame that is being made or painted, in ms, or #f: outside one, and in a root whose
;;                         #:clock is #f, where nothing moves
;;   element-may-move? el  whether el is in a root with a clock
;;   element-animate! el kinds   el shows something that is not there yet: kinds are marked in the next frame, which is asked
;;                         for. Nobody asking, no frames (moving.rkt, for what an element shows on the way)
;;   element-wake! el ms proc   (proc now) once, ms from now, if el is still in a root: a repeat while a button is held
;;   element-after-layout! el proc   (proc) once, when this frame's layout is done: for what a layout finds must
;;                         happen and may run application code (the focus moves), which must not change a tree
;;                         that is being laid out. Not in a root: nothing.
;;   element-sight el      what the ancestors that clip leave in sight of el, in its coordinates (rally #615)
;;   element-watch-sight! el proc   (proc) in each frame once the layout is done, #f for no more: for a painter that draws only what is in sight
;;   root-open-overlay! r el #:anchor a #:placement p #:kind k   a popup (root/state.rkt says what each kind does)
;;   root-add-frame-hook! r h   (h r) at the end of each frame; root-remove-frame-hook! r h
;;   root-add-key-hook! r h     (h type key mods) -> #t when it took the key: offered every key before
;;                         the focused element, newest hook first, as a menu bar's shortcuts and Alt
;;                         are (a drawn menu bar, elements/menu-strip.rkt); root-remove-key-hook! r h
;;   element-keep-keys! el keys the keys, as keys.rkt has them, that nothing inside el gets while the focus is in there: such a key
;;                         goes to el first, with its #:keys, and on to what el is in, as if el had the focus (rally #407). For
;;                         what holds something that is not to be trusted with them; the outermost that keeps a key gets it
;;   root-menus r   what makes a menu (menu-service.rkt), for an element that opens one of its own; an error in a root with none
;; Context menus: a right-button press, Shift-F10 or the Menu key sends 'context-menu to the element
;; under the pointer or with the focus. When no handler takes it, the nearest element (it or an
;; ancestor) whose 'context-menu property is set gets the menu: the property is a list of actions, or a
;; procedure, of nothing or of the element, that gives one or a menu element (`menu`), and
;; the root opens it at the pointer as an overlay of the kind 'menu, which takes the focus. While it is open the element it
;; opened at has the state 'menu, so that one which shows a selection only with the focus can go on showing it.
;; Tooltips: when the pointer rests tooltip-delay ms on an element (or a descendant of one) whose
;; 'tooltip property is a string, the root shows it below the pointer as an overlay of the kind 'tooltip; a
;; press, a key, leaving or moving to another element hides it.
;; What is off and says why (tree/action.rkt's off-because): root-explain! shows the reason and the step it offers beside an element,
;; root-explain-element! for one that is off itself, and root-explain-here! where the person is (root/off.rkt).
(require "../base/contract.rkt" "../base/geom.rkt" "../tree/element.rkt" (only-in "../tree/action.rkt" edits/c off-because?) "../mechanisms/input.rkt"
         (only-in "../tree/keys.rkt" key-spec/c) "menu-service.rkt" "root/state.rkt" "root/scene.rkt" "root/route.rkt" "root/overlays.rkt" "root/commands.rkt" "root/off.rkt")
(define real/c (and/c real? (not/c negative?)))
(provide
 (contract-out
  [element-frame-time (-> element? (or/c #f real?))]
  [element-may-move? (-> element? boolean?)]
  [element-animate! (-> element? (listof (or/c 'measure 'arrange 'paint)) void?)]
  [root? (-> any/c boolean?)]
  [root-perform! (->* (root? procedure?) (#:from (or/c #f element?)) any)]
  [rename root-menus* root-menus (-> root? menu-service?)]
  [root-edits (->* (root?) (#:from (or/c #f element?)) edits/c)]
  [root-focus! (-> root? (or/c #f element?) any)]
  [root-explain! (->* (root? element? off-because?)
                      (#:anchor (or/c rect? (-> rect?)) #:placement (or/c 'below 'right 'pointer) #:focus? any/c #:before-offer (-> any)) void?)]
  [root-note-off! (-> root? element? (or/c #f off-because?) rect? void?)]
  [root-explain-here! (-> root? off-because? void?)]
  [root-explain-element! (-> root? element? boolean?)]
  [element-root-of (-> element? (or/c #f root?))]
  [root-focused (-> root? (or/c #f element?))]
  [root-hit (-> root? real? real? (or/c #f element?))]
  [fire! (-> element? event? any)]
  [element-theme (-> element? any/c)]
  [element-shown-bounds (-> element? rect?)]
  [element-sight (-> element? rect?)]
  [element-watch-sight! (-> element? (or/c #f (-> any)) void?)]
  [root-open-overlay! (->* (root? element? #:anchor (or/c rect? (-> rect?)))
                           (#:placement (or/c 'below 'right 'pointer) #:kind overlay-kind/c
                            #:on-dismiss (-> any) #:focus (or/c #f element?) #:from (or/c #f element?)
                            #:pass-through (or/c #f element?))
                           any)]
  [root-close-overlay! (-> root? element? any)]
  [root-dismiss-overlay! (-> root? element? any)]
  [overlay-kind/c flat-contract?]
  [rename root-overlays* root-overlays (-> root? (listof element?))]
  [element-wake! (->* (element? real/c (or/c #f (-> real? any))) (#:from real?) void?)]
  [element-after-layout! (-> element? (-> any) void?)]
  [element-keep-keys! (-> element? (listof key-spec/c) void?)]
  [root-add-frame-hook! (-> root? procedure? void?)]
  [root-remove-frame-hook! (-> root? procedure? void?)]
  ;; type, key and mods. Not a function contract: it would keep a wrapped hook, which root-remove-key-hook! does not find
  [root-add-key-hook! (-> root? (and/c procedure? (procedure-arity-includes/c 3)) void?)]
  [root-remove-key-hook! (-> root? procedure? void?)]))
