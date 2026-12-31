#lang racket/base
;; The root (layer 3; design §5, "The frame"): owns one element tree in one surface, runs the
;; frame, paints damage, and routes input. Handlers only mark things dirty; a frame then runs its
;; phases in order, each skipped when nothing asked for it: style resolution, layout, damage. No
;; observer sees a half-updated tree.
;;
;;   (make-root el #:width w #:height h #:scale s #:theme t #:request-frame thunk)
;;   root-close! r         the root is done with: its trees leave it, and what lives while attached ends
;;   root-resize!  root-frame! (-> damage rects)  root-paint!  root-needs-frame?
;;   root-pointer!  root-key!  root-focus!  root-focused  root-hovered  root-hit  focus-order
;;   root-set-theme! r t   switch the theme (a value or a thunk); root-theme-changed! r, when a
;;                         thunk's answer changed (the system went dark): both restyle everything
;;   root-set-menus! r menus   what makes its menus (menu-service.rkt); without it a context menu has to be an element
;;   root-tick! r now  root-next-deadline r   time: a host calls root-tick! at the deadline (ms)
;;   root-text-input! r type text #:start #:length   an input method's composition or committed
;;                         text (input.rkt's text-event), to the focused element
;;   root-caret-rect r     the focused element's caret in surface coordinates, or #f: where a host
;;                         puts the input method's candidate window. An element that has a caret
;;                         keeps it, in its own coordinates, under 'caret-rect in its data when it paints.
;;
;; Drag and drop (drag.rkt): a left press that moves on an element that says what it #:drags starts a drag; the nearest
;; element under the pointer whose #:drop takes it is its target and has the state 'drop-target.
;;   (root-drag-over! r x y data)  (root-drop! r x y data)  (root-drag-leave! r)   for a host, a drag from elsewhere;
;;                         -> the action it would have, or had
;;   (root-set-drag-out! r proc)   proc is offered the root's own drag as it leaves the window; when it gives true the
;;                         system has it, and the host calls (root-drag-ended! r action) at its end
;;
;; t is a theme value (theme.rkt) or a thunk giving one (an application's source that follows light
;; and dark); it is the root's inherited 'theme, so a subtree may carry another.
;; Damage is kept as at most six rectangles in surface coordinates (geom.rkt's merge-damage).
;;
;; This module is what the rest of Rally requires of it, with the contracts. What an element asks of the root it is in is in
;; element-services.rkt, which this one gives too. The work is in root/, a module for each part of it, the lowest first:
;;   state.rkt      the struct, and what every part asks of it      scene.rkt     where things show, past their bounds too
;;   damage.rkt     what is to be painted again                     effects.rkt   shadows, opacity, filters, materials
;;   glass.rkt      what blurs, and what the system lays behind     paint.rkt     drawing the elements on a frame
;;   leaving.rkt    what still shows of what left                   popups.rkt    where the overlays go
;;   frame.rkt      one frame, in its order
;;   route.rkt      what is at a point, and who hears an event      contacts.rkt  the pointers that are down, the hover
;;   overlays.rkt   overlays, and the focus that they move          commands.rkt  editing commands, context menus
;;   drag.rkt       drag and drop                                   press.rkt     a press, a move, a release, the wheel
;;   fingers.rkt    taps, scrolls, long presses                     pointer.rkt   what a host tells of the pointer
;;   keys.rkt       where a key goes; Tab and the arrows            time.rkt      what is due
;;   open.rkt       a root made and closed
(require "../base/contract.rkt" "../base/geom.rkt" "../base/cursor.rkt" "../tree/element.rkt"
         "../tree/drag.rkt" "../tree/keys.rkt" "../mechanisms/input.rkt" "../drawing/theme.rkt" (only-in "../drawing/gfx.rkt" gfx?) "../drawing/drawing-backend.rkt" (only-in "../drawing/material.rkt" backdrop?) "element-services.rkt" (only-in "menu-service.rkt" menu-service?)
         (only-in "root/state.rkt" set-root-surface! root-element root-width root-height root-scale root-accessibility-dirty? set-root-accessibility-dirty?!
                  set-root-drag-out! set-root-popups! set-root-menus! root-popup-damage set-root-theme-maker! set-root-watcher! window-watcher window-watcher?
                  struct:window-watcher window-watcher-on-event window-watcher-on-frame window-watcher-on-pointer window-watcher-paint
                  window-watcher-on-close set-root-made-hook! frame-work frame-work? struct:frame-work frame-work-ms frame-work-layouts
                  frame-work-paints frame-work-damage add-damage-now! popup-host popup-host? struct:popup-host popup-host-room popup-host-place!
                  popup-host-close! popup-margins/c all-roots root-theme* root-set-theme! root-renew-theme! root-theme-changed!
                  root-accessibility-changed! everywhere root-hovered root-modal)
         (only-in "root/scene.rkt" scene-of)
         (only-in "root/glass.rkt" root-set-backdrops!)
         (only-in "root/paint.rkt" root-paint! root-paint-popup! record-element current-replay-check paint-element root-paint-element!)
         (only-in "root/overlays.rkt" root-dismiss-overlays!)
         (only-in "root/drag.rkt" root-drag-preview root-drag-over! root-drag-leave! root-drop! root-dragged root-drag-ended!)
         (only-in "root/open.rkt" make-root root-close!)
         (only-in "root/frame.rkt" root-needs-frame? root-resize! root-frame! root-natural-size)
         (only-in "root/overlays.rkt" tooltip-delay)
         (only-in "root/keys.rkt" focus-order root-key! root-text-input! root-caret-rect)
         (only-in "root/pointer.rkt" root-cursor root-pointer! root-cancel-pointers! root-gesture!)
         (only-in "root/time.rkt" root-next-deadline root-tick! root-tooltip))
(define real/c (and/c real? (not/c negative?)))
(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))
(provide
 (all-from-out "element-services.rkt")
 tooltip-delay
 (contract-out
  [make-root (->* (element?) (#:width real/c #:height real/c #:scale (and/c real? positive?)
                              #:theme (or/c #f theme/c) #:request-frame (-> any)
                              #:clock (or/c #f (-> real?)))
                  root?)]
  [root-close! (-> root? void?)]
  [all-roots (-> (listof root?))]
  [root-element (-> root? element?)]
  [root-width (-> root? real/c)]
  [root-height (-> root? real/c)]
  [root-scale (-> root? (and/c real? positive?))]
  [root-resize! (->* (root? real/c real/c) ((and/c real? positive?)) void?)]
  [root-frame! (-> root? (listof rect?))]
  [root-natural-size (->* (root?) ((or/c #f (>=/c 0))) (values real? real?))]
  [root-paint! (->* (root? frame?) ((or/c #f (listof rect?))) boolean?)]
  [root-needs-frame? (-> root? boolean?)]
  [struct popup-host ([room (-> (values real? real?))]
                      [place! (-> element? rect? real? real? symbol? (or/c 'ltr 'rtl) popup-margins/c (values real? real?))]
                      [close! (-> element? any)])]
  [rename set-root-popups! root-set-popup-host! (-> root? (or/c #f popup-host?) void?)]
  [root-set-backdrops! (-> root? (listof symbol?) (-> (listof backdrop?) any) void?)]
  [root-popup-damage (-> root? (listof (cons/c element? (listof rect?))))]
  [root-paint-popup! (-> root? element? frame? (listof rect?) boolean?)]
  [root-dismiss-overlays! (-> root? void?)]
  [root-pointer! (->* (root? (or/c 'pointer-down 'pointer-up 'pointer-move 'pointer-leave 'pointer-cancel 'wheel) real? real?)
                      (#:button (or/c 'left 'right 'middle) #:clicks exact-positive-integer? #:mods mods/c
                       #:dx real? #:dy real? #:device device/c #:id exact-nonnegative-integer? #:pressure pressure/c
                       #:phase wheel-phase/c #:time real?)
                      any)]
  [root-cancel-pointers! (-> root? void?)]
  [root-gesture! (->* (root? gesture-type/c real? real?)
                      (#:phase gesture-phase/c #:scale (and/c real? positive?) #:angle real? #:direction swipe-direction/c
                       #:mods mods/c #:time real?)
                      any)]
  [root-key! (->* (root? (or/c 'key-down 'key-up 'char) key/c) (#:mods mods/c #:unshifted (or/c #f char?)) any)]
  [root-text-input! (->* (root? (or/c 'compose 'commit) string?)
                         (#:start exact-nonnegative-integer? #:length exact-nonnegative-integer?) any)]
  [root-drag-over! (->* (root? real? real? drag-data?) (#:actions (non-empty-listof drop-action/c) #:mods mods/c) (or/c #f drop-action/c))]
  [root-drag-leave! (-> root? void?)]
  [root-drop! (->* (root? real? real? drag-data?) (#:actions (non-empty-listof drop-action/c) #:mods mods/c) (or/c #f drop-action/c))]
  [root-dragged (-> root? (or/c #f drag-data?))]
  [root-drag-ended! (-> root? (or/c #f drop-action/c) void?)]
  [rename set-root-drag-out! root-set-drag-out! (-> root? (-> drag? any/c) void?)]
  [root-drag-preview (-> root? (or/c #f element?))]
  [root-paint-element! (-> root? element? frame? boolean?)]
  [root-caret-rect (-> root? (or/c #f rect?))]
  [root-hovered (-> root? (or/c #f element?))]
  [root-cursor (-> root? cursor/c)]
  [focus-order (-> root? (listof element?))]
  [root-set-theme! (-> root? (or/c #f theme/c) void?)]
  [root-theme-changed! (-> root? void?)]
  [rename root-theme* root-current-theme (-> root? theme?)]
  [root-renew-theme! (-> root? theme? void?)]
  [set-root-theme-maker! (-> root? (or/c #f (-> (or/c #f theme/c))) void?)]
  [struct window-watcher ([on-event (-> event? (or/c #f element?) (-> any/c any))] [on-frame (-> frame-work? any)]
                        [on-pointer (-> symbol? real? real? any/c)] [paint (-> any/c any)] [on-close (-> any)])]
  [rename set-root-menus! root-set-menus! (-> root? (or/c #f menu-service?) void?)]
  [set-root-made-hook! (-> (or/c #f (-> root? any)) void?)]
  [struct frame-work ([ms real?] [layouts exact-nonnegative-integer?] [paints exact-nonnegative-integer?] [damage (listof rect?)])]
  [rename set-root-watcher! root-watch! (-> root? (or/c #f window-watcher?) void?)]
  [rename add-damage-now! root-damage! (-> root? rect? void?)]
  [root-modal (-> root? (or/c #f element?))]
  [root-tick! (-> root? real? any)]
  [root-next-deadline (-> root? (or/c #f real?))]
  [root-tooltip (-> root? (or/c #f element?))]
  [root-accessibility-dirty? (-> root? boolean?)]
  [set-root-accessibility-dirty?! (-> root? boolean? void?)]
  [root-accessibility-changed! (-> root? any)]))

;; For pages.rkt: draws the whole tree on g, whatever the root's size, with nothing over it. It may be scrolled and drawn again, a page
;; at a time: the next frame then measures with this g.
(module+ printing
  (provide (contract-out [root-draw-tree! (-> root? gfx? void?)]))
  (define (root-draw-tree! r g) (set-root-surface! r g) (void (paint-element (root-element r) g everywhere 0 0 #f (scene-of r)))))

(module+ checking
  (provide record-element (contract-out [current-replay-check (parameter/c (or/c #f (-> element? list? list? any)))])))
(module+ checked (require (submod "element-services.rkt" checked)) (provide (all-from-out (submod "element-services.rkt" checked))))
