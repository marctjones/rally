#lang racket/base
;; The root (layer 3; design §5, "The frame"): owns one element tree in one surface, runs the
;; frame, paints damage, and routes input. Handlers only mark things dirty; a frame then runs its
;; phases in order, each skipped when nothing asked for it: style resolution, layout, damage. No
;; observer sees a half-updated tree.
;;
;;   (make-root el #:width w #:height h #:scale s #:theme t #:request-frame thunk)
;;   root-close! r         the root is done with: its trees leave it, and what lives while attached ends
;;   root-resize!  root-frame! (-> damage rects)  root-paint!  root-needs-frame?
;;   element-frame-time el  the time of the frame that is being made or painted, in ms, or #f: outside one, and in a root whose
;;                         #:clock is #f, where nothing moves
;;   element-may-move? el  whether el is in a root with a clock
;;   element-animate! el kinds   el shows something that is not there yet: kinds are marked in the next frame, which is asked
;;                         for. Nobody asking, no frames (moving.rkt, for what an element shows on the way)
;;   root-pointer!  root-key!  root-focus!  root-focused  root-hovered  root-hit  focus-order
;;   element-root-of el -> the root el's tree is in, or #f (a tree no root holds)
;;   fire!  (an element sends itself an event, routed as input is)
;;   root-set-theme! r t   switch the theme (a value or a thunk); root-theme-changed! r, when a
;;                         thunk's answer changed (the system went dark): both restyle everything
;;   root-open-overlay! r el #:anchor a #:placement p #:kind k   a popup (below)
;;   root-tick! r now  root-next-deadline r   time: a host calls root-tick! at the deadline (ms)
;;   element-wake! el ms proc   (proc now) once, ms from now, if el is still in a root: a repeat while a button is held
;;   element-after-layout! el proc   (proc) once, when this frame's layout is done: for what a layout finds must
;;                         happen and may run application code (the focus moves), which must not change a tree
;;                         that is being laid out. Not in a root: nothing.
;;   root-add-frame-hook! r h   (h r) at the end of each frame; root-accessibility-dirty? (below)
;;   root-add-key-hook! r h     (h type key mods) -> #t when it took the key: offered every key before
;;                         the focused element, newest hook first, as a menu bar's shortcuts and Alt
;;                         are (a drawn menu bar, elements/menu-strip.rkt); root-remove-key-hook! r h
;;   element-keep-keys! el keys the keys, as keys.rkt has them, that nothing inside el gets while the focus is in there: such a key
;;                         goes to el first, with its #:keys, and on to what el is in, as if el had the focus (rally #407). For
;;                         what holds something that is not to be trusted with them; the outermost that keeps a key gets it
;;   root-text-input! r type text #:start #:length   an input method's composition or committed
;;                         text (input.rkt's text-event), to the focused element
;;   root-caret-rect r     the focused element's caret in surface coordinates, or #f: where a host
;;                         puts the input method's candidate window. An element that has a caret
;;                         keeps it, in its own coordinates, under 'caret-rect in its data when it paints.
;;
;; Context menus: a right-button press, Shift-F10 or the Menu key sends 'context-menu to the element
;; under the pointer or with the focus. When no handler takes it, the nearest element (it or an
;; ancestor) whose 'context-menu property is set gets the menu: the property is a list of actions, or a
;; procedure, of nothing or of the element, that gives one or a menu element (controls/menu.rkt's `menu`), and
;; the root opens it at the pointer as an overlay of the kind 'menu, which takes the focus. While it is open the element it
;; opened at has the state 'menu, so that one which shows a selection only with the focus can go on showing it.
;; Drag and drop (drag.rkt): a left press that moves on an element that says what it #:drags starts a drag; the nearest
;; element under the pointer whose #:drop takes it is its target and has the state 'drop-target.
;;   (root-drag-over! r x y data)  (root-drop! r x y data)  (root-drag-leave! r)   for a host, a drag from elsewhere;
;;                         -> the action it would have, or had
;;   (root-set-drag-out! r proc)   proc is offered the root's own drag as it leaves the window; when it gives true the
;;                         system has it, and the host calls (root-drag-ended! r action) at its end
;; Tooltips: when the pointer rests tooltip-delay ms on an element (or a descendant of one) whose
;; 'tooltip property is a string, the root shows it below the pointer as an overlay of the kind 'tooltip; a
;; press, a key, leaving or moving to another element hides it.
;;
;; t is a theme value (theme.rkt) or a thunk giving one (an application's source that follows light
;; and dark); it is the root's inherited 'theme, so a subtree may carry another.
;; Damage is kept as at most six rectangles in surface coordinates (geom.rkt's merge-damage).
(require racket/class racket/contract/base racket/list (only-in racket/math exact-ceiling) (only-in "color.rkt" color-with-alpha parse-color relative-luminance rgba-alpha) "geom.rkt" "cursor.rkt" "private/element.rkt" "action.rkt" "layout.rkt" "style.rkt" "input.rkt" "private/touch.rkt" "drag.rkt" (only-in "keys.rkt" current-unshifted-key key-lookup key/c key-spec/c) "theme.rkt" "tooltip.rkt" "paint.rkt" "private/on-the-way.rkt" (only-in "motion.rkt" prop:interpolate transition-for)
         (only-in "gfx.rkt" call-with-clip call-with-translation call-with-opacity draw-shadow! fill-rect! fill-rounded-rect! gfx?) (submod "gfx.rkt" recording)
         "effect.rkt" "material.rkt" "private/current-backend.rkt" "private/display-difference.rkt" "private/drawing-backend.rkt")
(define real/c (and/c real? (not/c negative?)))
(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))
(provide
 tooltip-delay
 (contract-out
  [make-root (->* (element?) (#:width real/c #:height real/c #:scale (and/c real? positive?)
                              #:theme (or/c #f theme/c) #:request-frame (-> any)
                              #:clock (or/c #f (-> real?)))
                  root?)]
  [element-frame-time (-> element? (or/c #f real?))]
  [element-may-move? (-> element? boolean?)]
  [element-animate! (-> element? (listof (or/c 'measure 'arrange 'paint)) void?)]
  [root? (-> any/c boolean?)]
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
  [root-pointer! (->* (root? (or/c 'pointer-down 'pointer-up 'pointer-move 'pointer-leave 'wheel) real? real?)
                      (#:button (or/c 'left 'right 'middle) #:clicks exact-positive-integer? #:mods mods/c
                       #:dx real? #:dy real? #:device device/c #:id exact-nonnegative-integer? #:pressure pressure/c
                       #:phase wheel-phase/c)
                      any)]
  [root-gesture! (->* (root? gesture-type/c real? real?)
                      (#:phase gesture-phase/c #:scale (and/c real? positive?) #:angle real? #:direction swipe-direction/c
                       #:mods mods/c)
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
  [root-perform! (->* (root? procedure?) (#:from (or/c #f element?)) any)]
  [root-edits (->* (root?) (#:from (or/c #f element?)) edits/c)]
  [root-caret-rect (-> root? (or/c #f rect?))]
  [root-focus! (-> root? (or/c #f element?) any)]
  [element-root-of (-> element? (or/c #f root?))]
  [root-focused (-> root? (or/c #f element?))]
  [root-hovered (-> root? (or/c #f element?))]
  [root-cursor (-> root? cursor/c)]
  [root-hit (-> root? real? real? (or/c #f element?))]
  [focus-order (-> root? (listof element?))]
  [fire! (-> element? event? any)]
  [element-theme (-> element? any/c)]
  [element-shown-bounds (-> element? rect?)]
  [root-set-theme! (-> root? (or/c #f theme/c) void?)]
  [root-theme-changed! (-> root? void?)]
  [rename root-theme* root-current-theme (-> root? theme?)]
  [root-renew-theme! (-> root? theme? void?)]
  [set-root-theme-maker! (-> root? (or/c #f (-> (or/c #f theme/c))) void?)]
  [struct window-watcher ([on-event (-> event? (or/c #f element?) (-> any/c any))] [on-frame (-> frame-work? any)]
                        [on-pointer (-> symbol? real? real? any/c)] [paint (-> any/c any)] [on-close (-> any)])]
  [set-root-made-hook! (-> (or/c #f (-> root? any)) void?)]
  [struct frame-work ([ms real?] [layouts exact-nonnegative-integer?] [paints exact-nonnegative-integer?] [damage (listof rect?)])]
  [rename set-root-watcher! root-watch! (-> root? (or/c #f window-watcher?) void?)]
  [rename add-damage-now! root-damage! (-> root? rect? void?)]
  [root-open-overlay! (->* (root? element? #:anchor (or/c rect? (-> rect?)))
                           (#:placement (or/c 'below 'right 'pointer) #:kind overlay-kind/c
                            #:on-dismiss (-> any) #:focus (or/c #f element?) #:from (or/c #f element?)
                            #:pass-through (or/c #f element?))
                           any)]
  [root-close-overlay! (-> root? element? any)]
  [root-dismiss-overlay! (-> root? element? any)]
  [overlay-kind/c flat-contract?]
  [rename root-overlays* root-overlays (-> root? (listof element?))]
  [root-modal (-> root? (or/c #f element?))]
  [root-tick! (-> root? real? any)]
  [root-next-deadline (-> root? (or/c #f real?))]
  [element-wake! (->* (element? real/c (or/c #f (-> real? any))) (#:from real?) void?)]
  [element-after-layout! (-> element? (-> any) void?)]
  [element-keep-keys! (-> element? (listof key-spec/c) void?)]
  [root-tooltip (-> root? (or/c #f element?))]
  [root-add-frame-hook! (-> root? procedure? void?)]
  [root-remove-frame-hook! (-> root? procedure? void?)]
  ;; type, key and mods. Not a function contract: it would keep a wrapped hook, which root-remove-key-hook! does not find
  [root-add-key-hook! (-> root? (and/c procedure? (procedure-arity-includes/c 3)) void?)]
  [root-remove-key-hook! (-> root? procedure? void?)]
  [root-accessibility-dirty? (-> root? boolean?)]
  [set-root-accessibility-dirty?! (-> root? boolean? void?)]
  [root-accessibility-changed! (-> root? any)]
  [set-context-menu-maker! (-> (-> (or/c list? element?) edits/c element?) void?)]))

(struct root (element effects [effects-due #:mutable]
              [reshaped #:mutable]   ; those of effects whose filters blur or move them (reshapes?), element -> #t
              [glazed #:mutable]     ; those of effects that have a glass or a behind under them, element -> which
              [backdrops #:mutable]  ; what the host was last told to lay behind the window (tell-backdrops!)
              [backdrop-host #:mutable]   ; what tells it, or #f, with the names it has: (cons names proc)
              [slow #:mutable]       ; how many frames with glass in a row were over budget; at slow-frames it stays (time-glass!)
              [width #:mutable] [height #:mutable] [scale #:mutable] [theme #:mutable] request
              [damage #:mutable] [differing #:mutable] [surface #:mutable] [focus #:mutable] [focus-awaited? #:mutable] [hover #:mutable]
              [contacts #:mutable]   ; the pointers that are down: id -> contact (private/touch.rkt)
              [layout? #:mutable] [boundaries #:mutable] [style-dirty #:mutable]
              [owner #:mutable] [overlays #:mutable]
              [tip-pending #:mutable] [tip #:mutable]
              [accessibility-dirty? #:mutable] [frame-hooks #:mutable] [key-hooks #:mutable]
              [wakes #:mutable]     ; element -> (cons due-ms proc)
              [pointer #:mutable]   ; where the pointer is, (cons x y), or #f when it is outside
              [settling #:mutable]    ; thunks to run once layout is done, newest first
              [pan #:mutable]        ; the finger that scrolls, or what it left running on, or #f
              [dragging #:mutable]   ; the drag there is, or #f
              [drag-out #:mutable]   ; the host's: (drag -> whether the system has taken it over)
              [keyboard? #:mutable]  ; whether the person last used the keyboard, not the pointer: the focus then shows its ring
              clock                  ; -> ms, or #f: nothing moves
              [time #:mutable]       ; the last frame's, by the clock
              [in-frame? #:mutable]  ; whether a frame is being made or painted
              [moving #:mutable]     ; element -> what to mark in the next frame
              [popups #:mutable]      ; the host's popup-host, or #f
              [surfaced #:mutable]    ; the overlays' elements that have a popup of the host's
              [popup-damage #:mutable]  ; the last frame's: (cons element rects) for each of those with any
              [past-clips #:mutable]    ; the last frame's: what showed past the edge of what clips it (past-clip structs)
              [theme-maker #:mutable]   ; gives the window's theme anew, or #f
              [watcher #:mutable]       ; a window-watcher, or #f
              [work #:mutable]          ; while one is there: (list start layouts records damage) of the frame going on, or #f
              [leaving #:mutable]       ; elements taken out since the last frame, newest first (leaving structs)
              [ghosts #:mutable]        ; what still shows of those that left (ghost structs)
              [resized? #:mutable]      ; whether the surface has another size than in the last frame
              [scrolling #:mutable]))   ; what fingers scroll: where they began and up from it, or '()

;; For a tool that looks at a window while it is used (inspector.rkt). Each procedure runs through the invoker, and none may
;; change the tree while it runs.
;;   on-event: (event target) as an event goes to target, #f for a shortcut; what it gives is called with the element
;;       that took it, #t for the shortcut, or #f. The pointer's place is in the window's coordinates.
;;   on-frame: a frame-work after each frame: ms from its start until the window was drawn, the layouts and painters
;;       that ran, in the whole program, and where it drew, popups of the host's included.
;;   on-pointer: (type x y) before the window gets it, which it does not when the answer is true.
;;   paint: a drawing surface, after the tree is painted, in each part that is.
;;   on-close: once the root is closed.
(struct window-watcher (on-event on-frame on-pointer paint on-close))
;; Called with each root that is made from now on, #f for none.
(define root-made-hook #f)
(define (set-root-made-hook! f) (set! root-made-hook f))
(struct frame-work (ms layouts paints damage))
(define (add-damage-now! r b) (add-damage! r b) ((root-request r)))

;; Popups that may reach past the window's edge, for a host that has them (native windows of their own). One stays an
;; overlay of this root, and its place stays in surface coordinates, only that it may lie outside the surface; so
;; hits, focus, themes and accessibility need nothing for it. The host says where it goes, since on Wayland only
;; the compositor knows, and shows it.
;;   (room) -> (values w h)                            the largest a popup may be
;;   (place! el anchor w h placement direction margins) -> (values x y)   in every frame while el has one: opens it at
;;                                                     first. x and y are el's own. The native window is larger by margins,
;;                                                     (list left top right bottom), for the shadows of el (rally #330)
;;   (close! el)
(struct popup-host (room place! close!))
(define popup-margins/c (list/c exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?))

;; An overlay (a pop-up's menu, a context menu, a tooltip): an element tree of its own above the
;; main one, painted last. It is placed beside an anchor, a rectangle in surface coordinates or a thunk that
;; gives one in each frame, by geom.rkt's popup-position ('below, 'right or 'pointer), flipping and shifting to
;; stay inside the surface, or, where the host has popups of its own, on one of those (popup-host, above). What it does with the focus and the pointer is its kind (rally #214):
;;
;;                  the focus           the pointer     a press outside
;;   'menu          goes into it        reaches it      closes it, and goes no further
;;   'suggestions   stays where it is   reaches it      closes it, and still reaches what it hit
;;   'tooltip       stays where it is   goes through    nothing
;;   'modal         goes into it        reaches it      nothing: it covers all of the window (rally #215)
;;
;; A modal one is laid out as large as the window and lies at its corner, whatever its anchor. Until it closes the pointer
;; reaches nothing behind it, Tab stays in it, a key with no focus goes to it, and assistive technology is told of nothing
;; behind it. Escape is its own to answer, and turning to another window leaves it open.
;;
;; Escape that nothing takes closes the topmost menu or suggestions. Suggestions also close when the wheel turns
;; outside them or the focus goes elsewhere. The element that suggestions opened for is not outside: a press in the
;; field, or on the button that opens and closes its list, is the field's to answer. A menu may name an element outside it
;; that still hears the pointer's moves over it while the menu is open (pass-through): a menu bar, whose menus change so (#86). However one is closed but by
;; the program, it is dismiss!, which calls its on-dismiss.
(define overlay-kind/c (or/c 'menu 'suggestions 'tooltip 'modal))
(struct overlay (element anchor placement kind on-dismiss return-focus from pass-through))
(define ((of-kind? . kinds) o) (and (memq (overlay-kind o) kinds) #t))
(define tooltip-delay 500)

(define (make-root el #:width [w 400] #:height [h 300] #:scale [scale 1] #:theme [theme #f]
                   #:request-frame [request void] #:clock [clock current-inexact-milliseconds])
  (check-free! 'make-root el)
  (define r (root el (make-weak-hasheq) '() (hasheq) (hasheq) '() #f 0 w h scale theme request '() '() #f #f #f #f (hasheqv) #t '() '() #f '() #f #f #t '() '() (hasheq) #f '() #f #f (lambda (d) #f) #t clock #f #f (hasheq) #f '() '() '() #f #f #f '() '() #f '()))
  (set-root-owner! r (lambda (msg . args)
                       (case msg
                         [(invalidated) (apply note! r args)]
                         [(damaged) (note-damage! r (car args))
                                    (when (style-moves? (car args) 'place) (effect-due! r (car args)))
                                    ((root-request r))]
                         ;; its children were damaged as they were placed, before what filters show of them could be told
                         [(overflowed) (damage-reshaped! r (car args))]
                         [(leaving) (note-leaving! r (car args))]
                         [(subtree) (apply note-subtree! r args)]
                         [(layout) (note-layout! r (car args))]
                         [(context) (hasheq 'theme (root-theme* r) 'scale (root-scale r))]
                         [(fire) (apply route! r args)]
                         [(life) (put-off! r (lambda () (settle-life! (car args)))) (request)]
                         [(claim-press) (claim! r (car args))]
                         [(shown-bounds) (element-shown-bounds (car args))]
                         [(root) r])))
  (set-element-owner! el (root-owner r))
  (for ([e (in-list (cons el (element-descendants el)))]) (set-root-style-dirty! r (cons e (root-style-dirty r))))
  (invalidate! el '(measure paint))
  (hash-set! roots r #t)
  (when root-made-hook (perform root-made-hook r))
  r)
;; The roots there are, for a tool that looks at everything on screen.
(define roots (make-weak-hasheq))
(define (all-roots) (hash-keys roots))

(define (root-theme* r)
  (define t (root-theme r))
  (cond [(procedure? t) (t)] [t t] [else (current-theme)]))
;; A theme switch: every element of the tree and the overlays is restyled, laid out and painted in
;; the next frame (a font or a density can change sizes). The style cache is per theme, so nothing
;; resolved for the old theme is reused.
(define (root-set-theme! r t) (set-root-theme! r t) (root-theme-changed! r))
;; After the code that makes themes was loaded again (reload.rkt): shows the tree in the theme that is right now, unless it
;; looks as `was` does, the theme that root-current-theme gave before.
(define (root-renew-theme! r was)
  (define maker (root-theme-maker r))
  (define made (and maker (perform #:default #f maker)))
  (when made (set-root-theme! r made))
  (unless (same-theme? was (root-theme* r)) (root-theme-changed! r)))
(define (root-theme-changed! r)
  (for ([top (in-list (cons (root-element r) (map overlay-element (root-overlays r))))])
    (invalidate-subtree! top '(style measure paint accessibility)))
  (set-root-ghosts! r '())
  (damage-everything! r))
(define (damage-everything! r)
  (set-root-damage! r (cons (rect 0 0 (root-width r) (root-height r)) (map popup-box (root-surfaced r)))))

;; The theme an element is drawn and styled with: its own or inherited 'theme, else the root's.
(define (element-theme el)
  (define t (property el 'theme))
  (cond [(procedure? t) (t)] [t t] [else (current-theme)]))

(define (note! r el kinds)
  (when (or (memq 'accessibility kinds) (memq 'measure kinds)) (set-root-accessibility-dirty?! r #t))
  (when (memq 'style kinds) (set-root-style-dirty! r (cons el (root-style-dirty r))))
  (when (memq 'paint kinds)
    (effect-due! r el)
    (damage-reshaped! r el)
    (define drawn (drawn-ink r el))
    (if (and (element-type-damage-differences? (element-type el)) (element-painted el))
        (set-root-differing! r (cons (cons el drawn) (root-differing r)))
        (add-damage! r drawn)))
  ((root-request r)))
;; Where el shows is to be painted again: its bounds cut by every ancestor that clips, so a change inside a
;; repaint boundary damages nothing outside it; and what is outside its bounds of it and of what is in it, for an element that moves, comes or goes.
(define (note-damage! r el)
  (add-damage! r (element-damage-bounds el))
  (for ([k (in-list (overflow-in r el))]) (add-damage! r (element-damage-bounds k)))
  (note-effects! r el)
  (damage-reshaped! r el))
(define (add-damage! r b) (unless (rect-empty? b) (set-root-damage! r (cons b (root-damage r)))))

;; ---- shadows, overflow, opacity and filters (docs/DESIGN.md §6 "Paints, shadows and opacity") ----
;;
;; root-effects holds the few elements that throw a shadow or are not opaque, each with what it was last known to have:
;; an element outside it costs a frame nothing. A shadow shows outside its element's bounds, and so does what a type's
;; painter draws there (#:overflow), so it is damage of its own, when it changes and when the element, or one that holds it, moves, comes or goes.
;; Filters (effect.rkt) are laid on the element's picture, a layer. What they blur or move is damaged whole when anything in it is.
;; filters: resolved, without the fades, which are in opacity. moving?: opacity or filters are on their way, so its picture
;; is kept from frame to frame and drawn again only when what is in it is another (rally #303). offset: how far from its place it
;; is drawn while it moves there (rally #359); unlike a filter's shift, the pointer and assistive technology know nothing of it.
;; under: what a material (material.rkt) puts under all that the element draws, a glass, a ground or a
;; behind, or #f.
(struct effect (shadows radius overflow opacity filters moving? offset under) #:transparent)
(struct glass (radius sigma saturation tint) #:transparent)
(struct ground (radius paint) #:transparent)
(struct behind (radius name dark?) #:transparent)   ; the system's, behind the window, by name
(define no-offset '(0 . 0))
(define no-effect (effect '() 0 0 1 '() #f no-offset #f))
(define (offset? fx) (not (equal? (effect-offset fx) no-offset)))
;; Whether an element with this one shows elsewhere than in its bounds.
(define (spills? fx) (or (pair? (effect-shadows fx)) (positive? (effect-overflow fx)) (reshapes? fx)))
(define (reshapes? fx) (or (offset? fx) (filters-reshape? fx)))
(define (filters-reshape? fx) (for/or ([f (in-list (effect-filters fx))]) (not (or (tint-filter? f) (saturate-filter? f)))))
(define (layered? fx) (or (effect-moving? fx) (pair? (effect-filters fx))))
(define (effect-of r el) (hash-ref (root-effects r) el no-effect))

;; What el has now, from its arguments and its style; what the style's 'transition covers is on its way there, and the
;; next frame looks again.
(define (current-effect el)
  (define goal (effect-goal el))
  (define spec (hash-ref (element-style-map el) 'transition #f))
  (define now (and spec (element-shown? el) (element-frame-time el)))
  (define r (element-root-of el))
  (cond
    [now
     (define b (element-bounds el)) (define theme (element-theme el))
     (define target (hasheq 'transition spec 'shadow (effect-shadows goal) 'shadow-radius (effect-radius goal) 'opacity (effect-opacity goal)
                            'effects (effect-filters goal) 'place (place (rect-x b) (rect-y b)) 'arrive 1))
     (define kept (element-datum el 'effect #f))      ; its track, with the parent that its place is in
     (define was
       (cond
         [(not kept) (and (arrives? r el) (track-from theme (hash-set target 'arrive 0)))]
         ;; in a window that changes its size, and in another container, it is at its place
         [(or (root-resized? r) (not (eq? (car kept) (element-parent el)))) #f]
         [else (cdr kept)]))
     (define t (track-toward was theme target now))
     (hash-set! (element-data el) 'effect (cons (element-parent el) t))
     (define-values (shown names) (track-now t now))
     (unless (null? names) (element-animate! el '(effect)))
     (define (unit name) (max 0 (min 1 (hash-ref shown name))))
     (with-fades (hash-ref shown 'shadow) (max 0 (hash-ref shown 'shadow-radius)) (effect-overflow goal) (* (unit 'opacity) (unit 'arrive))
                 (hash-ref shown 'effects) (and (or (memq 'opacity names) (memq 'effects names) (memq 'arrive names)) #t)
                 (if (memq 'place names) (offset-from (hash-ref shown 'place) b (root-scale r)) no-offset)
                 (effect-under goal))]
    [else
     (when (element-datum el 'effect #f) (hash-remove! (element-data el) 'effect))
     (if (null? (effect-filters goal))
         goal
         (with-fades (effect-shadows goal) (effect-radius goal) (effect-overflow goal) (effect-opacity goal) (effect-filters goal) #f no-offset (effect-under goal)))]))
;; A fade is opacity by another name, and blurs and colours come out the same before it as after.
(define (with-fades shadows radius overflow opacity filters moving? offset under)
  (effect shadows radius overflow (* opacity (filters-opacity filters)) (filter-not fade-filter? filters) moving? offset under))
;; Where an element is in its parent, as a value a transition can cover.
(struct place (x y) #:transparent
  #:property prop:interpolate
  (lambda (a b t)
    (define (between of) (+ (of a) (* t (- (of b) (of a)))))
    (place (between place-x) (between place-y))))
;; in whole pixels of the display, so that text stays sharp on its way
(define (offset-from p b scale)
  (define (whole d) (/ (round (* d scale)) scale))
  (define x (whole (- (place-x p) (rect-x b)))) (define y (whole (- (place-y p) (rect-y b))))
  (if (and (zero? x) (zero? y)) no-offset (cons x y)))
(define (style-moves? el name) (and (transition-for (hash-ref (element-style-map el) 'transition #f) name) #t))
;; Whether el, which shows for the first time, comes to where others are already, and not with all that is around it.
(define (arrives? r el)
  (define p (element-parent el))
  (if p (and (element-painted p) #t) (not (eq? el (root-element r)))))

(define (effect-goal el)
  (define given (property el 'shadow)) (define opacity (property el 'opacity))
  (define overflow ((element-type-overflow (element-type el)) el))
  (define filters
    (let* ([given (property el 'effects)] [v (and given (theme-value (element-theme el) given))])
      (if (and (pair? v) (andmap filter-value? v)) v '())))
  (define under (goal-under el))
  (cond
    [given
     (define t (element-theme el))
     (define v (theme-value t given))
     (define shadows (filter (lambda (s) (positive? (rgba-alpha (shadow-color s)))) (cond [(shadow? v) (list v)] [(list? v) v] [else '()])))
     (define radius (theme-value t (or (property el 'shadow-radius) (and (type-property (element-type el) 'radius) (property el 'radius)) 0)))
     (if (null? shadows) (effect '() 0 overflow opacity filters #f no-offset under) (effect shadows (if (real? radius) radius 0) overflow opacity filters #f no-offset under))]
    [(and (eqv? opacity 1) (zero? overflow) (null? filters) (not under)) no-effect]
    [else (effect '() 0 overflow opacity filters #f no-offset under)]))
;; What the material that is el's background puts under it. Whether that is glass is said by material.rkt's material-shown alone.
;; A type with a background of its own draws the fallback itself, and draws none over glass (controls/base.rkt); for any
;; other the root draws it.
(define (goal-under el)
  (define type (element-type el))
  (define own? (type-property type 'background))
  (define given (if own? (property el 'background) (hash-ref (element-style-map el) 'background #f)))
  (define t (element-theme el))
  (define m (and given (theme-material t given)))
  (cond
    [m
     (define r (element-root-of el))
     (define radius
       (let ([v (theme-value t (if (type-property type 'radius) (property el 'radius) (hash-ref (element-style-map el) 'radius 0)))])
         (if (real? v) (max 0 v) 0)))
     (define features (drawing-backend-features (current-drawing-backend)))
     (define top (element-root el))
     (define surfaced? (and (memq top (root-surfaced r)) #t))
     (case (material-shown m #:plain? (or (theme-axis t 'reduced-transparency?) (memq (theme-axis t 'scheme) '(high-contrast high-contrast-light)))
                           ;; over the window's own content the system's would show what is behind it all, like a hole
                           #:system (if (and (root-backdrop-host r) (memq 'clear features) (or surfaced? (eq? top (root-element r))))
                                        (car (root-backdrop-host r))
                                        '())
                           ;; under what is in a popup of the host's there is nothing of the window's
                           #:blurs? (and (memq 'blur features) (not surfaced?))
                           #:slow? (>= (root-slow r) slow-frames))
       [(glass)
        (define-values (sigma saturation colour) (material-glass m))
        (glass radius sigma saturation (color-scaled (tint-filter-color colour) (tint-filter-amount colour)))]
       [(system) (behind radius (material-source m) (dark-theme? t))]
       [else
        (define paint (and (not own?) (theme-value t (material-fallback m))))
        (and paint (ground radius paint))])]
    [else #f]))
;; whether t is a dark theme: what the system lays is to be as dark, also when the system's own look is light
(define (dark-theme? t) (< (relative-luminance (theme-color t 'window)) 1/5))
(define (color-scaled c amount)
  (define ink (parse-color c))
  (color-with-alpha ink (* amount (rgba-alpha ink))))
;; Whose style or property changed is looked at in the frame, once its style and its place are settled.
(define (effect-due! r el) (set-root-effects-due! r (cons el (root-effects-due r))))
(define (settle-effects! r)
  (define due (remove-duplicates (root-effects-due r) eq?))
  (set-root-effects-due! r '())
  (drop-effects! r)
  (for ([el (in-list due)] #:when (still-in r el)) (note-effect! r el)))
;; ---- what still shows of an element that left (rally #359) ----
;; It is out of the tree at once, so nothing finds it. Its picture, the lists it last drew, fades where it was in its container,
;; below what is there now, as the 'transition of its style that covers 'leave says.

;; element, parent: which left what. ops: its picture in the coordinates of parent, inside box; #f when it goes at once.
(struct leaving (element parent spec box ops))
(struct ghost (parent spec box ops run))
(define (note-leaving! r el)
  (define spec (hash-ref (element-style-map el) 'transition #f))
  (when spec
    (define fades? (and (transition-for spec 'leave) (root-clock r) (root-surface r) (element-painted el) (element-shown? el)))
    (define box (if fades? (shown-box r el) nothing))
    (define g (and fades? (recording-gfx (root-surface r))))
    (when g (paint-element el g box 0 0 #f (scene (root-effects r) (hasheq) '() (hasheq)) #f))
    (set-root-leaving! r (cons (leaving el (element-parent el) spec box (and g (recorded g))) (root-leaving r)))))
(define (settle-ghosts! r)
  (define gone (filter (lambda (l) (not (still-in r (leaving-element l)))) (reverse (root-leaving r))))
  (set-root-leaving! r '())
  ;; if it comes back it is new here
  (for ([l (in-list gone)]) (hash-remove! (element-data (leaving-element l)) 'effect))
  (define was (root-ghosts r))
  (define now (root-time r))
  (define (ghost-of parent spec box ops run from)
    (define shows? (and ops (still-in r parent) (element-shown? parent)))
    (define next (and shows? (run-toward run from 0 (element-theme parent) spec 'leave now)))
    (and next (ghost parent spec box ops next)))
  (define ghosts
    (append (filter values (for/list ([g (in-list was)]) (ghost-of (ghost-parent g) (ghost-spec g) (ghost-box g) (ghost-ops g) (ghost-run g) 0)))
            (filter values (for/list ([l (in-list gone)]) (ghost-of (leaving-parent l) (leaving-spec l) (leaving-box l) (leaving-ops l) #f 1)))))
  (set-root-ghosts! r ghosts)
  (for ([g (in-list (append was ghosts))] #:when (still-in r (ghost-parent g)))
    (add-damage! r (ghost-ink r g))
    (damage-reshaped! r (ghost-parent g)))
  (for ([g (in-list ghosts)]) (element-animate! (ghost-parent g) '(effect))))
;; where it shows, in the surface's coordinates
(define (ghost-ink r g)
  (define p (ghost-parent g)) (define b (element-bounds p))
  (define box (if (element-clips? p) (rect-intersect (ghost-box g) (element-clip-rect p)) (ghost-box g)))
  (carried r p (rect-translate box (rect-x b) (rect-y b)) #f))
(define (ghosts-by-parent r)
  (for/fold ([by (hasheq)]) ([g (in-list (root-ghosts r))]) (hash-update by (ghost-parent g) (lambda (gs) (append gs (list g))) '())))
;; x, y: where the parent is
(define (paint-ghosts! r g ghosts x y)
  (for ([h (in-list ghosts)])
    (define box (ghost-box h))
    (define opacity (max 0 (min 1 (run-now (ghost-run h) (root-time r)))))
    (unless (or (zero? opacity) (rect-empty? box))
      (call-with-opacity g opacity (+ x (rect-x box)) (+ y (rect-y box)) (rect-w box) (rect-h box)
                         (lambda () (draw-list! g (ghost-ops h) x y))))))

;; Brings the table up to date for el, and damages where that shows.
(define (note-effect! r el)
  (define was (effect-of r el)) (define now (current-effect el))
  (unless (equal? was now)
    (define (damage-cover!) (add-damage! r (effect-ink r el)) (damage-reshaped! r el))
    (damage-cover!)
    ;; what in it shows past it is about to be drawn elsewhere, so where it was is damaged while that can be told
    (unless (and (equal? (effect-offset was) (effect-offset now)) (equal? (effect-filters was) (effect-filters now))) (note-effects! r el))
    (if (equal? now no-effect) (hash-remove! (root-effects r) el) (hash-set! (root-effects r) el now))
    (set-root-reshaped! r (if (reshapes? now) (hash-set (root-reshaped r) el #t) (hash-remove (root-reshaped r) el)))
    (unless (equal? (effect-under was) (effect-under now)) (note-under! r el (effect-under now)))
    (unless (effect-moving? now) (when (element-datum el 'layer #f) (hash-remove! (element-data el) 'layer)))
    (damage-cover!)
    ;; all in el is drawn at the new opacity, offset and through the new filters, also where el itself draws what it did
    (unless (and (equal? (effect-offset was) (effect-offset now)) (eqv? (effect-opacity was) (effect-opacity now)) (equal? (effect-filters was) (effect-filters now))) (note-damage! r el))))

;; ---- glass (rally #262) ----
;; Glass blurs what the frame holds under it, so a frame that paints any of it has to paint it all, and, since its blur reads
;; past its edge, all that lies within the blur's reach as well: what a frame holds there may have been drawn above the glass.
;; Glass in what filters are laid on, or in what is not opaque, finds under it only what is drawn in that.

;; el has other glass, or none any more, or another ground. Its painter asks for 'glass (controls/base.rkt's element-look).
(define (note-under! r el under)
  (define glass-now? (or (glass? under) (behind? under)))
  (set-root-glazed! r (if glass-now? (hash-set (root-glazed r) el under) (hash-remove (root-glazed r) el)))
  (unless (eq? glass-now? (element-datum el 'glass #f))
    (if glass-now? (hash-set! (element-data el) 'glass #t) (hash-remove! (element-data el) 'glass))
    (invalidate! el '(paint)))
  (note-damage! r el))
;; Damage in the window, grown until each glass is in one of the rectangles, with its reach, or in none.
(define (with-glass r rects window)
  (define panes
    (for*/list ([(el under) (in-hash (root-glazed r))] #:when (and (glass? under) (element-shown? el))
                [shown (in-value (rect-intersect (carried r el (element-bounds el) #f) window))] #:unless (rect-empty? shown))
      (rect-intersect (grown shown (* 3 (glass-sigma under))) window)))
  (define (meets? q pane) (not (rect-empty? (rect-intersect q pane))))
  (define (holds? q pane)     ; but for what rounding leaves
    (define both (rect-intersect q pane))
    (and (< (- (rect-w pane) (rect-w both)) 1e-3) (< (- (rect-h pane) (rect-h both)) 1e-3)))
  (let grow ([rects rects])
    (define next
      (for/fold ([rects rects]) ([pane (in-list panes)])
        (define-values (touching apart) (partition (lambda (q) (meets? q pane)) rects))
        (if (or (null? touching) (and (null? (cdr touching)) (holds? (car touching) pane)))
            rects
            (cons (foldl rect-union pane touching) apart))))
    (if (eq? next rects) rects (grow (merge-damage next)))))
;; The system's glass, which the host lays behind the window where the frame is clear (host/backdrop.rkt). names: what it has.
(define (root-set-backdrops! r names show!)
  (set-root-backdrop-host! r (cons names show!))
  (root-theme-changed! r))
(define (tell-backdrops! r)
  (define host (root-backdrop-host r))
  (when host
    (define window (rect 0 0 (root-width r) (root-height r)))
    (define now
      (sort (for*/list ([(el under) (in-hash (root-glazed r))] #:when (and (behind? under) (element-shown? el))
                        [popup? (in-value (and (memq (element-root el) (root-surfaced r)) #t))]
                        [all (in-value (carried r el (element-bounds el) #f))]
                        [shown (in-value (if popup? all (rect-intersect all window)))] #:unless (rect-empty? shown))
              ;; in the window the frame is clear in the corners too, so the host fills them
              (backdrop (behind-name under) shown (if popup? (behind-radius under) 0) (behind-dark? under) popup?))
            (lambda (a b) (or (< (rect-y a) (rect-y b)) (and (= (rect-y a) (rect-y b)) (< (rect-x a) (rect-x b)))))
            #:key backdrop-rect))
    (unless (equal? now (root-backdrops r))
      (set-root-backdrops! r now)
      ((cdr host) now))))
;; ms: how long a frame with glass took to paint. After slow-frames of them in a row over budget the window has fallbacks.
(define slow-frames 3)
(define glass-budget 40)
(define-logger rally)
(define (time-glass! r ms)
  (when (< (root-slow r) slow-frames)
    (set-root-slow! r (if (> ms glass-budget) (add1 (root-slow r)) 0))
    (when (= (root-slow r) slow-frames)
      (log-rally-warning "glass: ~a frames in a row took over ~a ms to paint, so this window shows its materials' fallbacks" slow-frames glass-budget)
      (for ([el (in-hash-keys (root-glazed r))]) (effect-due! r el))
      ((root-request r)))))

;; ---- what filters blur or move ----
;; An element's place is its layout's, which knows nothing of filters, so its bounds, and every point and rectangle in the
;; surface's coordinates that is reckoned from them, are where it would be without. These say where it shows.

;; Any change in an element that is blurred or moved, or is in one that is, damages all that the outermost of those shows.
(define (damage-reshaped! r el)
  (define outermost
    (and (not (hash-empty? (root-reshaped r)))
         (let up ([e el] [found #f]) (if e (up (element-parent e) (if (hash-ref (root-reshaped r) e #f) e found)) found))))
  (when outermost (add-damage! r (effect-ink r outermost))))
(define (in-reshaped? r el)
  (and (not (hash-empty? (root-reshaped r)))
       (for/or ([a (in-list (element-ancestors el))]) (hash-ref (root-reshaped r) a #f))))
;; Where the filters of el, at its bounds b, and its way to its place take the box q
(define (reshaped-box fx b q)
  (define filters (effect-filters fx))
  (define m (filters-matrix filters b))
  (define blurred (grown q (filters-reach filters)))
  (define filtered (if m (matrix-box m blurred) blurred))
  (rect-translate filtered (car (effect-offset fx)) (cdr (effect-offset fx))))
;; The elements on screen that lie past the edge of the one they are in, where that is el or in el; el #f: all of them.
(define (overflow-in r el)
  (for*/list ([p+kids (in-list (overflowing-elements))]
              [p (in-value (car p+kids))]
              #:when (and (or (not el) (eq? p el) (memq el (element-ancestors p))) (still-in r p) (element-shown? p))
              [k (in-list (cdr p+kids))] #:when (and (eq? (element-parent k) p) (element-visible? k)))
    k))
;; All that el and what is in it show, in the coordinates of its parent.
(define (shown-box r el)
  (define box (content-box r el)) (define fx (effect-of r el))
  (if (reshapes? fx) (reshaped-box fx (element-bounds el) box) box))
;; All that el and what is in it draw, before el's own filters, in the coordinates of its parent.
(define (content-box r el)
  (define effects (root-effects r))
  (define (with-cover box e fx) (rect-with box (carried r e (if (reshapes? fx) (content-box r e) (effect-cover r e)) el)))
  (define own
    (for/fold ([box (rect-with (element-bounds el) (own-cover r el))]) ([k (in-list (overflow-in r el))])
      (rect-with box (carried r k (element-bounds k) el))))
  ;; many have effects when a list's rows move, each with little in it: then what is in el is gone through instead
  (if (< (hash-count effects) 64)
      (for/fold ([box own]) ([(e fx) (in-hash effects)] #:when (and (spills? fx) (memq el (element-ancestors e)))) (with-cover box e fx))
      (for*/fold ([box own]) ([e (in-list (element-descendants el))] [fx (in-value (hash-ref effects e #f))] #:when (and fx (spills? fx)))
        (with-cover box e fx))))
;; A box in the coordinates of e's parent, before e's filters, as it shows in those of top's parent, before top's: through the
;; filters on the way and cut by what clips there. top #f: all the way to the surface.
(define (carried r e q top)
  (cond
    [(eq? e top) q]
    [else
     (define fx (effect-of r e))
     (define shown (if (reshapes? fx) (reshaped-box fx (element-bounds e) q) q))
     (define p (element-parent e))
     (cond
       [(not p) shown]
       [else
        (define in-child (if (element-type-child-boundaries? (element-type p)) (rect-intersect shown (element-bounds e)) shown))
        (define in-parent (if (element-clips? p) (rect-intersect in-child (element-clip-rect p)) in-child))
        (carried r p (rect-translate in-parent (rect-x (element-bounds p)) (rect-y (element-bounds p))) top)])]))
;; A point of the surface as el has it: taken back through what moves el and what it is in, the outermost first.
(define (point-within r el x y)
  (if (hash-empty? (root-reshaped r))
      (values x y)
      (for/fold ([x x] [y y]) ([e (in-list (reverse (cons el (element-ancestors el))))])
        (define m (moved-by r e))
        (define back (and m (matrix-inverse m)))
        (if back (matrix-point back x y) (values x y)))))
;; the matrix that moves e, in the surface's coordinates, or #f
(define (moved-by r e)
  (and (hash-ref (root-reshaped r) e #f) (filters-matrix (effect-filters (effect-of r e)) (element-absolute-bounds e))))
;; Where el shows, in the surface's coordinates: its bounds, through every filter that moves it.
(define (element-shown-bounds el)
  (define r (element-root-of el))
  (define b (element-absolute-bounds el))
  (if r (shown-from r el b) b))
(define (shown-from r el b)
  (if (hash-empty? (root-reshaped r))
      b
      (for/fold ([b b]) ([e (in-list (cons el (element-ancestors el)))])
        (define m (moved-by r e))
        (if m (matrix-box m b) b))))

;; The box el's shadow follows, in el's coordinates; what its painter draws in, and that with its shadows, in the
;; coordinates of its parent.
(define (outline-of el)
  (define b (element-bounds el))
  ((element-type-outline (element-type el)) el (rect-w b) (rect-h b)))
(define nothing (rect 0 0 0 0))
(define (rect-with a b) (cond [(rect-empty? a) b] [(rect-empty? b) a] [else (rect-union a b)]))
(define (drawn r el) (grown (element-bounds el) (effect-overflow (effect-of r el))))
(define (grown b by) (if (or (zero? by) (rect-empty? b)) b (rect (- (rect-x b) by) (- (rect-y b) by) (+ (rect-w b) by by) (+ (rect-h b) by by))))
(define (effect-cover r el) (if (spills? (effect-of r el)) (own-cover r el) nothing))
(define (own-cover r el)
  (define fx (effect-of r el)) (define shadows (effect-shadows fx))
  (define b (element-bounds el))
  (cond
    [(rect-empty? b) nothing]
    [(null? shadows) (drawn r el)]
    [else
     (define-values (left top right bottom) (shadow-reach shadows))
     (define o (outline-of el))
     (rect-with (drawn r el)
                (rect (+ (rect-x b) (rect-x o) (- left)) (+ (rect-y b) (rect-y o) (- top)) (+ (rect-w o) left right) (+ (rect-h o) top bottom)))]))
;; The same two in the surface's, cut by what clips el; what el's painter draws may show past that (drawn-reach).
(define (drawn-ink r el) (define-values (ink clipper) (drawn-reach r el)) ink)
(define (effect-ink r el)
  (define cover (effect-cover r el))
  (cond [(rect-empty? cover) cover]
        ;; the edge of a picture that is turned or scaled is smoothed, half a pixel past where it is
        [(reshapes? (effect-of r el)) (grown (carried r el (content-box r el) #f) 1)]
        [else (rect-with (cut-by-ancestors el cover) (drawn-ink r el))]))

;; What el's painter draws outside its bounds (#:overflow) also shows past an ancestor that clips, on each side where the
;; bounds end inside it: a control at the edge of a scroll area keeps its whole focus ring, and one that is scrolled
;; partly out of sight shows nothing past the edge it goes under (rally #319).
;; -> where el's painter shows, in the surface's coordinates, and the outermost ancestor that clips, or #f.
(define (drawn-reach r el)
  (let climb ([e el] [b (element-bounds el)] [ink (drawn r el)] [clipper #f])   ; b, ink: in the coordinates of e's parent
    (define p (element-parent e))
    (cond
      [(not p) (values ink clipper)]
      [else
       (define pb (element-bounds p))
       (define boundary (and (element-type-child-boundaries? (element-type p)) (element-bounds e)))
       (define view (and (element-clips? p) (element-clip-rect p)))
       (define clip (if (and boundary view) (rect-intersect boundary view) (or boundary view)))
       (define (up q) (rect-translate q (rect-x pb) (rect-y pb)))
       (climb p (up b) (up (if clip (cut-past ink b clip) ink)) (if clip p clipper))])))
;; ink cut by clip, but only on the sides where b goes past it.
(define (cut-past ink b clip)
  (cond
    [(rect-empty? (rect-intersect b clip)) (rect-intersect ink clip)]
    [else
     (define x0 (if (>= (rect-x b) (rect-x clip)) (rect-x ink) (max (rect-x ink) (rect-x clip))))
     (define y0 (if (>= (rect-y b) (rect-y clip)) (rect-y ink) (max (rect-y ink) (rect-y clip))))
     (define x1 (if (<= (rect-right b) (rect-right clip)) (rect-right ink) (min (rect-right ink) (rect-right clip))))
     (define y1 (if (<= (rect-bottom b) (rect-bottom clip)) (rect-bottom ink) (min (rect-bottom ink) (rect-bottom clip))))
     (rect x0 y0 (max 0 (- x1 x0)) (max 0 (- y1 y0)))]))
;; a without b, which is in it, as rectangles that do not overlap.
(define (rect-minus a b)
  (if (rect-empty? b)
      (list a)
      (filter (lambda (q) (not (rect-empty? q)))
              (list (rect (rect-x a) (rect-y a) (rect-w a) (- (rect-y b) (rect-y a)))
                    (rect (rect-x a) (rect-bottom b) (rect-w a) (- (rect-bottom a) (rect-bottom b)))
                    (rect (rect-x a) (rect-y b) (- (rect-x b) (rect-x a)) (rect-h b))
                    (rect (rect-right b) (rect-y b) (- (rect-right a) (rect-right b)) (rect-h b))))))

;; What element shows past the edge of clipper, the outermost ancestor that clips: rects, in the surface's coordinates.
;; The clipper draws it, once what is in it is painted. What filters are laid on shows nothing past it.
(struct past-clip (element clipper rects) #:transparent)
(define (find-past-clips r)
  (for*/list ([(el fx) (in-hash (root-effects r))] #:when (and (positive? (effect-overflow fx)) (element-shown? el)
                                                               (not (for/or ([e (in-list (cons el (element-ancestors el)))]) (define fx (effect-of r e)) (or (offset? fx) (pair? (effect-filters fx)))))))
    (define-values (ink clipper) (drawn-reach r el))
    (past-clip el clipper (if (or (not clipper) (rect-empty? ink)) '() (rect-minus ink (cut-by-ancestors el (drawn r el)))))))
;; They change with the layout of any ancestor, whose own damage ends at its bounds.
(define (settle-past-clips! r)
  (define was (root-past-clips r)) (define now (find-past-clips r))
  (set-root-past-clips! r now)
  (define (damage-new! these those)
    (for* ([p (in-list these)] #:unless (member p those) [q (in-list (past-clip-rects p))]) (add-damage! r q)))
  (damage-new! was now)
  (damage-new! now was))
(define (paint-past-clip! p g clip effects)
  (define el (past-clip-element p))
  (define at (element-absolute-bounds el))
  ;; the clipper's own opacity is in force already
  (define opacity
    (let up ([e el] [o 1]) (if (eq? e (past-clip-clipper p)) o (up (element-parent e) (* o (effect-opacity (hash-ref effects e no-effect)))))))
  (define rects (filter (lambda (q) (not (rect-empty? (rect-intersect clip q)))) (past-clip-rects p)))
  (unless (or (null? rects) (zero? opacity))
    (define (paint!)
      (define what (record-element el g))
      (for ([q (in-list rects)])
        (define (draw!)
          (call-with-translation g (rect-x at) (rect-y at)
            (lambda ()
              (draw-list! g (painted-under what) 0 0)
              (draw-list! g (painted-over what) 0 0))))
        (define seen (rect-intersect clip q))
        (call-with-clip g (rect-x seen) (rect-y seen) (rect-w seen) (rect-h seen)
          ;; the group is all of q, not what is damaged of it (#397, as in paint-element)
          (lambda () (if (= opacity 1) (draw!) (call-with-opacity g opacity (rect-x q) (rect-y q) (rect-w q) (rect-h q) draw!))))))
    (call-with-theme (element-theme el) paint!)))
;; Damages what el and the elements in it show outside their bounds.
(define (note-effects! r el)
  (for ([(e fx) (in-hash (root-effects r))] #:when (spills? fx))
    (when (or (eq? e el) (memq el (element-ancestors e))) (add-damage! r (effect-ink r e)))))
;; Lets go of what left the tree; it is noted anew if it comes back.
(define (drop-effects! r)
  (for ([el (in-list (hash-keys (root-effects r)))] #:unless (still-in r el))
    (hash-remove! (root-effects r) el)
    (set-root-reshaped! r (hash-remove (root-reshaped r) el))
    (set-root-glazed! r (hash-remove (root-glazed r) el))
    (hash-remove! (element-data el) 'glass)))

;; For a paint: each element whose subtree shows outside its bounds, by an effect or since it did not fit -> what that covers in the surface, up to the first
;; ancestor that clips, or to the top for what shows past those. A paint goes into an element when the damage meets its
;; bounds or this.
(define (effect-covers r past)
  (define (cover-up covers e rects)
    (if e
        (cover-up (hash-update covers e (lambda (c) (foldl rect-with c rects)) nothing) (element-parent e) rects)
        covers))
  (define (with-ink covers el ink)
    (if (rect-empty? ink)
        covers
        (let climb ([e el] [covers covers])
          (define with (hash-update covers e (lambda (c) (rect-with c ink)) nothing))
          (define p (element-parent e))
          (if (and p (not (element-clips? p)) (not (element-type-child-boundaries? (element-type p)))) (climb p with) with))))
  (define past-covers
    (for/fold ([covers (hasheq)]) ([p (in-list past)] #:when (pair? (past-clip-rects p))) (cover-up covers (past-clip-clipper p) (past-clip-rects p))))
  ;; the picture of one that is blurred or moved is painted whole, so only where it shows itself counts
  (define with-effects
    (for/fold ([covers past-covers]) ([(el fx) (in-hash (root-effects r))] #:when (and (spills? fx) (not (in-reshaped? r el))))
      (with-ink covers el (effect-ink r el))))
  (define with-overflow
    (for/fold ([covers with-effects]) ([k (in-list (overflow-in r #f))] #:unless (or (hash-ref (root-reshaped r) k #f) (in-reshaped? r k)))
      (with-ink covers k (element-damage-bounds k))))
  (for/fold ([covers with-overflow]) ([g (in-list (root-ghosts r))] #:unless (in-reshaped? r (ghost-parent g)))
    (with-ink covers (ghost-parent g) (ghost-ink r g))))
;; What a paint goes by, the same for every element of it. effects, covers, past: root-effects, effect-covers and
;; find-past-clips; ghosts: ghosts-by-parent.
(struct scene (effects covers past ghosts))
(define (scene-of r)
  (define past (find-past-clips r))
  (scene (root-effects r) (effect-covers r past) past (ghosts-by-parent r)))

;; The elements marked for paint that are damaged only where they draw something else than they did
;; (#:damage-differences?), each with where it was when it was marked: once a frame's layout is done, its painter
;; runs, the new list is compared with the kept one, which is what is on screen, and the difference is damage. One
;; that is no longer shown keeps no list, since something else is on screen in its place.
(define (damage-differences! r)
  (define marked (root-differing r))
  (set-root-differing! r '())
  (for ([m (in-list (remove-duplicates marked eq? #:key car))])
    (define el (car m))
    (cond
      [(not (and (still-in r el) (element-shown? el) (element-painted el)))
       (set-element-painted! el #f)
       (for ([n (in-list marked)] #:when (eq? (car n) el)) (add-damage! r (cdr n)))
       (when (still-in r el) (note-damage! r el))]
      [(flag? el 'paint)
       (define b (element-bounds el)) (define at (element-absolute-bounds el)) (define seen (drawn-ink r el))
       (define was (element-painted el))
       (define now (call-with-theme (element-theme el) (lambda () (record-element el (root-surface r)))))
       (keep-painted! el now)
       (define all (grown (rect 0 0 (rect-w b) (rect-h b)) (effect-overflow (effect-of r el))))
       (for ([d (in-list (append (display-difference (painted-under was) (painted-under now) all)
                                 (display-difference (painted-over was) (painted-over now) all)))])
         (add-damage! r (rect-intersect seen (rect-translate d (rect-x at) (rect-y at)))))
       ;; the elements in it may draw by what it is, so each that draws is painted again
       (for ([k (in-list (element-descendants el))])
         (define kept (element-painted k))
         (when (and kept (pair? (painted-ops kept))) (add-damage! r (element-damage-bounds k))))])))

;; note! for a whole subtree (one that joined the tree, or whose context changed), el's own mark
;; apart: its elements are styled in the next frame when 'style is among kinds, and where they are
;; drawn is repainted when 'paint is. One walk, with the offset passed down.
(define (note-subtree! r el kinds)
  (define style? (memq 'style kinds))
  (define paint? (memq 'paint kinds))
  (when (or (memq 'accessibility kinds) (memq 'measure kinds)) (set-root-accessibility-dirty?! r #t))
  (when (or style? paint?)
    (define-values (ox oy)
      (let ([p (element-parent el)])
        (if p (let ([a (element-absolute-bounds p)]) (values (rect-x a) (rect-y a))) (values 0 0))))
    ;; what el itself may show of, cut by the ancestors that clip; each clipping element below cuts more
    (define outer (element-clip-bounds el))
    (let walk ([e el] [ox ox] [oy oy] [clip outer])
      (when style? (set-root-style-dirty! r (cons e (root-style-dirty r))))
      (define b (element-bounds e))
      (define x (+ ox (rect-x b))) (define y (+ oy (rect-y b)))
      (when (and paint? (not (rect-empty? b)))
        (set-root-damage! r (cons (rect-intersect clip (rect x y (rect-w b) (rect-h b))) (root-damage r))))
      (define kids (element-children e))
      (unless (null? kids)
        (define inner (if (element-clips? e) (rect-intersect clip (rect-translate (element-clip-rect e) x y)) clip))
        (for ([k (in-list kids)]) (walk k x y inner))))
    (when paint? (note-effects! r el) (damage-reshaped! r el)))
  ((root-request r)))

;; A size change climbed to b and stopped: the tree's top (the next frame lays out from it), or a
;; relayout boundary below it, laid out by itself in the next frame. An overlay's top is laid out in
;; every frame.
(define (note-layout! r b)
  (if (element-parent b)
      (set-root-boundaries! r (cons b (root-boundaries r)))
      (set-root-layout?! r #t)))
;; Lays out the boundaries that were marked, the shallowest first, since one may hold another and
;; then lays it out too. One whose size did change sends the change on to its parent.
(define (layout-boundaries! r)
  (define bs (remove-duplicates (root-boundaries r) eq?))
  (set-root-boundaries! r '())
  (define (depth el) (let up ([e (element-parent el)] [n 0]) (if e (up (element-parent e) (add1 n)) n)))
  (for ([b (in-list (if (and (pair? bs) (pair? (cdr bs))) (sort bs < #:key depth #:cache-keys? #t) bs))])
    (when (and (flag? b 'measure) (element-shown? b) (eq? (element-owner (element-root b)) (root-owner r)))
      (unless (relayout! b)
        (define p (element-parent b))
        (when p (invalidate! p '(measure)))))))

(define (root-needs-frame? r)
  (or (pair? (root-effects-due r)) (pair? (root-settling r)) (positive? (hash-count (root-moving r))) (root-layout? r) (pair? (root-boundaries r)) (pair? (root-style-dirty r)) (pair? (root-damage r)) (pair? (root-differing r))
      (and (root-accessibility-dirty? r) (pair? (root-frame-hooks r)))))

;; Frame hooks: (hook r) runs at the end of each frame, after layout, so it sees final bounds
;; (accessibility.rkt sends the accessibility tree's changes from one). root-accessibility-dirty? says whether
;; anything that the accessibility tree shows may have changed since the hook last cleared it.
(define (root-add-frame-hook! r h) (set-root-frame-hooks! r (append (root-frame-hooks r) (list h))))
(define (root-remove-frame-hook! r h) (set-root-frame-hooks! r (remq h (root-frame-hooks r))))
(define (root-add-key-hook! r h) (set-root-key-hooks! r (cons h (root-key-hooks r))))
(define (root-remove-key-hook! r h) (set-root-key-hooks! r (remq h (root-key-hooks r))))
(define (root-accessibility-changed! r) (set-root-accessibility-dirty?! r #t) ((root-request r)))

(define (root-resize! r w h [scale (root-scale r)])
  (unless (and (= w (root-width r)) (= h (root-height r)) (= scale (root-scale r)))
    (set-root-width! r w) (set-root-height! r h)
    (set-root-resized?! r #t)
    (when (not (= scale (root-scale r)))
      (set-root-scale! r scale)
      (for ([top (in-list (cons (root-element r) (map overlay-element (root-overlays r))))])
        (invalidate-subtree! top '(measure))))
    (set-root-layout?! r #t)
    (damage-everything! r)))

;; What layout put off (element-after-layout!), in the order it came up. It may mark the tree dirty again.
(define (settle! r)
  (define thunks (reverse (root-settling r)))
  (set-root-settling! r '())
  (for ([t (in-list thunks)]) (t)))
(define (element-after-layout! el proc)
  (define r (element-root-of el))
  (when r (put-off! r proc)))
(define (put-off! r proc) (set-root-settling! r (cons proc (root-settling r))))

;; For a host whose window closed. An element of r's may go into another root afterwards.
(define (root-close! r)
  (hash-remove! roots r)
  (for ([el (in-list (cons (root-element r) (map overlay-element (root-overlays r))))]) (set-element-owner! el #f))
  (end-drag! r #f)
  (for ([el (in-list (root-surfaced r))]) (leave-surface! r el))
  (set-root-overlays! r '())
  (when (pair? (root-backdrops r)) (set-root-backdrops! r '()) ((cdr (root-backdrop-host r)) '()))
  (set-root-wakes! r (hasheq))
  (set-root-moving! r (hasheq))
  (settle! r)
  (let ([w (root-watcher r)]) (when w (set-root-watcher! r #f) (perform (window-watcher-on-close w)))))

;; ---- time ---------------------------------------------------------------------------------------------

;; Runs thunk as part of a frame: what it shows is as of the root's time.
(define (in-frame r thunk)
  (dynamic-wind (lambda () (set-root-in-frame?! r #t)) thunk (lambda () (set-root-in-frame?! r #f))))
;; The clock is read once a frame, and what asked for this one is marked.
(define (begin-frame! r)
  (define clock (root-clock r))
  (when clock (set-root-time! r (clock)))
  (define moving (root-moving r))
  (set-root-moving! r (hasheq))
  (for ([(el kinds) (in-hash moving)] #:when (still-in r el))
    (when (memq 'effect kinds) (effect-due! r el))
    (define marks (remq 'effect kinds))
    (unless (null? marks) (invalidate! el marks))))
(define (element-frame-time el)
  (define r (element-root-of el))
  (and r (root-in-frame? r) (root-time r)))
;; Whether anything moves in el's root: it has a clock.
(define (element-may-move? el)
  (define r (element-root-of el))
  (and r (root-clock r) #t))
(define (element-animate! el kinds)
  (define r (element-root-of el))
  (when r
    (define asked (hash-ref (root-moving r) el '()))
    (define more (filter (lambda (k) (not (memq k asked))) kinds))
    (unless (null? more)
      (set-root-moving! r (hash-set (root-moving r) el (append more asked)))
      ((root-request r)))))

;; One frame: styles, then layout, then the damage to repaint (surface coordinates), which it clears.
(define (root-frame! r) (start-work! r) (begin-frame! r) (in-frame r (lambda () (make-frame! r))))
(define (restyle! r)
  (define dirty (remove-duplicates (root-style-dirty r) eq?))
  (set-root-style-dirty! r '())
  (for ([el (in-list dirty)])
    (define s0 (element-style-map el))
    (apply-style! el (element-theme el))
    (unless (equal? s0 (element-style-map el))
      (invalidate! el '(measure paint)))
    (effect-due! r el)))
;; The size the tree takes when nothing holds it: its natural width, or w, and the height it has at that width with no
;; end to it, so text that wraps counts with all its lines. The next frame lays the tree out in the surface again.
(define (root-natural-size r [w #f])
  (define el (root-element r))
  (define s
    (let pass ([n 0])
      (restyle! r)
      (define width (or w (size-w (intrinsic-size el))))
      (define s (layout-child! el (constraints width width 0 +inf.0)))
      (if (and (< n 3) (pair? (root-style-dirty r))) (pass (add1 n)) s)))   ; layout made elements, not styled yet
  (set-root-layout?! r #t)
  ((root-request r))
  (values (size-w s) (size-h s)))
;; What is drawn on part of a pixel changes that pixel, and a clip takes whole ones: a rectangle grown to the pixels it touches.
(define (whole-pixels b scale)
  (define (down v) (/ (floor (+ (* v scale) 1e-3)) scale))
  (define (up v) (/ (ceiling (- (* v scale) 1e-3)) scale))
  (cond
    [(rect-empty? b) b]
    [else (define x (down (rect-x b))) (define y (down (rect-y b)))
          (define whole (rect x y (- (up (rect-right b)) x) (- (up (rect-bottom b)) y)))
          (if (for/and ([part (in-list (list rect-x rect-y rect-w rect-h))]) (= (part whole) (part b))) b whole)]))
(define (make-frame! r)
  ;; Layout can insert elements (a signal-view makes its child when measured): they are styled and laid
  ;; out again before anything paints, so no element is ever drawn without its style. A few passes at most.
  (let pass ([n 0])
    (restyle! r)
    (when (root-layout? r)
      (set-root-layout?! r #f)
      (define el (root-element r))
      (layout-child! el (tight (root-width r) (root-height r)))
      (place-child! el 0 0))
    (layout-boundaries! r)
    (settle! r)
    (when (and (< n 3) (or (pair? (root-style-dirty r)) (root-layout? r) (pair? (root-boundaries r))))
      (pass (add1 n))))
  (place-overlays! r)
  (settle! r)            ; what the overlays' layout left
  (let-go-of-gone! r)
  (settle-ghosts! r)
  (settle-effects! r)
  (set-root-resized?! r #f)
  (settle-past-clips! r)
  (tell-backdrops! r)
  (for ([h (in-list (root-frame-hooks r))]) (h r))
  (damage-differences! r)
  (define window (rect 0 0 (root-width r) (root-height r)))
  (define (within b) (merge-damage (for/list ([d (in-list (root-damage r))]) (whole-pixels (rect-intersect d b) (root-scale r)))))
  (define d (with-glass r (within window) window))
  (set-root-popup-damage! r (for*/list ([el (in-list (root-surfaced r))] [d (in-value (within (popup-box el)))] #:unless (null? d))
                              (cons el d)))
  (set-root-damage! r '())
  ;; a frame that draws in the window ends when that is drawn (root-paint!)
  (define began (root-work r))
  (when began (set-root-work! r (list (car began) (cadr began) (caddr began) (append d (append-map cdr (root-popup-damage r))))))
  (when (null? d) (end-work! r))
  d)

;; Lays out and places the overlays, the lowest first. One goes to a popup of the host's, where there are any,
;; when its own side of the anchor has no room for it in the window, or when one below it has such a popup, which
;; would cover it. It keeps the popup until it closes.
(define (place-overlays! r)
  (define window (rect 0 0 (root-width r) (root-height r)))
  (define host (root-popups r))
  (define-values (room-w room-h)
    (if (and host (pair? (root-overlays r))) ((popup-host-room host)) (values 0 0)))
  (for/fold ([on-surface? #f]) ([o (in-list (reverse (root-overlays r)))])
    (define el (overlay-element o))
    (define modal? ((of-kind? 'modal) o))
    (define anchor (let ([a (overlay-anchor o)]) (if (procedure? a) (a) a)))
    (define-values (most-w most-h)
      (if host (values (max room-w (root-width r)) (max room-h (root-height r))) (values (root-width r) (root-height r))))
    ;; as wide as its content wants to be: one that takes all the width it is offered would be as wide as the display
    (define s (layout-child! el (if modal?
                                     (tight (root-width r) (root-height r))
                                     (constraints 0 (min most-w (size-w (intrinsic-size el))) 0 most-h))))
    (define-values (w h) (values (size-w s) (size-h s)))
    (define direction (property el 'direction))
    (define (beside where) (popup-position anchor w h where #:placement (overlay-placement o) #:direction direction))
    (define (fits?) (let-values ([(x y) (beside everywhere)]) (equal? (rect-intersect (rect x y w h) window) (rect x y w h))))
    (define surface? (and host (not modal?) (or on-surface? (and (memq el (root-surfaced r)) #t) (not (fits?)))))
    (when (and surface? (not (memq el (root-surfaced r))))
      (set-root-surfaced! r (cons el (root-surfaced r)))
      (note-damage! r el)    ; it leaves the window, and what a material puts under it may be another (goal-under)
      (effect-due! r el)
      (for ([k (in-hash-keys (root-glazed r))] #:when (eq? (element-root k) el)) (effect-due! r k)))
    (define-values (x y)
      (cond [modal? (values 0 0)]
            [surface?
             (define margins (margins-for r el w h))
             (hash-set! (element-data el) 'margins margins)
             ((popup-host-place! host) el anchor w h (overlay-placement o) direction margins)]
            [else (beside window)]))
    (place-child! el x y)
    (define b (element-bounds el))
    (unless (equal? b (element-datum el 'placed #f))
      (hash-set! (element-data el) 'placed b)
      (note-damage! r el))
    (or on-surface? surface?))
  (void))
(define everywhere (rect -1e9 -1e9 2e9 2e9))
;; How far the shadows of el, w x h, show left of, above, right of and below it, in whole points that are whole pixels where
;; the scale allows, so that el is on the pixels of its popup as it would be on the window's.
(define (margins-for r el w h)
  (define shadows (effect-shadows (effect-goal el)))
  (define (whole v)
    (define least (max 0 (exact-ceiling v)))
    (or (for/first ([k (in-range least (+ least 8))] #:when (integer? (* k (root-scale r)))) k) least))
  (cond
    [(null? shadows) '(0 0 0 0)]
    [else
     (define-values (left top right bottom) (shadow-reach shadows))
     (define o ((element-type-outline (element-type el)) el w h))
     (map whole (list (- left (rect-x o)) (- top (rect-y o)) (- (+ (rect-right o) right) w) (- (+ (rect-bottom o) bottom) h)))]))
;; All that the popup of an overlay shows, in surface coordinates: the overlay and its margins.
(define (popup-box el)
  (define b (element-bounds el))
  (define-values (left top right bottom) (apply values (element-datum el 'margins '(0 0 0 0))))
  (rect (- (rect-x b) left) (- (rect-y b) top) (+ (rect-w b) left right) (+ (rect-h b) top bottom)))
(define (leave-surface! r el)
  (when (memq el (root-surfaced r))
    (set-root-surfaced! r (remq el (root-surfaced r)))
    (set-root-popup-damage! r (filter (lambda (d) (not (eq? (car d) el))) (root-popup-damage r)))
    ((popup-host-close! (root-popups r)) el)))

(define (paint-watcher! r g)
  (define w (root-watcher r))
  (when w (perform (window-watcher-paint w) g)))
(define (start-work! r)
  (when (root-watcher r) (set-root-work! r (list (current-inexact-milliseconds) (layouts-run) records '()))))
(define (end-work! r)
  (define w (root-watcher r))
  (define began (root-work r))
  (set-root-work! r #f)
  (when (and w began)
    (perform (window-watcher-on-frame w)
             (frame-work (- (current-inexact-milliseconds) (car began)) (- (layouts-run) (cadr began)) (- records (caddr began)) (cadddr began)))))

;; Lays what draw! draws, on a surface that measures as frame does, on frame, in one call to its backend, once `clear` is
;; made transparent. -> whether it could, as the backend's paint says.
(define (paint-on! frame draw! [clear '()])
  (define scale (frame-scale frame))
  (define g (make-gfx (/ (frame-wide frame) scale) (/ (frame-high frame) scale) scale))
  (draw! g)
  ((drawing-backend-paint (frame-backend frame)) frame (recorded g) clear))

;; Paints the tree on a frame, inside each damage rectangle (all of it when rects is #f), over the
;; theme's window colour. -> #f when what the frame was on is lost: all of it is to be painted on another. The ground of a rectangle is laid as it is painted and not before: two may
;; overlap, and what shows partly, as a round corner does, may not be drawn twice on one ground (rally #191).
(define (root-paint! r frame [rects #f])
  (in-frame r (lambda ()
    (define began (current-inexact-milliseconds))
    (define painted? (paint-on! frame (lambda (g) (paint-root! r g rects))))
    (when (for/or ([under (in-hash-values (root-glazed r))]) (glass? under)) (time-glass! r (- (current-inexact-milliseconds) began)))
    (end-work! r)
    painted?)))
(define (paint-root! r g rects)
  (define ground (theme-color (element-theme (root-element r)) 'window))
  (set-root-surface! r g)   ; what damage-differences! measures as
  (define all (rect 0 0 (root-width r) (root-height r)))
  (define s (scene-of r))
  (define (paint! el g clip) (paint-element el g clip 0 0 #f s))
  (for ([clip (in-list (or rects (list all)))])
    (call-with-clip g (rect-x clip) (rect-y clip) (rect-w clip) (rect-h clip)
                    (lambda ()
                      (fill-rect! g ground (rect-x clip) (rect-y clip) (rect-w clip) (rect-h clip))
                      (paint! (root-element r) g clip)
                      (for ([o (in-list (reverse (root-overlays r)))] #:unless (memq (overlay-element o) (root-surfaced r)))
                        (paint! (overlay-element o) g clip))
                      (paint-watcher! r g))))
  (define check (current-replay-check))
  (when check
    (check-replays (root-element r) g check)
    (for ([o (in-list (root-overlays r))]) (check-replays (overlay-element o) g check))))

;; Paints an overlay that has a popup of the host's on a frame, whose top left corner is that of the overlay's margins, inside
;; each of rects, which are in surface coordinates, as root-popup-damage gives them. The ground is clear, for its shadow and
;; its round corners.
(define (root-paint-popup! r el frame rects)
  (define b (popup-box el))
  (define s (scene-of r))
  ;; what is clear is so before any of it is painted, so no part may be painted twice
  (define apart
    (if (for*/or ([c (in-list rects)] [d (in-list rects)]) (and (not (eq? c d)) (not (rect-empty? (rect-intersect c d)))))
        (list (for/fold ([all (car rects)]) ([c (in-list (cdr rects))]) (rect-union all c)))
        rects))
  (define (paint! g)
    (call-with-translation g (- (rect-x b)) (- (rect-y b))
      (lambda ()
        (for ([c (in-list apart)])
          (call-with-clip g (rect-x c) (rect-y c) (rect-w c) (rect-h c) (lambda () (paint-element el g c 0 0 #f s) (paint-watcher! r g)))))))
  (in-frame r (lambda () (paint-on! frame paint! (for/list ([c (in-list apart)]) (rect-translate c (- (rect-x b)) (- (rect-y b))))))))

;; Under `current-replay-check`: after a paint, every element on screen whose list is kept, in the damage
;; or not, is compared with what its painter draws now. One still marked for paint is left out: damage
;; is on its way for it. One whose layout ran is not: nothing was damaged for it.
(define (check-replays el g check)
  (when (element-visible? el)
    (define was (element-painted el))
    (when (and was (not (flag? el 'paint)))
      (call-with-theme (element-theme el) (lambda () (check el (painted-ops was) (painted-ops (record-element el g))))))
    (for ([c (in-list (element-children el))]) (check-replays c g check))))

;; What el's painters draw now, with no stamp yet, measured as g measures; the drawing theme is the caller's to set.
(define records 0)   ; how many times an element's painters have run
(define (record-element el g)
  (set! records (add1 records))
  (define b (element-bounds el)) (define type (element-type el))
  (define (record . painters)
    (define recorder (recording-gfx g))
    (for ([paint (in-list painters)] #:when paint) (paint el recorder (rect-w b) (rect-h b)))
    (recorded recorder))
  (define over (element-type-paint-over type))
  (painted #f (record (property el 'backdrop) (element-type-paint type)) (if over (record over) '())))

;; Display lists (design §6 "Drawing", rally #134; internal): an element's painter runs into a recording
;; surface, and what it drew is kept on the element and replayed for as long as the element is clean,
;; so damage that passes over an element that did not change runs none of its code. A painter runs
;; again when its element was marked for paint (a property, a state or a style changed, or its layout
;; ran), or when an ancestor's painter ran after its own did: an element may draw by what is above it
;; (a label with its button's look). Each run takes the next stamp of `paint-clock`, kept with the list.
;; What a type draws above its children (#:paint-over) is a list of its own, made by the same run.
(define paint-clock 0)
(define (keep-painted! el drawn)
  (set! paint-clock (add1 paint-clock))
  (set-element-painted! el (struct-copy painted drawn [stamp paint-clock]))
  (clear-flag! el 'paint) (clear-flag! el 'repaint))

;; For tests (private/display-list.rkt): #f, or a procedure given an element that is being replayed, the
;; list kept for it and what its painter draws now. The two differ when something the painter reads
;; changed and nothing marked the element for paint.
(define current-replay-check (make-parameter #f))
;; For pages.rkt: draws the whole tree on g, whatever the root's size, with nothing over it.
(module+ printing
  (provide (contract-out [root-draw-tree! (-> root? gfx? void?)]))
  (define (root-draw-tree! r g) (void (paint-element (root-element r) g everywhere 0 0 #f (scene-of r)))))

(module+ checking
  (provide record-element (contract-out [current-replay-check (parameter/c (or/c #f (-> element? list? list? any)))])))

;; under: the theme the element's parent was painted with (#f at the top): the drawing theme is set
;; where a subtree's theme differs, and holds for the subtree. above: the newest stamp among the
;; ancestors' painters; #f: no painter runs, and each element is drawn as it was last. s: a scene.
(define (paint-element el g clip ox oy under s [above 0])
  (when (element-visible? el)
    (define b (element-bounds el))
    (define fx (hash-ref (scene-effects s) el no-effect))
    (define x (+ ox (rect-x b) (car (effect-offset fx)))) (define y (+ oy (rect-y b) (cdr (effect-offset fx))))
    (define cover (hash-ref (scene-covers s) el #f))
    (define opacity (effect-opacity fx))
    (define here (rect-intersect clip (rect x y (rect-w b) (rect-h b))))
    (define shown (if cover (rect-with here (rect-intersect clip cover)) here))
    (unless (or (rect-empty? shown) (eqv? opacity 0))
      (define t (element-theme el))
      (define (paint! g clip)
        (define was (element-painted el))
        (define (record) (record-element el g))
        (define drawn
          (cond
            [(not above) (or was (painted #f '() '()))]
            [(and was (not (flag? el 'paint)) (>= (painted-stamp was) above))
             (cond
               [(flag? el 'repaint)
                ;; its layout ran and nothing of its own changed: what it draws may differ, what the
                ;; elements inside it read from it does not, so it keeps its stamp and they replay
                (define drawn (struct-copy painted (record) [stamp (painted-stamp was)]))
                (set-element-painted! el drawn)
                (clear-flag! el 'repaint)
                drawn]
               [else was])]
            [else
             (define drawn (record))
             (keep-painted! el drawn)
             drawn]))
        (unless (null? (effect-shadows fx))
          (define o (outline-of el))
          (draw-shadow! g (effect-shadows fx) (+ x (rect-x o)) (+ y (rect-y o)) (rect-w o) (rect-h o) (effect-radius fx)))
        (define under (effect-under fx))
        (when under
          (define o (outline-of el))
          (define-values (left top) (values (+ x (rect-x o)) (+ y (rect-y o))))
          (cond
            [(glass? under) (draw-glass! g left top (rect-w o) (rect-h o) (glass-radius under) (glass-sigma under) (glass-saturation under) (glass-tint under))]
            [(behind? under) (draw-clear! g left top (rect-w o) (rect-h o))]
            [(zero? (ground-radius under)) (fill-rect! g (ground-paint under) left top (rect-w o) (rect-h o))]
            [else (fill-rounded-rect! g (ground-paint under) left top (rect-w o) (rect-h o) (ground-radius under))]))
        ;; damage is reckoned from bounds, so what an element that shows part of its content draws ends at its own (rally #199), or as far out as it says
        (define (draw! ops)
          (cond
            [(null? ops) (void)]
            [(element-type-repaint-boundary? (element-type el))
             (define own (rect-intersect clip (grown (rect x y (rect-w b) (rect-h b)) (effect-overflow fx))))
             (call-with-clip g (rect-x own) (rect-y own) (rect-w own) (rect-h own) (lambda () (draw-list! g ops x y)))]
            [else (draw-list! g ops x y)]))
        (draw! (painted-under drawn))
        (define below (and above (max above (painted-stamp (element-painted el)))))
        (define kids (element-children el))
        (define ghosts (hash-ref (scene-ghosts s) el '()))
        (unless (null? ghosts)
          (define (ghosts!) (paint-ghosts! (element-root-of el) g ghosts x y))
          (define view (and (element-clips? el) (rect-translate (element-clip-rect el) x y)))
          (if view (call-with-clip g (rect-x view) (rect-y view) (rect-w view) (rect-h view) ghosts!) (ghosts!)))
        (cond
          [(null? kids) (void)]
          [(element-type-child-boundaries? (element-type el))
           ;; each child is cut to its own bounds
           (for ([c (in-list kids)])
             (define cb (element-bounds c))
             (define inner (rect-intersect clip (rect (+ x (rect-x cb)) (+ y (rect-y cb)) (rect-w cb) (rect-h cb))))
             (unless (rect-empty? inner)
               (call-with-clip g (rect-x inner) (rect-y inner) (rect-w inner) (rect-h inner)
                               (lambda () (paint-element c g inner x y t s below)))))]
          [(element-clips? el)
           (define inner (rect-intersect clip (rect-translate (element-clip-rect el) x y)))
           (call-with-clip g (rect-x inner) (rect-y inner) (rect-w inner) (rect-h inner)
                           (lambda () (for ([c (in-list kids)]) (paint-element c g inner x y t s below))))]
          [else (for ([c (in-list kids)]) (paint-element c g clip x y t s below))])
        (draw! (painted-over drawn))
        (for ([p (in-list (scene-past s))] #:when (eq? (past-clip-clipper p) el)) (paint-past-clip! p g clip (scene-effects s))))
      (define (themed! g clip) (if (eq? t under) (paint! g clip) (call-with-theme t (lambda () (paint! g clip)))))
      (define (whole-box) (rect-translate (content-box (element-root-of el) el) (- x (rect-x b)) (- y (rect-y b))))
      (cond
        [(layered? fx)
         ;; all of it is drawn, whatever the damage: a blur and a matrix bring in what lies elsewhere, and what is kept is whole
         (define box (whole-box))
         (define inner (recording-gfx g))
         (themed! inner box)
         (define ops (recorded inner))
         (define keeper (and (effect-moving? fx) (keeper-for el ops box)))
         (define filters (effect-filters fx))
         (draw-layer! g keeper (if keeper (layer-keeper-version keeper) 0)
                      (if (= opacity 1) (picture-filters filters) (append (picture-filters filters) (list (fade-filter opacity))))
                      (filters-matrix filters (rect x y (rect-w b) (rect-h b)))
                      (rect-x box) (rect-y box) (rect-w box) (rect-h box) ops)]
        ;; on its way to its place: all of it is drawn there, since the damage and the covers of what is in it are not reckoned one by one
        [(and (offset? fx) (= opacity 1)) (themed! g (whole-box))]
        [(= opacity 1) (themed! g clip)]
        [else
         ;; the group's picture is as large whatever the damage: Skia reckons a smoothed edge from where the bounds of what it draws
         ;; on cut the shape, so in a smaller one the edges differ from those round the damage (#397)
         (define all (rect-with (rect x y (rect-w b) (rect-h b)) (or cover nothing)))
         (call-with-opacity g opacity (rect-x all) (rect-y all) (rect-w all) (rect-h all) (lambda () (themed! g (if (offset? fx) (whole-box) clip))))]))))
;; What stands for el's picture while its opacity or its filters are on their way (gfx.rkt's draw-layer!), with a version for
;; what is in it now. It goes when they are there (note-effect!), and the backend's picture with it.
(define (keeper-for el ops box)
  (define k (hash-ref! (element-data el) 'layer (lambda () (layer-keeper 0 ops box))))
  (unless (and (equal? box (layer-keeper-box k)) (same-drawing? ops (layer-keeper-ops k)))
    (set-layer-keeper-version! k (add1 (layer-keeper-version k))))
  (set-layer-keeper-ops! k ops) (set-layer-keeper-box! k box)
  k)

;; ---- hit testing ------------------------------------------------------------------------------------

;; The deepest visible element at (x, y) whose type claims the point; later children are on top.
(define (root-hit r x y) (root-find r x y claims?))
;; One that says what it #:drags takes a press wherever it is, as a label or a panel otherwise does not.
(define (claims? el lx ly) (or ((element-type-hit (element-type el)) el lx ly) (and (property el 'drag) #t)))
;; The deepest visible one at (x, y) that found? takes, given the point in the element.
(define (root-find r x y found?)
  (for/or ([top (in-list (tops-in-reach r))]) (find-in r top x y found?)))
;; The trees the pointer can reach, the topmost first: down to a menu, and the menus it opened from, or to a modal one, or
;; to the window's own when there is none.
(define (tops-in-reach r)
  (let down ([os (root-overlays r)] [under-menu? #f])
    (cond
      [(null? os) (if under-menu? '() (list (root-element r)))]
      [else
       (define el (overlay-element (car os)))
       (case (overlay-kind (car os))
         [(menu) (cons el (down (cdr os) #t))]
         [(modal) (if under-menu? '() (list el))]
         [(suggestions) (if under-menu? (down (cdr os) #t) (cons el (down (cdr os) #f)))]
         [(tooltip) (down (cdr os) under-menu?)])])))
(define (find-in r top x0 y0 found?)
  (let loop ([el top] [ox 0] [oy 0] [x0 x0] [y0 y0])
    (define b (element-bounds el))
    ;; one that a filter moves is found where it shows; one that is squeezed to nothing shows nowhere
    (define m (moved-by r el))
    (define back (and m (matrix-inverse m)))
    (define-values (x y) (cond [back (matrix-point back x0 y0)] [m (values -inf.0 -inf.0)] [else (values x0 y0)]))
    (define lx (- x ox (rect-x b))) (define ly (- y oy (rect-y b)))
    (and (element-visible? el)
         (<= 0 lx) (< lx (rect-w b)) (<= 0 ly) (< ly (rect-h b))
         ;; a child is found only where it shows: inside what an element that clips shows it through
         (or (and (or (not (element-clips? el)) (rect-contains? (element-clip-rect el) lx ly))
                  (for/or ([c (in-list (reverse (element-children el)))])
                    (loop c (+ ox (rect-x b)) (+ oy (rect-y b)) x y)))
             (and (found? el lx ly) el)))))

;; ---- routing ----------------------------------------------------------------------------------------

;; A key binding of target's that matches e: a key-down whose key, with its modifiers, is bound.
(define (binding-for target e)
  (and (key-event? e) (eq? (key-event-type e) 'key-down)
       (let ([keys (property target 'keys)])
         (and (positive? (hash-count keys))
              (let ([f (key-lookup keys (key-event-key e) (key-event-mods e))])
                ;; an action that cannot run now does not take its key
                (and f (or (not (action? f)) (action-enabled-now? f)) f))))))

;; Sends e to el, then up its ancestors, each seeing the pointer in its own coordinates: first, for
;; a key, the element's own key bindings (an application's #:keys win over what the element does
;; with that key by itself), then the element type's input hook (#t when it consumed the event:
;; element authors only). #t when something took it.
(define (route! r el e)
  (define w (root-watcher r))
  (cond
    [w (define tell (perform #:default void (window-watcher-on-event w) e el))
       (define taker (route-up! r el e))
       (tell taker)
       (and taker #t)]
    [else (and (route-up! r el e) #t)]))
;; -> the element that took it, or #f
(define (route-up! r el e)
  ;; the target's origin in the surface, found once for el and stepped back to each ancestor's
  (define a (element-absolute-bounds el))
  (let up ([target el] [ox (rect-x a)] [oy (rect-y a)])
    (define-values (ex ey) (point-within r target (event-x e) (event-y e)))
    (define e* (event-at e (- ex ox) (- ey oy)))
    ;; a handler may take target out of the tree: where the event goes next is settled first
    (define parent (element-parent target))
    (define b (element-bounds target))
    (or (let ([action (binding-for target e)])
          (and action (begin (perform action) target)))
        (and ((element-type-on-event (element-type target)) target e*) target)
        (and parent (up parent (- ox (rect-x b)) (- oy (rect-y b)))))))

;; Who a key goes to in place of el: the outermost of el and what it is in that keeps the key from what it holds, or #f.
(define (element-keep-keys! el keys)
  (hash-set! (element-data el) 'kept-keys (for/hash ([k (in-list keys)]) (values k #t))))
(define (keeper-of el key mods)
  (for/fold ([keeper #f]) ([e (in-list (cons el (element-ancestors el)))])
    (define kept (element-datum e 'kept-keys #f))
    (if (and kept (key-lookup kept key mods)) e keeper)))

;; An element sends itself an event (a button pressed from the keyboard fires 'click).
(define (fire! el e)
  (define owner (element-owner (element-root el)))
  (and owner (owner 'fire el e)))

;; ---- elements that leave the tree ---------------------------------------------------------------------

;; el while it is in r's tree or an overlay of r's, else #f. The root holds elements (the focus, the
;; hover, the capture, where a closed overlay returns the focus), and a container may take any of them
;; out of the tree: whatever reads one reads it through this, so an event never goes to an element
;; that is gone (rally #157).
(define (still-in r el) (and el (eq? (element-root-of el) r) el))

;; Each pointer that is down has a press of its own, by its id: what it was pressed on hears its moves until it is released.
(define (contact-with r id) (hash-ref (root-contacts r) id #f))
(define (captured-by r id) (let ([c (contact-with r id)]) (and c (eq? (contact-kind c) 'press) (contact-element c))))
(define (add-contact! r c) (set-root-contacts! r (hash-set (root-contacts r) (contact-id c) c)))
(define (drop-contact! r id) (set-root-contacts! r (hash-remove (root-contacts r) id)))
(define (held? r el) (for/or ([c (in-hash-values (root-contacts r))]) (eq? (contact-element c) el)))
;; c is no longer on what it was pressed on, which is pressed no more unless another pointer holds it.
(define (let-go! r c)
  (define el (contact-element c))
  (set-contact-element! c #f)
  (set-contact-drag-from! c #f)
  (unless (eq? (contact-kind c) 'panning) (set-contact-kind! c (if (eq? (contact-kind c) 'press) 'press 'spent)))
  (when (and el (not (held? r el))) (remove-state! el 'pressed)))
;; Presses end without their release, because the pressed element is gone: it left the tree, or the popup
;; it was in closed. It is pressed no more, and the pointer is no one's until the next press.
(define (release-captures! r [which (lambda (el) #t)])
  (for ([c (in-hash-values (root-contacts r))] #:when (and (contact-element c) (which (contact-element c)))) (let-go! r c)))
;; el follows the pointers that are pressed on it or in it, so they drag nothing.
(define (claim! r el)
  (for ([c (in-hash-values (root-contacts r))] #:when (and (contact-element c) (within? (contact-element c) el)))
    (set-contact-drag-from! c #f)))

;; Lets go of what has left the tree, once a frame's layout is done: an element taken out and put back
;; before then (a pane that moves) keeps the focus. One that lost it hears 'blur. This is also where a
;; focus given ahead of its element (root-focus!) is settled: the element is there by now, or it is let go.
(define (let-go-of-gone! r)
  (set-root-scrolling! r (filter (lambda (a) (still-in r a)) (root-scrolling r)))
  (set-root-focus-awaited?! r #f)
  (define (gone? el) (and el (not (still-in r el))))
  (release-captures! r gone?)
  (let ([d (root-dragging r)])
    (when d
      (cond [(gone? (dragging-source d)) (end-drag! r #f)]
            [(gone? (dragging-target d)) (aim! r d #f #f)])))
  (when (gone? (root-hover r)) (hover-at! r (root-pointer r)))      ; what is there now
  (when (gone? (root-focus r)) (root-focus! r #f)))

;; ---- the pointer ------------------------------------------------------------------------------------

(define (root-hovered r) (still-in r (root-hover r)))
(define (set-hover! r el)
  (unless (eq? el (root-hover r))
    (define before (root-hover r))
    (when before (remove-state! before 'hover))
    (set-root-hover! r el)
    (when el (add-state! el 'hover))
    ;; told as an event too, for what is lit in a part of it: a list's row, a stepper's half
    (when (still-in r before) (tell-left! r before))))
(define (hoverable target) (and target (element-enabled? target) target))
(define (hover-at! r at) (set-hover! r (and at (hoverable (root-hit r (car at) (cdr at))))))
(define (tell-left! r el) (route! r el (make-pointer-event 'pointer-leave #:x -1 #:y -1)))

;; The shape the pointer has where it is: what the element it is over says, else the nearest container that says. A
;; press keeps the shape of what was pressed, so a divider's stays while it is dragged. Over a disabled element, the
;; arrow. An element with a #:cursor of its own counts even where it takes no pointer events, as a label does not.
(define (root-cursor r)
  (define at (root-pointer r))
  (define d (root-dragging r))
  (define el (and at (or (for/or ([c (in-hash-values (root-contacts r))]) (still-in r (contact-element c)))
                         (root-find r (car at) (cdr at) (lambda (el x y) (or (claims? el x y) (and (property el 'cursor) #t)))))))
  (cond
    [d (if (dragging-action d) 'grabbing 'not-allowed)]
    [(and el (element-enabled? el))
     (define (of a)
       (define b (element-absolute-bounds a))
       (define-values (x y) (values (- (car at) (rect-x b)) (- (cdr at) (rect-y b))))
       (define own (property a 'cursor))
       (or (if (procedure? own) (perform own x y) own)
           ((element-type-cursor (element-type a)) a x y)))
     (or (for/or ([a (in-list (cons el (element-ancestors el)))]) (of a)) 'default)]
    [else 'default]))

;; type: 'pointer-down 'pointer-up 'pointer-move 'pointer-leave 'wheel; x, y in surface coordinates.
(define (focus-on-press? el)
  (or (not (type-property (element-type el) 'focus-on-press?)) (property el 'focus-on-press?)))
(define (root-pointer! r type x y #:button [button 'left] #:clicks [clicks 1] #:mods [mods '()]
                       #:dx [dx 0] #:dy [dy 0] #:device [device 'mouse] #:id [id 0] #:pressure [pressure #f]
                       #:phase [phase #f])
  (define e (if (eq? type 'wheel)
                (make-wheel-event #:x x #:y y #:dx dx #:dy dy #:mods mods #:phase phase)
                (make-pointer-event type #:x x #:y y #:button button #:clicks clicks #:mods mods
                                    #:device device #:id id #:pressure pressure)))
  (define watched? (let ([w (root-watcher r)]) (and w (perform #:default #f (window-watcher-on-pointer w) type x y))))
  (unless watched? (pointer-in! r type x y button mods e))
  (void))
;; A finger is not over anything, so it hovers nowhere and shows no tooltip.
(define (finger? e) (and (pointer-event? e) (eq? (pointer-event-device e) 'touch)))
(define (pointer-in! r type x y button mods e)
  (if (finger? e) (finger-in! r type x y mods e) (mouse-in! r type x y button mods e)))
(define (mouse-in! r type x y button mods e)
  (when (eq? type 'pointer-down) (stop-pan! r))
  (define target (and (not (eq? type 'pointer-leave)) (root-hit r x y)))
  (set-root-pointer! r (and (not (eq? type 'pointer-leave)) (cons x y)))
  (unless (drag-pointer! r type x y button mods e) (route-pointer! r type x y button mods e target)))
(define (route-pointer! r type x y button mods e target)
  (define id (if (pointer-event? e) (pointer-event-id e) 0))
  (case type
    [(pointer-leave) (set-hover! r #f) (hide-tooltip! r)]
    [(pointer-move)
     (unless (finger? e)
       (set-hover! r (hoverable target))
       (note-tooltip! r target x y (event-time e)))
     (route! r (or (still-in r (captured-by r id)) target (passed-through r x y) (root-element r)) e)]
    [(pointer-down)
     (hide-tooltip! r)
     (note-input! r #f)
     (dismiss-suggestions! r target)
     (when (and (not target) (pair? (menus r))) (dismiss! r (car (menus r))))
     (when target
       (focus-pressed! r target)
       (when (and (element-enabled? target) (eq? button 'left))
         (add-contact! r (contact id target e 'press (cons x y)))
         (add-state! target 'pressed))
       (route! r target e)
       (when (eq? button 'right) (context-menu! r target x y e)))]
    [(pointer-up)
     (define cap (captured-by r id))
     (drop-contact! r id)
     (when (and cap (not (held? r cap))) (remove-state! cap 'pressed))
     (route! r (or (still-in r cap) target (root-element r)) e)
     ;; a click: the left button released over the element it was pressed on
     (when (and cap target (eq? button 'left) (or (eq? target cap) (memq cap (element-ancestors target))) (element-enabled? cap))
       (route! r cap (struct-copy pointer-event e [type 'click])))
     ;; what was pressed heard the moves outside it too, after it was told that the pointer left
     (when (and (still-in r cap) (not (let ([h (root-hover r)]) (and h (memq cap (cons h (element-ancestors h)))))))
       (tell-left! r cap))]
    [(wheel) (dismiss-suggestions! r target)
             (define to (scroll-target! r target (wheel-event-phase e)))
             (when to (route! r to e))]))
;; The element at (x, y) that an open menu lets the pointer's moves through to, where it shows, or #f. None from behind a
;; modal overlay.
(define (passed-through r x y)
  (for/or ([o (in-list (root-overlays r))] #:break ((of-kind? 'modal) o))
    (define el (still-in r (overlay-pass-through o)))
    (and el (find-in r (element-root el) x y (lambda (a lx ly) (eq? a el))))))
;; The focus goes to what was pressed, or the nearest above it that takes it.
(define (focus-pressed! r target)
  (define f (findf element-focusable? (cons target (element-ancestors target))))
  (when (and f (focus-on-press? f)) (root-focus! r f)))

;; ---- fingers (rally #383) -----------------------------------------------------------------------------
;; What a finger means is not known when it comes down, so what it is on shows as pressed and is told nothing yet:
;; - lifted where it was, it is a tap: the press and the release are told together, and make a click;
;; - moved, it scrolls the nearest element above it that scrolls that way (an element type's #:pans), as wheel events with
;;   the phases a touchpad's have, and what it began runs on when it is lifted. Where nothing scrolls that way it is a
;;   press: told where it began, and its moves after it, so a slider in a page that scrolls down follows a finger sideways;
;; - held, it opens the context menu, and where there is none it is a press.
;; Each finger has its own contact. An element hears one at a time: a second one on it is let be, and so is one that would
;; scroll while another does. A finger that comes down while a scroll runs on stops it, and taps nothing.
(define (finger-in! r type x y mods e)
  (define id (pointer-event-id e))
  (define c (contact-with r id))
  (define kind (and c (contact-kind c)))
  (case type
    [(pointer-down)
     (define stopped? (stop-pan! r))
     (define target (root-hit r x y))
     (cond
       [(root-dragging r) (void)]
       [(not target) (route-pointer! r type x y 'left mods e #f)]
       [(held? r target) (void)]
       [else
        (hide-tooltip! r)
        (add-contact! r (contact id target e (if stopped? 'stopping 'waiting) #f))
        (when (and (element-enabled? target) (not stopped?)) (add-state! target 'pressed))
        ((root-request r))])]      ; the host is to know when it becomes a long press
    [(pointer-move)
     (cond
       [(not c) (when (root-dragging r) (drag-pointer! r type x y 'left mods e))]
       [else
        (case kind
          [(waiting stopping) (when (moved? c x y) (finger-moves! r c x y mods e))]
          [(press) (finger-pressed! r type x y mods e)]
          [(panning) (pan-to! r x y (event-time e))]
          [else (void)])])]
    [(pointer-up)
     (cond
       [(not c) (when (root-dragging r) (drag-pointer! r type x y 'left mods e))]
       [else
        (case kind
          [(waiting)
           (cond [(moved? c x y) (let-go! r c)]      ; the system took it: it ends outside the window
                 [else (press-late! r c) (finger-pressed! r type x y mods e)])]
          [(press) (finger-pressed! r type x y mods e)]
          [(panning) (pan-to! r x y (event-time e)) (pan-lifted! r (event-time e))]
          [else (void)])
        (drop-contact! r id)])]
    [else (void)]))
(define (moved? c x y)
  (define e (contact-event c))
  (> (max (abs (- x (event-x e))) (abs (- y (event-y e)))) slop))
(define (finger-pressed! r type x y mods e)
  (unless (drag-pointer! r type x y 'left mods e)
    (route-pointer! r type x y 'left mods (struct-copy pointer-event e [button 'left]) (root-hit r x y))))
;; What c is on is told of the press now.
(define (press-late! r c)
  (define e (struct-copy pointer-event (contact-event c) [button 'left]))
  (define target (still-in r (contact-element c)))
  (let-go! r c)
  (drop-contact! r (contact-id c))
  (when target (route-pointer! r 'pointer-down (event-x e) (event-y e) 'left (event-mods e) e target)))
(define (finger-moves! r c x y mods e)
  (define from (contact-event c))
  (define way (if (> (abs (- x (event-x from))) (abs (- y (event-y from)))) 'x 'y))
  (define target (still-in r (contact-element c)))
  (define (pans a) (if (element-enabled? a) ((element-type-pans (element-type a)) a) '()))
  (define panner (and target (findf (lambda (a) (memq way (pans a))) (cons target (element-ancestors target)))))
  (cond
    [(and panner (not (root-pan r)))
     (let-go! r c)
     (set-contact-kind! c 'panning)
     (dismiss-suggestions! r target)
     (define now (event-time e))
     (set-root-pan! r (pan (contact-id c) panner (pans panner) (list (list now x y)) 0 0 now))
     (tell-pan! r (root-pan r) 'began 0 0 now)]
    [(or panner (eq? (contact-kind c) 'stopping)) (let-go! r c)]
    [else (press-late! r c)
          (finger-pressed! r 'pointer-move x y mods e)]))

;; A finger's way, in pixels, as a scroll of what it pans: the content goes with the finger.
(define (tell-pan! r p phase dx dy time)
  (define to (scroll-target! r (pan-panner p) phase))
  (define (along axis d) (if (memq axis (pan-axes p)) (/ (- d) wheel-step) 0))
  (when (still-in r to)
    (define b (element-absolute-bounds to))
    (route! r to (make-wheel-event #:x (+ (rect-x b) (/ (rect-w b) 2)) #:y (+ (rect-y b) (/ (rect-h b) 2))
                                   #:dx (along 'x dx) #:dy (along 'y dy) #:phase phase #:time time))))
(define (pan-to! r x y time)
  (define p (root-pan r))
  (when p
    (define before (car (pan-places p)))
    (define places (pan-places p))
    (set-root-pan! r (struct-copy pan p [places (cons (list time x y) (if (> (length places) 20) (take places 20) places))]))
    (tell-pan! r p 'changed (- x (cadr before)) (- y (caddr before)) time)))
(define (pan-lifted! r time)
  (define p (root-pan r))
  (when p
    (tell-pan! r p 'ended 0 0 time)
    (define-values (vx vy) (pan-speed (pan-places p) time))
    (define-values (x y) (values (if (memq 'x (pan-axes p)) vx 0) (if (memq 'y (pan-axes p)) vy 0)))
    (set-root-pan! r (and (still-in r (pan-panner p)) (> (max (abs x) (abs y)) moving-speed)
                          (not (theme-axis (element-theme (pan-panner p)) 'reduced-motion?))
                          (struct-copy pan p [id #f] [vx x] [vy y] [time time])))
    ((root-request r))))
(define pan-step 16)     ; ms
(define (pan-due r) (let ([p (root-pan r)]) (and p (not (pan-id p)) (+ (pan-time p) pan-step))))
(define (run-pan! r now)
  (define due (pan-due r))
  (when (and due (>= now due))
    (define p (root-pan r))
    (define ms (- now (pan-time p)))
    (define-values (dx vx) (run-on (pan-vx p) ms))
    (define-values (dy vy) (run-on (pan-vy p) ms))
    (cond
      [(and (still-in r (pan-panner p)) (> (max (abs vx) (abs vy)) moving-speed))
       (set-root-pan! r (struct-copy pan p [vx vx] [vy vy] [time now]))
       (tell-pan! r p 'momentum dx dy now)]
      [else (stop-pan! r now)])))
;; What runs on stops. -> whether anything did
(define (stop-pan! r [now (current-inexact-milliseconds)])
  (define p (root-pan r))
  (cond [(and p (not (pan-id p)))
         (set-root-pan! r #f)
         (tell-pan! r p 'momentum-ended 0 0 now)
         #t]
        [else #f]))
;; The fingers held long enough, by now.
(define (press-due r)
  (for/fold ([due #f]) ([c (in-hash-values (root-contacts r))] #:when (eq? (contact-kind c) 'waiting))
    (define at (+ (event-time (contact-event c)) long-press))
    (if due (min due at) at)))
(define (long-presses! r now)
  (for ([c (in-list (hash-values (root-contacts r)))]
        #:when (and (eq? (contact-kind c) 'waiting) (>= now (+ (event-time (contact-event c)) long-press))))
    (define target (still-in r (contact-element c)))
    (define e (struct-copy pointer-event (contact-event c) [button 'right]))
    (when target
      (note-input! r #f)
      (focus-pressed! r target)
      (if (context-menu! r target (event-x e) (event-y e) e)
          (let-go! r c)
          (press-late! r c)))))

;; A scroll stays with what it began on until the next begins, momentum and all, whatever has come under the pointer since:
;; the end of it is for the element that heard the beginning. When that one is gone, what held it goes on.
(define (scroll-target! r target phase)
  (when (eq? phase 'began) (set-root-scrolling! r (if target (cons target (element-ancestors target)) '())))
  (or (and phase (findf (lambda (a) (still-in r a)) (root-scrolling r))) target))

;; The system recognised a gesture at (x, y): it goes to what is there and up from it (input.rkt's gesture-event).
(define (root-gesture! r type x y #:phase [phase #f] #:scale [scale 1] #:angle [angle 0] #:direction [direction #f]
                       #:mods [mods '()])
  (define target (root-hit r x y))
  (when target
    (route! r target (make-gesture-event type #:x x #:y y #:phase phase #:scale scale #:angle angle #:direction direction
                                         #:mods mods)))
  (void))

;; ---- drag and drop ----------------------------------------------------------------------------------
;; One drag at a time, whoever began it (rally #16). Its own begins with a left press that has moved, on the nearest
;; element there that drags something, unless an element claimed the press for itself (claim-press!). The press ends
;; then: what was pressed is pressed no more and gets no click. While it goes on, the pointer's events are the drag's,
;; and so are the keys: Escape ends it. When the pointer leaves the window, the host may hand the drag to the system
;; (drag-out). One from elsewhere, or that comes back, is told by the host with the same procedures the root's own use.

;; source: the element it began in, or #f for one from elsewhere; given: its drag, or #f; at: (cons x y) in the surface,
;; or #f while it is elsewhere; target, action: what takes it there, and how; out?: the system has it.
(struct dragging (source given data [actions #:mutable] [at #:mutable] [mods #:mutable] [target #:mutable] [action #:mutable]
                         [out? #:mutable] [scroll-at #:mutable] [preview-at #:auto #:mutable]
                         [pointer #:auto #:mutable]))      ; the id of the one that drags, #f in a drag from elsewhere
(define drag-start 5)            ; how far a press moves before it drags
(define drag-scroll-edge 20)     ; how near its edge what scrolls does so under a drag
(define drag-scroll-step 50)     ; ms from one step to the next

(define (drag-of el x y)
  (define own (property el 'drag))
  (define d (or (and own (perform #:default #f own x y)) ((element-type-drag (element-type el)) el x y)))
  (unless (or (not d) (drag? d)) (raise-result-error 'drag "(or/c #f drag?)" d))
  d)
(define (drop-target-of el) (or (property el 'drop) ((element-type-drop (element-type el)) el)))

;; The pointer did something: #t when it was a drag's.
(define (drag-pointer! r type x y button mods e)
  (define d (root-dragging r))
  (define id (and (pointer-event? e) (pointer-event-id e)))
  (define c (and id (contact-with r id)))
  (define p (and c (contact-drag-from c)))
  (cond
    [(and d (or (dragging-out? d) (not (dragging-source d)))) #f]      ; the system tells of it
    [(and d id (not (eq? type 'pointer-leave)) (not (eqv? id (dragging-pointer d)))) #t]              ; another pointer than the one that drags
    [d (case type
         [(pointer-move)
          (unless (and (outside? r x y) (hand-out! r d)) (root-drag-over! r x y (dragging-data d) #:mods mods))
          #t]
         [(pointer-leave) (or (hand-out! r d) (root-drag-leave! r)) #t]
         [(pointer-up) (when (eq? button 'left) (end-drag! r (root-drop! r x y (dragging-data d) #:mods mods))) #t]
         [(wheel) #f]
         [else #t])]
    [(and p (eq? type 'pointer-move))
     (define el (still-in r (contact-element c)))
     (cond
       [(not el) (set-contact-drag-from! c #f) #f]
       [(> (max (abs (- x (car p))) (abs (- y (cdr p)))) drag-start)
        (set-contact-drag-from! c #f)
        (define-values (source given) (find-drag r el (car p) (cdr p)))
        (cond [given (begin-drag! r source given x y mods id) #t]
              [else #f])]
       [else #f])]
    [else (when (and c (memq type '(pointer-up pointer-down))) (set-contact-drag-from! c #f)) #f]))
;; Whether (x, y) is past the window, and over no popup of it that takes the pointer there.
(define (outside? r x y)
  (not (or (and (<= 0 x) (< x (root-width r)) (<= 0 y) (< y (root-height r)))
           (for/or ([o (in-list (root-overlays r))] #:unless ((of-kind? 'tooltip) o))
             (and (memq (overlay-element o) (root-surfaced r)) (rect-contains? (element-bounds (overlay-element o)) x y))))))
(define (find-drag r el x y)
  (let up ([a el])
    (cond [(not a) (values #f #f)]
          [else (define b (element-absolute-bounds a))
                (define d (and (element-enabled? a) (drag-of a (- x (rect-x b)) (- y (rect-y b)))))
                (if d (values a d) (up (element-parent a)))])))

(define (begin-drag! r source given x y mods id)
  (define preview (drag-preview given))
  (hide-tooltip! r)
  (release-captures! r)
  (set-root-contacts! r (hasheqv))
  (set-hover! r #f)
  (set-root-dragging! r (dragging source given (drag-dragged given) (drag-actions given) #f mods #f #f #f #f))
  (set-dragging-pointer! (root-dragging r) id)
  (when preview
    (define d (root-dragging r))
    (set-dragging-preview-at! d (preview-place x y))
    (root-open-overlay! r preview #:anchor (lambda () (dragging-preview-at d)) #:placement 'pointer #:kind 'tooltip #:from source))
  (root-drag-over! r x y (drag-dragged given) #:mods mods))

;; The host is offered the drag, once each time it leaves. It lets go of the preview, which the system shows from then.
(define (hand-out! r d)
  (define given (dragging-given d))
  (and (not (drag-within-window? given))
       ((root-drag-out r) given)
       (begin (set-dragging-out?! d #t) (root-drag-leave! r) (close-preview! r d) #t)))
(define (close-preview! r d)
  (define preview (and (dragging-given d) (drag-preview (dragging-given d))))
  (when (and preview (root-element-overlay r preview)) (root-close-overlay! r preview)))
;; The preview on show, for a host that gives the drag to the system.
(define (root-drag-preview r)
  (define d (root-dragging r))
  (define preview (and d (dragging-given d) (drag-preview (dragging-given d))))
  (and preview (root-element-overlay r preview) preview))
;; el and what is in it alone, with its top left at the frame's.
(define (root-paint-element! r el frame)
  (define b (element-bounds el))
  ;; el is an overlay's: its bounds are in the surface's coordinates, as what the effects cover is
  (paint-on! frame
    (lambda (g)
      (call-with-translation g (- (rect-x b)) (- (rect-y b))
        (lambda () (paint-element el g b 0 0 #f (scene (root-effects r) (effect-covers r '()) '() (hasheq))))))))
(define (root-element-overlay r el) (findf (lambda (o) (eq? (overlay-element o) el)) (root-overlays r)))
;; What shows what is dragged goes clear of the pointer.
(define (preview-place x y) (rect (+ x 12) (+ y 12) 0 0))

;; A drag is over (x, y). -> what a drop there would do, or #f. data and actions are for one from elsewhere; the root's
;; own has them.
(define (root-drag-over! r x y data #:actions [actions '(move copy)] #:mods [mods '()])
  (define d (the-drag! r data actions))
  (define at (cons x y))
  (move-preview! r d x y)
  (set-dragging-at! d at) (set-dragging-mods! d mods)
  (unless (dragging-scroll-at d) (set-dragging-scroll-at! d (+ (current-inexact-milliseconds) (* 4 drag-scroll-step))))
  (define-values (target action) (find-target r d))
  (aim! r d target action)
  action)
(define (the-drag! r data actions)
  (define d (or (root-dragging r)
                (let ([d (dragging #f #f data actions #f '() #f #f #f #f)]) (set-root-dragging! r d) d)))
  ;; what its source allows changes with the keys held
  (unless (dragging-source d) (set-dragging-actions! d actions))
  d)

;; The nearest element there that takes the drag, and how it would.
(define (find-target r d)
  (define at (dragging-at d))
  (define el (root-find r (car at) (cdr at) (lambda (el x y) (or (claims? el x y) (and (drop-target-of el) #t)))))
  (let up ([a el])
    (cond
      [(not a) (values #f #f)]
      [else
       (define t (and (element-enabled? a) (drop-target-of a)))
       (define action (and t (perform #:default #f (drop-target-over t) (event-in a d))))
       (if (and action (memq action (dragging-actions d))) (values a action) (up (element-parent a)))])))
(define (event-in el d)
  (define b (element-absolute-bounds el))
  (drop-event (dragging-data d) (- (car (dragging-at d)) (rect-x b)) (- (cdr (dragging-at d)) (rect-y b))
              (dragging-actions d) (dragging-mods d)))
(define (aim! r d target action)
  (define was (dragging-target d))
  (set-dragging-target! d target) (set-dragging-action! d action)
  (unless (eq? was target)
    (when was
      (remove-state! was 'drop-target)
      (let ([t (drop-target-of was)]) (when t (perform (drop-target-on-leave t)))))
    (when target (add-state! target 'drop-target))))

;; It is over the window no more. One from elsewhere is forgotten.
(define (root-drag-leave! r)
  (define d (root-dragging r))
  (when d
    (aim! r d #f #f)
    (set-dragging-at! d #f) (set-dragging-scroll-at! d #f)
    (unless (dragging-source d) (set-root-dragging! r #f)))
  (void))

;; It is dropped at (x, y): the target is told. -> the action done, or #f.
(define (root-drop! r x y data #:actions [actions '(move copy)] #:mods [mods '()])
  (define action (root-drag-over! r x y data #:actions actions #:mods mods))
  (define d (root-dragging r))
  (define target (and action (dragging-target d)))
  (when target
    (define e (event-in target d))
    (define on-drop (drop-target-on-drop (drop-target-of target)))
    (root-drag-leave! r)
    (perform on-drop e action))
  (unless target (root-drag-leave! r))
  action)

;; The root's own drag is over; its source hears what was done. For a host, once the system says so.
(define (end-drag! r action)
  (define d (root-dragging r))
  (when d
    (root-drag-leave! r)
    (set-root-dragging! r #f)
    (close-preview! r d)
    (when (dragging-given d) (perform (drag-on-end (dragging-given d)) action))))
;; What is being dragged in or over r now, or #f.
(define (root-dragged r) (let ([d (root-dragging r)]) (and d (dragging-data d))))
(define (root-drag-ended! r action) (end-drag! r action) (void))

(define (move-preview! r d x y)
  (define preview (and (dragging-given d) (drag-preview (dragging-given d))))
  (when (and preview (overlay-of r preview))
    (set-dragging-preview-at! d (preview-place x y))
    (add-damage! r (element-bounds preview))
    ((root-request r))))

;; Held near the edge of what scrolls, a drag scrolls it: the nearest that takes a wheel's step there.
(define (drag-scroll! r now)
  (define d (root-dragging r))
  (when (and d (dragging-at d) (dragging-scroll-at d) (>= now (dragging-scroll-at d)))
    (set-dragging-scroll-at! d (+ now drag-scroll-step))
    (define x (car (dragging-at d))) (define y (cdr (dragging-at d)))
    (define (way at from len)
      (define edge (min drag-scroll-edge (/ len 4)))
      (cond [(<= from at (+ from edge)) -1] [(<= (- (+ from len) edge) at (+ from len)) 1] [else 0]))
    (define scrolled?
      (let up ([a (root-hit r x y)])
        (and a
             (let* ([b (element-damage-bounds a)] [o (element-absolute-bounds a)]
                    [dx (way x (rect-x b) (rect-w b))] [dy (way y (rect-y b) (rect-h b))])
               (or (and (not (and (zero? dx) (zero? dy))) (element-enabled? a)
                        ((element-type-on-event (element-type a)) a (make-wheel-event #:x (- x (rect-x o)) #:y (- y (rect-y o)) #:dx dx #:dy dy #:time now)))
                   (up (element-parent a)))))))
    ;; what is under it may be something else now
    (when scrolled?
      (define-values (target action) (find-target r d))
      (aim! r d target action))))

;; ---- the keyboard and the focus ---------------------------------------------------------------------

;; Runs what a menu item holds. An action that is a standard editing command goes first to the element with the
;; focus and up from it, or to from and up (what a context menu opened at); the action itself runs when none takes it.
(define (root-perform! r f #:from [from #f])
  (define edit (and (action? f) (action-edit f)))
  (define el (or (still-in r from) (root-focused r)))
  (unless (and edit el (route! r el (make-edit-event edit)))
    (perform f)))

;; The editing commands that elements take now, as root-perform! offers them, each with whether there is anything
;; for it to do: the nearest element that takes one answers for it.
(define (root-edits r #:from [from #f])
  (define el (or (still-in r from) (root-focused r)))
  (for*/fold ([h (hasheq)]) ([a (in-list (if el (cons el (element-ancestors el)) '()))]
                             [(k ready?) (in-hash ((element-type-edits (element-type a)) a))])
    (if (hash-has-key? h k) h (hash-set h k ready?))))

;; The element with the focus: in the tree, or awaited there by the next frame.
(define (root-focused r) (if (root-focus-awaited? r) (root-focus r) (still-in r (root-focus r))))

;; A roving group's focusable descendants, and the one Tab stops at: the last focused, or the first; in a group with the
;; role 'radio-group, the checked one while there is one.
(define (roving-items g)
  (filter (lambda (k) (and (element-focusable? k) (element-visible? k))) (element-descendants g)))
(define (roving-current g)
  (define its (roving-items g))
  (define last-one (element-datum g 'roving-current #f))
  (or (and (radio? g) (findf (lambda (k) (memq 'checked (element-style-states k))) its))
      (if (and last-one (memq last-one its)) last-one (and (pair? its) (car its)))))
(define (radio? g) (eq? (property g 'role) 'radio-group))
(define (roving-group el)
  (for/first ([a (in-list (element-ancestors el))] #:when (property a 'roving)) a))

;; The focusable elements in tree order that Tab stops at: in a roving group, only its current one.
;; One walk down: `only` is the one element the roving groups above allow (#f: any; 'none: none),
;; and a subtree that is hidden or disabled is not entered.
(define (focus-order r)
  (define holding (findf (of-kind? 'menu 'modal) (root-overlays r)))
  (define top (if holding (overlay-element holding) (root-element r)))
  (let walk ([el top] [only #f] [after '()])
    (cond
      [(not (and (element-visible? el) (property el 'enabled?))) after]
      [else
       (define below
         (cond [(not (property el 'roving)) only]
               [else (define current (roving-current el))
                     (if (and current (or (not only) (eq? only current))) current 'none)]))
       (define rest
         (for/foldr ([acc after]) ([k (in-list (element-children el))]) (walk k below acc)))
       (if (and (or (not only) (eq? only el)) (element-focusable? el)) (cons el rest) rest)])))

;; An arrow key along a roving group's axis, Home or End, moves the focus within the group. Among radio buttons an arrow
;; along either axis does, and chooses the one it comes to (WAI-ARIA's radio group).
(define (roving-key! r f key)
  (define g (and f (roving-group f)))
  (and g
       (let* ([v? (eq? (property g 'roving) 'vertical)]
              [rtl? (eq? (property g 'direction) 'rtl)]
              [next (if v? 'down (if rtl? 'left 'right))]
              [prev (if v? 'up (if rtl? 'right 'left))]
              [its (roving-items g)]
              [i (or (for/first ([k (in-list its)] [j (in-naturals)] #:when (eq? k f)) j) 0)]
              [n (length its)])
         (define-values (next* prev*) (if (radio? g) (values (list 'down (if rtl? 'left 'right)) (list 'up (if rtl? 'right 'left)))
                                          (values (list next) (list prev))))
         (define j (cond [(zero? n) #f]
                         [(memq key next*) (modulo (add1 i) n)] [(memq key prev*) (modulo (sub1 i) n)]
                         [(eq? key 'home) 0] [(eq? key 'end) (sub1 n)] [else #f]))
         (when j
           (define to (list-ref its j))
           (root-focus! r to)
           (when (and (radio? g) (not (memq 'checked (element-style-states to)))) (fire! to (make-pointer-event 'click))))
         (and j #t))))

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
    (root-accessibility-changed! r)
    (when old (remove-state! old 'focused) (remove-state! old 'focus-visible) (route! r old (make-focus-event 'blur)))
    (when el
      (for ([a (in-list (element-ancestors el))] #:when (property a 'roving))
        (hash-set! (element-data a) 'roving-current el))
      (add-state! el 'focused)
      (when (root-keyboard? r) (add-state! el 'focus-visible))
      (route! r el (make-focus-event 'focus)))
    (dismiss-suggestions! r el)))

;; The person used the keyboard, or the pointer. The focus shows its ring ('focus-visible) to who is moving it with
;; keys, and one a press gave does not (#269); a program that moves it leaves this as it is, so a dialog opened by a
;; click starts without a ring and one opened by a key with it.
(define (note-input! r keyboard?)
  (unless (eq? keyboard? (root-keyboard? r))
    (set-root-keyboard?! r keyboard?)
    (define f (root-focus r))
    (when f (if keyboard? (add-state! f 'focus-visible) (remove-state! f 'focus-visible)))))

;; type: 'key-down 'key-up 'char. A key nothing takes: Tab and Shift-Tab move the focus.
;; Where a key goes while nothing has the focus: the application's own tree. An element that Rally puts around that one,
;; as the drawn menu bar's frame, names it under 'content in its element-data, and hears what it leaves. While a modal
;; overlay is open, to that.
(define (unfocused-target r)
  (define top (or (root-modal r) (root-element r)))
  (element-datum top 'content top))
;; Where a key goes when the element with the focus takes none now, as a button that its own press disabled: to what it is
;; in, whose keys go on working. Not when that is behind a modal overlay.
(define (around-focused r)
  (define target (unfocused-target r))
  (define f (root-focused r))
  (if (and f (memq target (element-ancestors f))) (element-parent f) target))
;; The element of the topmost modal overlay, or #f.
(define (root-modal r)
  (define o (findf (of-kind? 'modal) (root-overlays r)))
  (and o (overlay-element o)))

;; unshifted: what the key types without Shift, which a shortcut written with Shift and a sign is heard by (keys.rkt)
(define (root-key! r type key #:mods [mods '()] #:unshifted [unshifted #f])
  (parameterize ([current-unshifted-key unshifted])
    (dispatch-key! r type key mods)))
(define (dispatch-key! r type key mods)
  (define e (make-key-event type key #:mods mods))
  (define f (let ([f (root-focused r)]) (and f (element-focusable? f) f)))
  (when (eq? type 'key-down)
    (hide-tooltip! r)
    ;; not a shortcut's key: copying what a click selected is still the pointer's work
    (when (null? (remq 'shift mods)) (note-input! r #t)))
  (define dragged (let ([d (root-dragging r)]) (and d (not (dragging-out? d)) (dragging-source d))))
  (define target (or f (around-focused r)))
  (define keeper (keeper-of target key mods))
  (define taken (or (and dragged (begin (when (and (eq? key 'escape) (eq? type 'key-down)) (end-drag! r #f)) #t))
                    (and (for/or ([h (in-list (root-key-hooks r))]) (and (h type key mods) #t))
                         ;; a shortcut: no element got it
                         (let ([w (root-watcher r)]) (when w ((perform #:default void (window-watcher-on-event w) e #f) #t)) #t))
                    (route! r (or keeper target) e)))
  (cond
    [taken #t]
    [(and (eq? type 'key-down) (eq? key 'escape) (findf (of-kind? 'menu 'suggestions) (root-overlays r)))
     => (lambda (o) (dismiss! r o) #t)]
    [(and (eq? type 'key-down) (or (eq? key 'menu) (and (eq? key 'f10) (equal? mods '(shift)))))
     ;; the keyboard's context menu: under the focused element's caret, else at its lower left
     (define el (or f (unfocused-target r)))
     (define caret (root-caret-rect r))
     (define at (and caret (rect-intersect caret (element-absolute-bounds el))))
     (define b (if (and at (not (rect-empty? at))) (rect-translate at -4 0) (element-absolute-bounds el)))
     (context-menu! r el (+ (rect-x b) 4) (rect-bottom b) e)]
    [(and (eq? type 'key-down) (null? mods) (not keeper) (roving-key! r f key)) #t]
    [(and (eq? type 'key-down) (eq? key 'tab) (null? (remq 'shift mods)))
     (define order (focus-order r))
     (cond
       [(null? order) #f]
       [else
        (define i (or (index-of order f eq?) (if (memq 'shift mods) 0 -1)))
        (root-focus! r (list-ref order (modulo (+ i (if (memq 'shift mods) -1 1)) (length order))))
        #t])]
    [else #f]))

;; An input method's text: to the focused element, as a key is. #t when something took it.
(define (root-text-input! r type text #:start [start 0] #:length [len 0])
  (hide-tooltip! r)
  (define f (let ([f (root-focused r)]) (and f (element-focusable? f) f)))
  (and (route! r (or f (unfocused-target r)) (make-text-event type text #:start start #:length len)) #t))

(define (root-caret-rect r)
  (define f (still-in r (root-focus r)))
  (define c (and f (element-datum f 'caret-rect #f)))
  (and c (let ([a (element-absolute-bounds f)])
           (shown-from r f (rect (+ (rect-x a) (rect-x c)) (+ (rect-y a) (rect-y c)) (rect-w c) (rect-h c))))))

;; ---- overlays -----------------------------------------------------------------------------------

(define (all-elements r)
  (append (cons (root-element r) (element-descendants (root-element r)))
          (append* (for/list ([o (in-list (root-overlays r))])
                     (cons (overlay-element o) (element-descendants (overlay-element o)))))))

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
  (when from (take-context! el from))
  (set-element-owner! el (root-owner r))
  (set-root-overlays! r (cons (overlay el anchor placement kind on-dismiss (root-focus r) from pass-through)
                              (root-overlays r)))
  (invalidate-subtree! el '(measure paint style accessibility))
  (set-root-layout?! r #t)
  (set-hover! r #f)
  ;; nothing behind a modal one keeps the keys, also when nothing in it takes them
  (when (or focus (eq? kind 'modal)) (root-focus! r focus))
  ((root-request r)))

(define (overlay-of r el) (findf (lambda (o) (eq? (overlay-element o) el)) (root-overlays r)))
(define (root-close-overlay! r el)
  (define o (overlay-of r el))
  (when o
    (leave-surface! r el)
    (set-root-overlays! r (remq o (root-overlays r)))
    (note-damage! r el)
    (hash-remove! (element-data el) 'effect)      ; opened again, it arrives again
    ;; a press inside the popup ends with it; one elsewhere (a thumb held while a tooltip goes) goes on
    (release-captures! r (lambda (cap) (within? cap el)))
    (set-hover! r #f)
    (set-element-owner! el #f)
    (let ([at (element-datum el 'opened-at #f)]) (when at (remove-state! at 'menu)))
    (set-root-accessibility-dirty?! r #t)
    (when (let ([f (root-focus r)]) (if f (within? f el) ((of-kind? 'modal) o)))
      (root-focus! r (still-in r (overlay-return-focus o))))
    ((root-request r))))

(define (menus r) (filter (of-kind? 'menu) (root-overlays r)))
;; Closes one that the person, or the host, is done with, and tells whoever opened it.
(define (dismiss! r o)
  (root-close-overlay! r (overlay-element o))
  (perform (overlay-on-dismiss o)))
(define (root-dismiss-overlay! r el) (let ([o (overlay-of r el)]) (when o (dismiss! r o))))

;; el is top or in it.
(define (within? el top) (or (eq? el top) (and (memq top (element-ancestors el)) #t)))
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
  (for ([o (in-list (filter (of-kind? 'menu 'suggestions) (root-overlays r)))]) (root-dismiss-overlay! r (overlay-element o))))

(define (root-overlays* r) (map overlay-element (root-overlays r)))

;; ---- context menus -------------------------------------------------------------------------------

;; What a 'context-menu property asks for, as a menu element or #f: a list of actions and separators,
;; or a procedure, of nothing or of el, that gives a list, an element or #f. The menu itself is a control (controls/menu.rkt, a
;; higher layer), which registers how a list becomes one when it is loaded; every window host loads it.
(define (context-menu-of m el edits)
  (define v (cond [(not (procedure? m)) m]
                  [(procedure-arity-includes? m 0) (perform #:default #f m)]
                  [else (perform #:default #f m el)]))
  (cond [(not (or (pair? v) (element? v))) #f]
        [context-menu-maker (context-menu-maker v edits)]
        [(element? v) v]
        [else (error 'context-menu "a menu given as a list needs controls/menu.rkt: require it")]))
(define context-menu-maker #f)
(define (set-context-menu-maker! f) (set! context-menu-maker f))

;; 'context-menu to el; when nothing takes it, the nearest 'context-menu property builds a menu,
;; opened at (x, y) in surface coordinates. #t when a menu opened or a handler took it.
(define (context-menu! r el x y e)
  (define ce (if (pointer-event? e)
                 (struct-copy pointer-event e [type 'context-menu] [x x] [y y] [clicks 1])
                 (make-pointer-event 'context-menu #:x x #:y y #:mods (event-mods e))))
  (cond
    [(route! r el ce) #t]
    [(for/or ([a (in-list (cons el (element-ancestors el)))])
       (define m (property a 'context-menu))
       (and m (element-enabled? a) (cons m a)))
     => (lambda (found)
          (define menu (context-menu-of (car found) (cdr found) (root-edits r #:from el)))
          (cond
            [menu (hash-set! (element-data menu) 'opened-at el)
                  (add-state! el 'menu)
                  (root-open-overlay! r menu #:anchor (rect x y 0 0) #:placement 'pointer #:focus menu #:from el)
                  #t]
            [else #f]))]
    [else #f]))

;; ---- tooltips and time --------------------------------------------------------------------------

(define (tooltip-owner el)
  (and el (for/first ([a (in-list (cons el (element-ancestors el)))]
                      #:when (let ([t (property a 'tooltip)]) (and (string? t) (not (string=? t "")))))
            a)))
(define (note-tooltip! r target x y now)
  (define owner (and (null? (menus r)) (tooltip-owner target)))
  (define pending (root-tip-pending r))
  (define shown (root-tip r))
  (cond
    [(and shown (eq? owner (car shown))) (void)]                 ; still over the one showing
    [(and pending (eq? owner (vector-ref pending 0)))            ; still waiting on the same one
     (vector-set! pending 1 x) (vector-set! pending 2 y)]
    [else
     (hide-tooltip! r)
     (set-root-tip-pending! r (and owner (vector owner x y (+ now tooltip-delay))))]))
(define (hide-tooltip! r)
  (set-root-tip-pending! r #f)
  (define shown (root-tip r))
  (when shown (root-dismiss-overlay! r (cdr shown))))

;; The time, in milliseconds, at which the root wants root-tick! called, or #f.
(define (root-next-deadline r)
  (define p (root-tip-pending r))
  (define drag (let ([ds (filter values (list (let ([d (root-dragging r)]) (and d (dragging-scroll-at d))) (press-due r) (pan-due r)))])
                 (and (pair? ds) (apply min ds))))
  (for/fold ([d (if (and p drag) (min (vector-ref p 3) drag) (or drag (and p (vector-ref p 3))))]) ([w (in-hash-values (root-wakes r))]) (if d (min d (car w)) (car w))))
;; Calls (proc now) once, ms after `from`, unless el has left the tree by then. An element has one such call to come: a
;; later one takes its place, and a proc of #f takes it back. A proc that wants another asks again, from its now.
(define (element-wake! el ms proc #:from [from (current-inexact-milliseconds)])
  (define r (element-root-of el))
  (when r (set-root-wakes! r (if proc (hash-set (root-wakes r) el (cons (+ from ms) proc)) (hash-remove (root-wakes r) el)))))
(define (root-tick! r now)
  (for ([(el w) (in-hash (root-wakes r))] #:when (>= now (car w)))
    (set-root-wakes! r (hash-remove (root-wakes r) el))
    (when (eq? (element-root-of el) r) ((cdr w) now)))
  (drag-scroll! r now)
  (long-presses! r now)
  (run-pan! r now)
  (define p (root-tip-pending r))
  (when (and p (>= now (vector-ref p 3)))
    (set-root-tip-pending! r #f)
    (define owner (vector-ref p 0))
    (when (element-root-of? r owner)
      (define tip (make-tooltip (property owner 'tooltip) (element-theme owner)))
      (set-root-tip! r (cons owner tip))
      ;; below the pointer, clear of the cursor
      (root-open-overlay! r tip #:anchor (rect (vector-ref p 1) (+ (vector-ref p 2) 20) 0 0)
                          #:placement 'pointer #:kind 'tooltip #:from owner
                          #:on-dismiss (lambda () (set-root-tip! r #f))))))
(define (root-tooltip r) (let ([t (root-tip r)]) (and t (cdr t))))
;; The root el's tree is in: its top element's owner answers 'root.
(define (element-root-of el)
  (define o (element-owner (element-root el)))
  (and o (o 'root)))

(define (element-root-of? r el) (eq? (element-root el) (root-element r)))
