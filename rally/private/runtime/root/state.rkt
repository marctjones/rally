#lang racket/base
;; The state of a root, and what every part of it asks of that (layer 5; root.rkt is what the rest of Rally requires). What is
;; its own of one part's work is in that part's module; the struct is here, as they all share it.
(require racket/contract/base "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" (only-in "../../tree/invoker.rkt" invoke-callback) "../../mechanisms/touch.rkt"
         "../../drawing/theme.rkt")
(provide (struct-out root) (struct-out window-watcher) root-made-hook set-root-made-hook! (struct-out frame-work) add-damage-now!
  (struct-out popup-host) popup-margins/c overlay-kind/c (struct-out overlay) of-kind? roots all-roots root-theme* root-set-theme! root-renew-theme!
  root-theme-changed! damage-everything! element-theme add-damage! effect-due! nothing rect-with grown root-add-frame-hook! root-remove-frame-hook!
  root-add-key-hook! root-remove-key-hook! mark-accessibility! stale-hints! root-accessibility-changed! settle! element-after-layout! put-off! in-frame element-frame-time
  element-may-move? element-animate! everywhere or-put-back popup-box element-keep-keys! fire! fire-within! still-in root-hovered root-element-overlay root-modal overlay-of
  menus within? root-overlays* element-wake! element-root-of)

(struct root (element effects [effects-due #:mutable]
              [reshaped #:mutable]   ; those of effects whose filters blur or move them (reshapes?), element -> #t
              [glazed #:mutable]     ; those of effects that have a glass or a behind under them, element -> which
              [backdrops #:mutable]  ; what the host was last told to lay behind the window (tell-backdrops!)
              [backdrop-host #:mutable]   ; what tells it, or #f, with the names it has: (cons names proc)
              [slow #:mutable]       ; how many frames with glass in a row were over budget; at slow-frames it stays (time-glass!)
              [width #:mutable] [height #:mutable] [scale #:mutable] [theme #:mutable] request
              [damage #:mutable] [differing #:mutable] [surface #:mutable] [focus #:mutable] [focus-awaited? #:mutable] [hover #:mutable]
              [contacts #:mutable]   ; the pointers that are down: id -> contact (mechanisms/touch.rkt)
              [layout? #:mutable] [boundaries #:mutable] [style-dirty #:mutable]
              [host #:mutable] [overlays #:mutable]
              [tip-pending #:mutable] [tip #:mutable]
              [accessibility-dirty? #:mutable] [frame-hooks #:mutable] [key-hooks #:mutable]
              [wakes #:mutable]     ; element -> (cons due-ms proc)
              [pointer #:mutable]   ; where the pointer is, (cons x y), or #f when it is outside
              [settling #:mutable]    ; thunks to run once layout is done, newest first
              [pan #:mutable]        ; the finger that scrolls, or what it left running on, or #f
              [dragging #:mutable]   ; the drag there is, or #f
              [drag-out #:mutable]   ; the host's: (drag -> whether the system has taken it over)
              [keys-held #:mutable]  ; the keys of a sequence pressed so far (overlays.rkt's keys-held), the sign that tells that they do nothing, or #f
              [keyboard? #:mutable]  ; whether the person last used the keyboard, not the pointer: the focus then shows its ring
              [menus #:mutable]      ; the menu-service that its host gave it, or #f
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
              [accessibility-tree #:mutable]    ; the kept tree (kept-tree.rkt), or #f
              [accessibility-marks #:mutable]   ; what changed since the kept tree was last read, or #f without one
              [scrolling #:mutable]    ; what fingers scroll: where they began and up from it, or '()
              [contents-watch #:mutable]   ; a box that is set when anything in the window's own tree changes, or #f: nobody asks
              sights                   ; element -> what to ask in each frame once its layout is done (element-watch-sight!)
              stale-hints              ; an element that says what is under the pointer or has the focus -> whether that may have changed
              [explained #:mutable]    ; the explanation that is open, why something is off: (cons element panel), or #f (off.rkt)
              [off-pressed #:mutable]))   ; what is off and says why, while the left button is down on it, or #f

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
;; stay inside the surface, or, where the host has popups of its own, on one of those (popup-host, above).
;; What it does with the focus and the pointer is its kind (rally #214):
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
;; owner: whose code opened it, and so whose on-dismiss is
(struct overlay (element anchor placement kind on-dismiss return-focus from pass-through owner))
(define ((of-kind? . kinds) o) (and (memq (overlay-kind o) kinds) #t))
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
  (define made (and maker (perform #:default #f #:owner #f maker)))
  (when made (set-root-theme! r made))
  (unless (same-theme? was (root-theme* r)) (root-theme-changed! r)))
(define (root-theme-changed! r)
  (for ([top (in-list (cons (root-element r) (map overlay-element (root-overlays r))))])
    (invalidate-subtree! top '(style measure paint accessibility)))
  (set-root-ghosts! r '())
  (damage-everything! r))
(define (damage-everything! r)
  (set-root-damage! r (cons (rect 0 0 (root-width r) (root-height r)) (map popup-box (root-surfaced r)))))

;; The theme an element is drawn and styled with: its own or inherited 'theme, else the root's, which is also what it has where a
;; program's procedure for it fails.
(define (element-theme el)
  (define t (property el 'theme))
  (cond [(procedure? t) (perform #:default (current-theme) #:element el #:name 'theme t)] [t t] [else (current-theme)]))
(define (add-damage! r b) (unless (rect-empty? b) (set-root-damage! r (cons b (root-damage r)))))
;; Whose style or property changed is looked at in the frame, once its style and its place are settled.
(define (effect-due! r el) (set-root-effects-due! r (cons el (root-effects-due r))))
(define nothing (rect 0 0 0 0))
(define (rect-with a b) (cond [(rect-empty? a) b] [(rect-empty? b) a] [else (rect-union a b)]))
(define (grown b by) (if (or (zero? by) (rect-empty? b)) b (rect (- (rect-x b) by) (- (rect-y b) by) (+ (rect-w b) by by) (+ (rect-h b) by by))))

;; Frame hooks: (hook r) runs at the end of each frame, after layout, so it sees final bounds
;; (accessibility.rkt sends the accessibility tree's changes from one). root-accessibility-dirty? says whether
;; anything that the accessibility tree shows may have changed since the hook last cleared it.
(define (root-add-frame-hook! r h) (set-root-frame-hooks! r (append (root-frame-hooks r) (list h))))
(define (root-remove-frame-hook! r h) (set-root-frame-hooks! r (remq h (root-frame-hooks r))))
(define (root-add-key-hook! r h) (set-root-key-hooks! r (cons h (root-key-hooks r))))
(define (root-remove-key-hook! r h) (set-root-key-hooks! r (remq h (root-key-hooks r))))
;; Something that a line of hints (elements/hint-line.rkt) reads may have changed. -> whether there is one
(define (stale-hints! r)
  (define h (root-stale-hints r))
  (and (positive? (hash-count h))
       (begin (for ([el (in-list (hash-keys h))]) (hash-set! h el #t)) #t)))
;; What the kept tree is to read again is marked: an element, and with 'subtree all in it. Its keys are held weakly, so that one
;; that nobody reads for a while holds nothing.
(define (mark-accessibility! r el [what 'self])
  (define watch (root-contents-watch r))
  (when (and watch (eq? (element-root el) (root-element r))) (set-box! watch #t))
  (stale-hints! r)
  (define marks (root-accessibility-marks r))
  (when marks
    (unless (eq? (hash-ref marks el #f) 'subtree) (hash-set! marks el what))))
;; Anything may have changed, all of the tree is read again.
(define (root-accessibility-changed! r)
  (for ([top (in-list (cons (root-element r) (map overlay-element (root-overlays r))))]) (mark-accessibility! r top 'subtree))
  (set-root-accessibility-dirty?! r #t)
  ((root-request r)))

;; What layout put off (element-after-layout!), in the order it came up. It may mark the tree dirty again. One that raises is not run
;; again; those after it are, at the next frame.
(define (settle! r)
  (define left (reverse (root-settling r)))
  (set-root-settling! r '())
  (or-put-back (lambda () (let next () (when (pair? left) (let ([t (car left)]) (set! left (cdr left)) (t) (next)))))
               (lambda () (set-root-settling! r (append (root-settling r) (reverse left))))))
;; proc is a program's where el's type is, or where an owner made it: it is called as its hooks are
(define (element-after-layout! el proc)
  (define r (element-root-of el))
  (when r
    (put-off! r (if (element-guarded? el) (lambda () (invoke-callback #:element el #:kind 'layout #:name 'after-layout proc)) proc))))
;; Runs thunk, and then put-back! where a raise or a jump left it early: a part of a frame that takes marks off gives them back, so that
;; the next frame does what this one did not.
(define (or-put-back thunk put-back!)
  (define done? #f)
  (dynamic-wind void
                (lambda () (begin0 (thunk) (set! done? #t)))
                (lambda () (unless done? (put-back!)))))
(define (put-off! r proc) (set-root-settling! r (cons proc (root-settling r))))

;; Runs thunk as part of a frame: what it shows is as of the root's time.
(define (in-frame r thunk)
  (dynamic-wind (lambda () (set-root-in-frame?! r #t)) thunk (lambda () (set-root-in-frame?! r #f))))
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
(define everywhere (rect -1e9 -1e9 2e9 2e9))
;; All that the popup of an overlay shows, in surface coordinates: the overlay and its margins.
(define (popup-box el)
  (define b (element-bounds el))
  (define-values (left top right bottom) (apply values (element-datum el 'margins '(0 0 0 0))))
  (rect (- (rect-x b) left) (- (rect-y b) top) (+ (rect-w b) left right) (+ (rect-h b) top bottom)))

;; Who a key goes to in place of el: the outermost of el and what it is in that keeps the key from what it holds, or #f.
(define (element-keep-keys! el keys)
  (hash-set! (element-data el) 'kept-keys (for/hash ([k (in-list keys)]) (values k #t))))

;; An element sends itself an event (a button pressed from the keyboard fires 'click).
(define (fire! el e)
  (define host (element-host (element-root el)))
  (and host ((tree-host-fire host) el e #f)))
;; The same for an owner's code: el and what of the owner's it is in hear it, and nothing beyond the owner's view.
(define (fire-within! el e)
  (define host (element-host (element-root el)))
  (and host ((tree-host-fire host) el e #t)))

;; el while it is in r's tree or an overlay of r's, else #f. The root holds elements (the focus, the
;; hover, the capture, where a closed overlay returns the focus), and a container may take any of them
;; out of the tree: whatever reads one reads it through this, so an event never goes to an element
;; that is gone (rally #157).
(define (still-in r el) (and el (eq? (element-root-of el) r) el))

(define (root-hovered r) (still-in r (root-hover r)))
(define (root-element-overlay r el) (findf (lambda (o) (eq? (overlay-element o) el)) (root-overlays r)))
;; The element of the topmost modal overlay, or #f.
(define (root-modal r)
  (define o (findf (of-kind? 'modal) (root-overlays r)))
  (and o (overlay-element o)))

(define (overlay-of r el) (findf (lambda (o) (eq? (overlay-element o) el)) (root-overlays r)))

(define (menus r) (filter (of-kind? 'menu) (root-overlays r)))

;; el is top or in it.
(define (within? el top) (or (eq? el top) (and (memq top (element-ancestors el)) #t)))

(define (root-overlays* r) (map overlay-element (root-overlays r)))
;; Calls (proc now) once, ms after `from`, unless el has left the tree by then. An element has one such call to come: a
;; later one takes its place, and a proc of #f takes it back. A proc that wants another asks again, from its now.
(define (element-wake! el ms proc #:from [from (current-inexact-milliseconds)])
  (define r (element-root-of el))
  (when r (set-root-wakes! r (if proc (hash-set (root-wakes r) el (cons (+ from ms) proc)) (hash-remove (root-wakes r) el)))))
;; The root el's tree is in: its top element's host has it.
(define (element-root-of el)
  (define h (element-host (element-root el)))
  (and h ((tree-host-root h))))

