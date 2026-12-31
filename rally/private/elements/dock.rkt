#lang racket/base
;; dock (layer 4; primitive; docs/DESIGN.md §11, rally #124): panes in splits, tab groups and side
;; panels, drawn from a layout value (dock-layout.rkt) the application holds. The dock keeps no layout:
;; what a person does is reported as a dock-edit, and shows once the application stores the layout
;; that dock-apply makes of it.
;;
;;   (define layout (signal (dock-layout (dock-tabs '(notes plan)) (dock-side 'start (dock-tabs '(files))))))
;;   (dock #:layout layout
;;         #:pane (lambda (id) (pane-view id))              the element (or inputs) a pane shows
;;         #:tab (lambda (id) (dock-tab "Notes" #:icon 'document))   its tab; the id by default
;;         #:on-edit (lambda (e) (signal-update! layout (lambda (l) (dock-apply l e))))
;;         #:on-focus-pane (lambda (id) (signal-set! current id)))   the focus came into a pane
;;   (dock-focus-pane! d id)       puts the focus in a pane: what had it there last, or the first that can
;;
;;   (dock-tab title #:icon name #:closable? #t #:edited? #f)   each may be a signal. edited?: there is something to save,
;;       which a dot after the title shows. A tab takes
;;       every element's keywords too, such as #:tooltip and #:context-menu
;;
;; A pane is made the first time it shows and kept, with its scroll, caret and focus, while its id is in
;; the layout, wherever it moves: every pane is the dock's own child, so a move changes no parent. A
;; pane behind another tab is out of the tree. A tab is made once for each pane.
;;
;; The pointer: a press on a tab shows its pane, which takes the focus; its × or the middle button
;; closes it; dragging it past a few pixels marks where a drop would put it, on a strip (among its
;; tabs), the middle of a pane (its group) or near a pane's edge (a new group there), or at the dock's
;; edge (a closed or empty side panel), and Escape drops nothing. Dividers drag, an edit for each step.
;; A strip that has no room for its tabs even at their narrowest has a button at its end, with a menu of them all.
;; The keyboard: Tab stops at each group's selected tab; the arrows along the strip, Home and End
;; show another pane, with Control and Shift an arrow moves the tab instead, Return or Down enters the
;; pane, Delete closes it. A divider moves with the arrows by 10 px, with Shift by 1.
;; When the focus was in a pane that no longer shows, the pane in its place takes it.
;;
;; Semantics: a 'tab-list of 'tabs, a 'tab-panel named by its tab, and 'splitters whose value is a size
;; in pixels, named by the tab of the pane they size. Why primitives and not a composition of split-view and tabs: those own their position
;; and choice and nest their panes, so moving a pane would rebuild or reparent it.
(require (only-in "../base/site.rkt" placed) "../base/contract.rkt" racket/list racket/match racket/math racket/string "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt"
         "../tree/semantics.rkt" "../mechanisms/layout.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt" "../runtime/behavior.rkt" (only-in "../tree/drag.rkt" drag drag-data drag-data-value drop-event-data drop-event-x drop-event-y [drop-target make-drop-target]) "../drawing/icon.rkt" "../mechanisms/dock-layout.rkt"
         "../mechanisms/dock-geometry.rkt" (only-in "../drawing/look.rkt" text-size) "../paint-kit/base.rkt"
         (only-in "../drawing/theme.rkt" theme-axis theme-metric)
         (only-in "split-view.rkt" draw-split-divider!)
         (only-in "../mechanisms/menu-item.rkt" menu-item) "menu-button.rkt" (only-in "button.rkt" button) (only-in "image.rkt" image) (only-in "../base/words.rkt" word)
         (only-in "../mechanisms/accessibility.rkt" vnode))
(provide dock dock-type dock-tab dock-tab-type dock-tab-style-names
         (contract-out
          [dock? (-> any/c boolean?)]
          [dock-tab? (-> any/c boolean?)]
          [dock-focus-pane! (-> dock? any/c boolean?)]
          [dock-pane-element (-> dock? any/c (or/c #f element?))]
          [dock-tab-element (-> dock? any/c (or/c #f dock-tab?))]
          [dock-more-buttons (-> dock? (listof element?))]
          [dock-drag (-> dock? any/c)]
          [dock-dividers (-> dock? (listof element?))]))

(define (data el k [default #f]) (hash-ref (element-data el) k default))
(define (data! el k v) (hash-set! (element-data el) k v))

;; ---- from a part to its dock -------------------------------------------------------------------------

(define (dock-of el) (findf dock? (element-ancestors el)))
(define (layout-of d) (property d 'layout))
(define (report! d edit) (run-callback! d 'on-edit edit))
;; While a divider is dragged, a value for that drag, equal to no other's: what #:on-edit reports with it is one step to a
;; person, and an undo history takes it as the group (rally-text/history.rkt). Else #f.
(define (dock-drag d) (data d 'drag))
(define (pane-of el) (data el 'pane))
(define (tab-selected? t) (let ([d (dock-of t)]) (and d (dock-selected? (layout-of d) (pane-of t)))))
(define (rtl? el) (eq? (property el 'direction) 'rtl))
;; An event's position in the dock's coordinates.
(define (in-dock d el e)
  (define a (element-absolute-bounds el)) (define b (element-absolute-bounds d))
  (values (+ (event-x e) (- (rect-x a) (rect-x b))) (+ (event-y e) (- (rect-y a) (rect-y b)))))

(define (select! t)
  (define d (dock-of t))
  (unless (tab-selected? t) (report! d (dock-select-edit (pane-of t)))))
(define (close! t) (when (property t 'closable?) (report! (dock-of t) (dock-close-edit (pane-of t)))))
(define (focus! el) (let ([r (element-root-of el)]) (when r (root-focus! r el))))

;; ---- tabs -------------------------------------------------------------------------------------------

(define (icon-size-of t) (theme-metric (element-theme t) 'icon-size))
(define gap 6)
(define pad 10)
(define close-size 16)
(define min-tab 48)

;; The tab's look with a part's rules over it: what the part does not set, its font say, is the tab's.
(define (part-look t part)
  (if part (look-over (element-look t) (element-look t part)) (element-look t)))

(define (tab-intrinsic t)
  ;; measured in the selected font, the wider, so selecting a tab moves no other
  (define-values (w h) (text-size (shown-title t) (look-ref (part-look t 'selected) 'font)))
  (size (+ (* 2 pad) (exact-ceiling w) (if (property t 'icon) (+ (icon-size-of t) gap) 0) (if (property t 'closable?) (+ (close-reach t) gap) 0))
        (+ (look-ref (element-look t) 'control-height) (theme-metric (element-theme t) 'dock-strip-pad))))

;; The title as it shows: with a dot after it while there is something to save.
(define (shown-title t) (if (property t 'edited?) (string-append (property t 'title) " \u2022") (property t 'title)))

;; The ×'s square in the tab's coordinates, and where a press is on it, which is larger for a finger.
(define (close-reach t) (max close-size (theme-metric (element-theme t) 'touch-size)))
(define (square-at-end t side)
  (define w (rect-w (element-bounds t))) (define h (rect-h (element-bounds t)))
  (define in (+ gap (/ (- (close-reach t) side) 2)))
  (rect (if (rtl? t) in (- w in side)) (floor (/ (- h side) 2)) side side))
(define (close-mark t) (square-at-end t close-size))
(define (close-rect t) (square-at-end t (close-reach t)))
(define (over-close? t x y) (and (property t 'closable?) (rect-contains? (close-rect t) x y)))

(define (tab-paint t g w h)
  (define selected? (tab-selected? t)) (define hover? (has-state? t 'hover))
  (define look (part-look t (cond [selected? 'selected] [hover? 'hover] [else #f])))
  (define radius (look-ref look 'radius 0))
  (define ink (look-ref look 'foreground))
  ;; one mark for the selected tab, as the theme says for every strip of tabs: its ground or the line under it
  (define pill? (eq? (theme-axis (element-theme t) 'tab-indicator) 'pill))
  (when (or (not selected?) pill? (look-ref look 'draw)) (draw-look! g 1 3 (- w 2) (- h 6) look (fill-ground radius)))
  (define icon (property t 'icon))
  (define icon-size (icon-size-of t))
  (define before (+ pad (if icon (+ icon-size gap) 0)))
  (define after (if (property t 'closable?) (+ gap (close-reach t) gap) pad))
  (when icon
    (draw-icon! g icon (if (rtl? t) (- w pad icon-size) pad) (floor (/ (- h icon-size) 2)) icon-size ink
                #:direction (property t 'direction)))
  (draw-text-in! g (shown-title t) (if (rtl? t) after before) 0 (max 0 (- w before after)) h look)
  (when (and (property t 'closable?) (or selected? hover?))
    (define c (close-mark t))
    (when (data t 'over-close?)
      (draw-look! g (rect-x c) (rect-y c) (rect-w c) (rect-h c) (element-look t 'close-hover) (fill-ground radius)))
    (draw-icon! g 'dismiss (+ (rect-x c) 2) (+ (rect-y c) 2) (- close-size 4) ink))
  (when (and selected? (not pill?)) (draw-look! g pad (- h 3) (max 0 (- w (* 2 pad))) 3 (element-look t 'indicator) (fill-ground 1.5)))
  (when (focused? t) (draw-ring! g t 4 4 (- w 8) (- h 8) look)))

(define (strip-tabs t) (element-children (element-parent t)))
;; Shows a tab's pane; the tab takes the focus, unless the application kept its layout.
(define (go! to)
  (select! to)
  (when (tab-selected? to) (focus! to)))
(define (move! t by)
  (define d (dock-of t)) (define tabs (strip-tabs t))
  (define to (+ (index-of tabs t eq?) by))
  (when (< -1 to (length tabs))
    (report! d (dock-move-tab-edit (pane-of t) (dock-find (layout-of d) (pane-of t)) to))))

(define (tab-key t e)
  (define tabs (strip-tabs t))
  (define key (let ([k (key-event-key e)]) (if (rtl? t) (case k [(left) 'right] [(right) 'left] [else k]) k)))
  (define mods (event-mods e))
  (define moving? (and (memq 'control mods) (memq 'shift mods) (= (length mods) 2)))
  (cond
    [(and moving? (memq key '(left right))) (move! t (if (eq? key 'left) -1 1)) #t]
    [(pair? mods) #f]
    [(roving-behavior t e #:count (length tabs) #:current (index-of tabs t eq?) #:axis 'horizontal #:wrap? #t
                      #:select! (lambda (i) (go! (list-ref tabs i))))
     #t]
    [else
     (case key
       [(enter down) (enter-pane! (dock-of t) (pane-of t))]
       [(delete) (and (property t 'closable?) (begin (close! t) #t))]
       [else #f])]))

(define (tab-event t e)
  (define d (dock-of t))
  (define (over?) (over-close? t (event-x e) (event-y e)))
  (case (event-type e)
    [(pointer-down)
     (case (pointer-event-button e)
       [(middle) (data! t 'middle? #t)]
       [(left)
        (data! t 'closing? (over?))
        (unless (over?)
          (data! t 'press #t)
          (go! t))])
     #t]
    [(pointer-move pointer-leave)
     (define on-close? (and (has-state? t 'hover) (over?)))
     (unless (eq? on-close? (data t 'over-close?)) (data! t 'over-close? on-close?) (invalidate! t '(paint)))
     #t]
    [(pointer-up)
     (cond
       [(eq? (pointer-event-button e) 'middle) (when (data t 'middle?) (close! t))]
       [(and (data t 'closing?) (over?)) (close! t)]
       ;; a plain click: the focus goes on into the pane, once it is laid out
       [(and (data t 'press) (tab-selected? t)) (show-pane! t)])
     (data! t 'press #f) (data! t 'closing? #f) (data! t 'middle? #f)
     #t]
    [(key-down) (tab-key t e)]
    [else #f]))

;; A tab is dragged as its pane, which only its own dock takes (rally #16). A press on the × drags nothing.
(struct carried (dock pane))
(define (tab-drag t x y)
  (data! t 'press #f)      ; what follows is no click
  (and (not (over-close? t x y))
       (drag (drag-data #:value (carried (dock-of t) (pane-of t))) #:actions '(move) #:within-window? #t)))
(define (dock-target d)
  (define (at e)
    (define v (drag-data-value (drop-event-data e)))
    (and (carried? v) (eq? (carried-dock v) d) (drop-at d (carried-pane v) (drop-event-x e) (drop-event-y e))))
  (make-drop-target #:over (lambda (e) (define target (at e)) (aim! d target) (and target 'move))
                    #:on-leave (lambda () (aim! d #f))
                    #:on-drop (lambda (e action) (define target (at e)) (when target (report! d (drop-target-edit target))))))
(define (aim! d target)
  (unless (equal? target (data d 'target))
    (data! d 'target target)
    (invalidate! d '(measure))))

(define (drop-at d pane x y)
  (define b (element-bounds d))
  (dock-drop (layout-of d) (data d 'spots '()) (rect-w b) (rect-h b) x y pane
             (lambda (path x) (insertion-point d path pane x)) #:direction (property d 'direction)))

;; Among the tabs of the strip at path but pane's: how many are before x, and the edge to mark.
(define (insertion-point d path pane x)
  (define strip (hash-ref (data d 'strips) path))
  (define at (rect-x (element-bounds strip)))
  (define flip? (rtl? d))
  (define others (filter (lambda (t) (not (equal? (pane-of t) pane))) (element-children strip)))
  (define (near t)
    (define b (element-bounds t))
    (+ at (if flip? (rect-right b) (rect-x b))))
  (define (far t)
    (define b (element-bounds t))
    (+ at (if flip? (rect-x b) (rect-right b))))
  (define (before? t)
    (define middle (/ (+ (near t) (far t)) 2))
    (if flip? (< x middle) (> x middle)))
  (define index (length (takef others before?)))
  (values index
          (cond [(null? others) (if flip? (rect-right (element-bounds strip)) at)]
                [(zero? index) (near (first others))]
                [else (far (list-ref others (sub1 index)))])))

(define-element dock-tab
  #:style-names (#:parts (hover selected close-hover indicator))
  #:properties (append look-properties
                       (properties [title "" measure paint accessibility #:contract string?]
                                   [icon #f measure paint #:contract (or/c #f icon-name?)]
                                   [closable? #t measure paint accessibility #:contract boolean?]
                                   [edited? #f measure paint accessibility #:contract boolean?]))
  #:content 'title
  #:intrinsic tab-intrinsic
  #:paint tab-paint
  #:on-event tab-event
  #:drag tab-drag
  #:focusable? tab-selected?      ; one stop in the Tab order for each strip
  #:role 'tab
  #:semantics (lambda (t)
                (define (select arg) (select! t))
                (define own (hasheq 'press select 'select select))
                (semantics #:role 'tab #:name (property t 'title) #:text (property t 'title)
                           #:states (if (tab-selected? t) '(selected) '())
                           #:actions (if (property t 'closable?) (hash-set own 'close (lambda (arg) (close! t))) own)
                           #:extras (let ([tabs (strip-tabs t)])
                                      `(,@(if (property t 'edited?) (list (cons 'description (word 'unsaved))) '())
                                        (position . ,(add1 (index-of tabs t eq?))) (set-size . ,(length tabs))))))
  #:rows (lambda (t)
           (if (property t 'closable?)
               (list (vnode '(close) 'button (word 'close-tab) #:bounds (close-rect t)
                            #:actions (hasheq 'press (lambda (arg) (close! t)))))
               '())))

;; A tab group's strip: its tabs at their natural widths, narrower when they do not all fit, and
;; scrolled by the wheel, or to show the selected tab, when even the narrowest do not. Then it is crowded: its tabs leave
;; room at its end for the button the dock puts over it, whose menu lists them all (#159).
(define (strip-layout s c)
  (define all-w (constraints-max-w c)) (define h (constraints-max-h c))
  (define tabs (element-children s))
  (define natural (map (lambda (t) (size-w (intrinsic-size t))) tabs))
  (define total (apply + natural))
  (define (widths-in w)
    (if (<= total w) natural (for/list ([n (in-list natural)]) (max (min n min-tab) (floor (* n (/ w total)))))))
  (define crowded? (> (apply + (widths-in all-w)) all-w))
  (define w (if crowded? (max 0 (- all-w (more-width h))) all-w))
  (define widths (widths-in w))
  (define from-x (if (rtl? s) (- all-w w) 0))      ; the button is at the left, right to left
  (set-element-clip-rect! s (and crowded? (rect from-x 0 w h)))
  (unless (eq? crowded? (data s 'crowded?))
    (data! s 'crowded? crowded?)
    ;; a strip laid out alone, as when a title changes, tells the dock, which has the button
    (element-after-layout! s (lambda ()
                               (define d (dock-of s))
                               (when (and d (not (eq? (data s 'crowded?) (more-shown? d s)))) (invalidate! d '(measure))))))
  (define spare (max 0 (- (apply + widths) w)))
  (define selected (findf tab-selected? tabs))
  (define now (list selected widths w))
  (define wanted
    (cond
      [(or (not selected) (equal? now (data s 'shown))) (data s 'offset 0)]
      [else      ; a new selection or size: the selected tab comes into view
       (define i (index-of tabs selected eq?))
       (define from (apply + (take widths i)))
       (max (- (+ from (list-ref widths i)) w) (min from (data s 'offset 0)))]))
  (define offset (max 0 (min spare wanted)))
  (data! s 'shown now) (data! s 'offset offset) (data! s 'spare spare)
  (for/fold ([x (- (exact-round offset))]) ([t (in-list tabs)] [tw (in-list widths)])
    (layout-child! t (tight tw h))
    (place-child! t (if (rtl? s) (- all-w x tw) x) 0)
    (+ x tw))
  (size all-w h))
(define-element dock-strip
  #:properties (append look-properties (properties [clip-children? #t paint #:contract boolean?]))
  #:layout strip-layout
  #:paint (lambda (s g w h)
            (define look (element-look s))
            (define bg (look-ref look 'background)) (define line (look-ref look 'border))
            (when bg (fill-rect! g bg 0 0 w h))
            (when line (fill-rect! g line 0 (- h 1) w 1)))
  #:on-event (lambda (s e)
               (and (wheel-event? e) (positive? (data s 'spare 0))
                    (let ([steps (if (zero? (wheel-event-dx e)) (wheel-event-dy e) (wheel-event-dx e))])
                      (data! s 'offset (max 0 (min (data s 'spare) (+ (data s 'offset 0) (* wheel-step steps)))))
                      (invalidate! s '(measure paint))
                      #t)))
  #:role 'tab-list
  #:semantics (lambda (s) (semantics #:role 'tab-list #:name (word 'open-tabs) #:states '(horizontal))))

;; The button over the end of a crowded strip: as wide as the strip is high. Its menu has all the tabs, the selected one
;; checked. Choosing one shows its pane, which takes the focus, as a click on the tab does.
(define (more-width h) h)
(define (more-shown? d s) (let ([b (data s 'more)]) (and b (eq? (element-parent b) d))))
(define (more-for s)
  (or (data s 'more)
      (let ([b (menu-button (lambda () (map tab-item (element-children s)))
                            (lambda (open! open?)
                              ;; as controls/icon-button.rkt makes one
                              (define name (word 'all-tabs))
                              (button #:style 'icon-button #:min-width 0 #:name name #:tooltip name #:action open! #:focus-on-press? #f
                                      #:has-popup? #t #:expanded? open? (image 'chevron-down #:size #f #:look-from 'parent))))])
        (data! s 'more b)
        b)))
(define (tab-item t)
  (menu-item (string-replace (shown-title t) "&" "&&") (lambda () (when (dock-of t) (show-pane! t)))
             #:enabled? (element-enabled? t) #:check (if (tab-selected? t) 'on 'off)))
;; The tab's pane shows, and the focus goes into it once it is laid out.
(define (show-pane! t)
  (define d (dock-of t))
  (select! t)
  (when (tab-selected? t) (data! d 'enter (pane-of t)) (invalidate! d '(measure))))

;; ---- panes ------------------------------------------------------------------------------------------

;; Around a pane's element: clips it, names it by its tab, and remembers which of its elements had the
;; focus. The dock's 'here is the pane with the focus in it, so moving about inside one reports nothing.
(define (pane-layout p c)
  (define s (size (constraints-max-w c) (constraints-max-h c)))
  (for ([k (in-list (element-children p))])
    (layout-child! k (tight (size-w s) (size-h s))) (place-child! k 0 0))
  s)
(define (pane-event p e)
  (define d (dock-of p)) (define r (element-root-of p))
  (define f (and r (root-focused r)))       ; at a blur, already the element the focus goes to
  (case (and d (event-type e))
    [(focus)
     (data! p 'focused f)
     (unless (eq? (data d 'here) p)
       (data! d 'here p)
       (run-callback! d 'on-focus-pane (pane-id p)))]
    [(blur) (unless (and f (memq p (element-ancestors f))) (data! d 'here #f))])
  #f)
(define (pane-id p) (pane-of (data p 'tab)))
(define-element dock-pane
  #:properties (properties [clip-children? #t paint #:contract boolean?])
  #:layout pane-layout
  #:on-event pane-event
  #:role 'tab-panel
  #:semantics (lambda (p)
                (define t (data p 'tab))
                (semantics #:role 'tab-panel #:relations (if t (hasheq 'labelled-by (list t)) (hasheq)))))

;; What takes the focus in pane: what had it last, or the first thing that can.
(define (pane-focus-target p)
  (define inside (element-descendants p))
  (define last-one (data p 'focused))
  (if (and last-one (memq last-one inside) (element-focusable? last-one)) last-one (findf element-focusable? inside)))
(define (enter-pane! d pane)
  (define p (hash-ref (data d 'panes) pane #f))
  (define f (and p (element-parent p) (pane-focus-target p)))
  (and f (begin (focus! f) #t)))

;; For the application: into pane now, or, when the layout has just been given it, once it is laid out.
;; #f, and nothing happens, when the layout does not show the pane.
(define (dock-focus-pane! d pane)
  (define l (layout-of d))
  (define path (and (dock-selected? l pane) (dock-find l pane)))
  (define shown? (and path (or (eq? (car path) 'center) (dock-side-open? (dock-side-of l (car path))))))
  (when shown?
    (cond [(eq? l (data d 'drawn)) (enter-pane! d pane)]
          [else (data! d 'enter pane) (invalidate! d '(measure))]))
  (and shown? #t))

;; ---- dividers ---------------------------------------------------------------------------------------

(define (divider-size v) (divider-spot-size (property v 'spot)))
(define (set-divider! v size)
  (define d (dock-of v)) (define spot (property v 'spot))
  (define new (max (divider-spot-lo spot) (min (divider-spot-hi spot) (exact-round size))))
  (unless (= new (divider-spot-size spot))
    (define edit (divider-edit (layout-of d) spot new))
    (when edit (report! d edit))))
;; What the divider sizes is named by the tab that shows in it, the first where it is itself split.
(define (divider-labels v)
  (define d (dock-of v))
  (match-define (divider-spot path index _ _ _ _ _ _) (property v 'spot))
  (let loop ([n (and d (dock-node-at (layout-of d) (if index (append path (list index)) path)))])
    (cond [(not n) '()]
          [(dock-split? n) (loop (first (dock-split-children n)))]
          [else (define t (dock-tab-element d (dock-tabs-selected n)))
                (if t (list t) '())])))
(define (divider-event v e)
  (define spot (property v 'spot))
  (define across? (eq? (divider-spot-axis spot) 'horizontal))
  (define (at)
    (define-values (x y) (in-dock (dock-of v) v e))
    (if across? x y))
  (case (event-type e)
    [(pointer-down)
     (claim-press! v)
     (when (eq? (pointer-event-button e) 'left)
       (cond
         ;; the second press of a double click: both sides of the divider the same room, or a side panel the size it was first shown with (#514)
         [(= (pointer-event-clicks e) 2)
          (data! v 'drag #f) (data! (dock-of v) 'drag #f)
          (set-divider! v (if (divider-spot-index spot) (/ (+ (divider-spot-lo spot) (divider-spot-hi spot)) 2) (data v 'first-size (divider-size v))))]
         [else (data! v 'drag (cons (at) (divider-size v))) (data! (dock-of v) 'drag (gensym 'drag))]))
     #t]
    [(pointer-move)
     (define drag (data v 'drag))
     (when (and drag (has-state? v 'pressed))
       (set-divider! v (+ (cdr drag) (* (divider-spot-sign spot) (- (at) (car drag))))))
     #t]
    [(pointer-up) (data! v 'drag #f) (data! (dock-of v) 'drag #f) #t]
    [(key-down)
     (data! (dock-of v) 'drag #f)
     (define step (* (divider-spot-sign spot) (if (mod? e 'shift) 1 10)))
     (define-values (less more) (if across? (values 'left 'right) (values 'up 'down)))
     (define key (key-event-key e))
     (cond [(eq? key less) (set-divider! v (- (divider-size v) step)) #t]
           [(eq? key more) (set-divider! v (+ (divider-size v) step)) #t]
           [(eq? key 'home) (set-divider! v (divider-spot-lo spot)) #t]
           [(eq? key 'end) (set-divider! v (divider-spot-hi spot)) #t]
           [else #f])]
    [else #f]))
(define-element dock-divider
  #:properties (append look-properties (properties [spot #f paint accessibility #:contract (or/c #f divider-spot?)]))
  #:paint (lambda (v g w h)
            (draw-split-divider! g (rect 0 0 w h) (element-look v) #:focused? (focused? v) #:ring (ring-look v (element-look v))
                              #:horizontal? (eq? (divider-spot-axis (property v 'spot)) 'horizontal)))
  #:on-event divider-event
  #:cursor (lambda (v x y) (if (eq? (divider-spot-axis (property v 'spot)) 'horizontal) 'col-resize 'row-resize))
  #:focusable? #t
  #:role 'splitter
  #:semantics (lambda (v)
                (semantics #:role 'splitter #:value (divider-size v)
                           #:relations (hasheq 'labelled-by (divider-labels v))
                           #:states (list (divider-spot-axis (property v 'spot)))
                           #:actions (hasheq 'set-value (lambda (n) (when (real? n) (set-divider! v n)))))))

;; Where a dragged tab would go: the dock's last child, so it is drawn over the panes.
(define-element dock-hint
  #:properties look-properties
  #:exclude-children? #t
  #:hit (lambda (el x y) #f)
  #:paint (lambda (el g w h)
            (define look (element-look el))
            (define line (look-ref look 'border))
            (when line
              (if (<= w 2) (fill-rect! g line 0 0 w h) (stroke-rect! g line 2 1 1 (- w 2) (- h 2))))))

;; ---- the dock ---------------------------------------------------------------------------------------

;; The elements for the layout: a tab for each pane, a strip for each group, a divider for each bar, and
;; the panes that show. They are kept by pane id, by path and by place, and dropped with them.
(define (keep! table keys) (for ([k (in-list (hash-keys table))] #:unless (member k keys)) (hash-remove! table k)))

(define (tab-for d pane)
  (hash-ref! (data d 'tabs) pane
             (lambda ()
               (define t ((property d 'tab) pane))
               (unless (dock-tab? t) (element-error d (raise-result-error 'dock "a dock-tab from #:tab" t)))
               (data! t 'pane pane)
               t)))
(define (pane-for d pane)
  (hash-ref! (data d 'panes) pane
             (lambda ()
               (define given ((property d 'pane) pane))
               (define content (if (inputs? given) (inputs->element given) given))
               (unless (element? content) (element-error d (raise-result-error 'dock "an element or inputs from #:pane" content)))
               (define p (dock-pane content))
               (data! p 'tab (tab-for d pane))
               p)))
(define (strip-for d path) (hash-ref! (data d 'strips) path (lambda () (dock-strip))))
(define (divider-for d spot)
  (define v (hash-ref! (data d 'dividers) (cons (divider-spot-index spot) (divider-spot-path spot)) (lambda () (dock-divider))))
  (set-property! v 'spot spot)
  (unless (data v 'first-size) (data! v 'first-size (divider-size v)))
  v)

;; The strip's height, in the theme's metrics: a control and the room around a tab's ground.
(define (strip-height d) (+ (look-ref (element-look d) 'control-height) (theme-metric (element-theme d) 'dock-strip-pad)))

(define (dock-layout! d c)
  (define w (if (infinite? (constraints-max-w c)) 600 (constraints-max-w c)))
  (define h (if (infinite? (constraints-max-h c)) 400 (constraints-max-h c)))
  (for ([k (in-list '(tabs panes strips dividers))]) (unless (data d k) (data! d k (make-hash))))
  (define l (layout-of d))
  (define spots (dock-arrange l w h #:strip (strip-height d) #:divider (add1 (* 2 (theme-metric (element-theme d) 'divider-reach))) #:direction (property d 'direction)))
  (define groups (filter group-spot? spots))
  (define hint (or (data d 'hint) (let ([el (dock-hint)]) (data! d 'hint el) el)))
  (define was (focus-place d))
  (define changed? (not (eq? l (data d 'drawn))))
  ;; each child with its rectangle, in reading order: strip, pane, divider, ..., the hint on top
  (define placed
    (append
     (append*
      (for/list ([s (in-list spots)])
        (match s
          [(? divider-spot?) (list (cons (divider-for d s) (divider-spot-rect s)))]
          [(group-spot path strip body)
           (match (dock-node-at l path)
             [(app dock-tabs-panes '()) '()]
             [g (define el (strip-for d path))
                (define tabs (for/list ([p (in-list (dock-tabs-panes g))]) (tab-for d p)))
                (for ([t (in-list tabs)])      ; one that comes from another strip leaves it
                  (define from (element-parent t))
                  (when (and from (not (eq? from el))) (remove-child! from t)))
                (set-children! el tabs)
                ;; which tab is selected is read from the layout: a new one is laid out and drawn again
                (when changed?
                  (invalidate! el '(measure paint))
                  (for ([t (in-list (element-children el))]) (invalidate! t '(paint accessibility))))
                (list (cons el strip) (cons (pane-for d (dock-tabs-selected g)) body))])])))
     (list (cons hint (let ([t (data d 'target)]) (if t (drop-target-hint t) (rect 0 0 0 0)))))))
  (keep! (data d 'tabs) (dock-panes l))
  (keep! (data d 'panes) (dock-panes l))
  (keep! (data d 'strips) (map group-spot-path groups))
  (keep! (data d 'dividers)
         (for/list ([s (in-list spots)] #:when (divider-spot? s)) (cons (divider-spot-index s) (divider-spot-path s))))
  (define (lay-out! p)
    (define r (cdr p))
    (layout-child! (car p) (tight (rect-w r) (rect-h r)))
    (place-child! (car p) (rect-x r) (rect-y r)))
  ;; a crowded strip's button is the strip's next sibling, so over it. Whether a strip is crowded is known once it is laid
  ;; out, so the buttons there were stay among the children until then: one that is kept keeps its focus
  (define (children-with has-button?)
    (append* (for/list ([p (in-list placed)])
               (define el (car p))
               (if (and (dock-strip? el) (has-button? el)) (list el (more-for el)) (list el)))))
  (define had (filter (lambda (el) (and (dock-strip? el) (more-shown? d el))) (map car placed)))
  (set-children! d (children-with (lambda (s) (memq s had))))
  (for-each lay-out! placed)
  (define crowded (filter (lambda (el) (and (dock-strip? el) (data el 'crowded?))) (map car placed)))
  (unless (equal? had crowded) (set-children! d (children-with (lambda (s) (memq s crowded)))))
  (for ([p (in-list placed)] #:when (memq (car p) crowded))
    (define r (cdr p)) (define side (min (more-width (rect-h r)) (rect-w r))) (define high (max 0 (- (rect-h r) 4)))
    (lay-out! (cons (more-for (car p)) (rect (if (rtl? d) (rect-x r) (- (rect-right r) side)) (+ (rect-y r) 2) side high))))
  (data! d 'spots spots)
  (let ([p (data d 'here)]) (when (and p (not (element-parent p))) (data! d 'here #f)))
  (define before (data d 'drawn))
  (data! d 'drawn l)
  ;; the focus moves once layout is done: the application hears of it, and may change the layout then
  (when (or was (data d 'enter)) (element-after-layout! d (lambda () (settle-focus! d was before l))))
  (size w h))

;; Where the focus is in the dock before its children change: 'pane or 'tab, whose, and the element
;; that has it; or #f.
(define (focus-place d)
  (define r (element-root-of d))
  (define f (and r (root-focused r)))
  (define up (if f (cons f (element-ancestors f)) '()))
  (define kind (cond [(findf dock-pane? up) 'pane] [(findf dock-tab? up) 'tab] [else #f]))
  (define part (and kind (findf (if (eq? kind 'pane) dock-pane? dock-tab?) up)))
  (and part (eq? (dock-of part) d)
       (list kind (if (eq? kind 'pane) (pane-id part) (pane-of part)) f)))

;; After the change: a click's pane takes the focus; else, when what had the focus is gone from view, the
;; pane or tab that took its place does. before: the layout drawn last time; l: the one drawn now.
(define (settle-focus! d was before l)
  (define enter (data d 'enter))
  (data! d 'enter #f)
  (cond
    [(and enter (dock-selected? l enter)) (enter-pane! d enter)]
    [was
     (match-define (list kind pane f) was)
     (unless (or (eq? before l) (and (memq d (element-ancestors f)) (element-focusable? f)))
       (define path (or (dock-find l pane) (and before (dock-find before pane)) '(center)))
       (define (shown-at path) (let ([n (dock-node-at l path)]) (and (dock-tabs? n) (dock-tabs-selected n))))
       (define next (or (shown-at path) (shown-at (dock-first-group l 'center))))
       (define r (element-root-of d))
       (cond [(not next) (when r (root-focus! r #f))]
             [(and (eq? kind 'pane) (enter-pane! d next)) (void)]
             [(tab-selected? (tab-for d next)) (focus! (tab-for d next))]))]))

(define-element dock
  #:properties (append look-properties
                       (properties [layout (dock-layout (dock-tabs '())) measure accessibility #:contract dock-layout?]
                                   [pane (lambda (id) (placed (raise-arguments-error 'dock "needs #:pane, what makes a pane's element")))
                                         #:required #:contract (takes/c (-> any/c (or/c element? inputs?)))]
                                   [tab (lambda (id) (dock-tab (format "~a" id))) #:contract (takes/c (-> any/c dock-tab?))]
                                   [on-edit #f #:contract (or/c #f (takes/c (-> dock-edit? any)))]
                                   [on-focus-pane #f #:contract (or/c #f (takes/c (-> any/c any)))]))
  #:intrinsic (lambda (d) (size 600 400))
  #:layout dock-layout!
  #:drop dock-target
  #:hit (lambda (d x y) #f)
  #:role 'group)

;; For tests and tools: what a pane shows, once made; its tab; the dividers and the crowded strips' buttons, in reading order.
(define (dock-pane-element d pane)
  (define p (hash-ref (data d 'panes (hash)) pane #f))
  (and p (car (element-children p))))
(define (dock-tab-element d pane) (hash-ref (data d 'tabs (hash)) pane #f))
(define (dock-dividers d) (filter dock-divider? (element-children d)))
(define (dock-more-buttons d)
  (for/list ([s (in-list (element-children d))] #:when (and (dock-strip? s) (more-shown? d s))) (data s 'more)))
