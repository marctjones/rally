#lang racket/base
;; tab-strip (layer 4; primitive; docs/DESIGN.md §11, rally #1016): a strip of tabs, of which one is chosen. It shows no page:
;; `tabs` (controls/tabs.rkt) is a strip over its pages, and a program that has its pages elsewhere uses the strip alone.
;;
;;   (tab-strip #:tabs files #:value current #:on-change (lambda (id) (signal-set! current id))      files: a signal of tab-items
;;              #:on-close (lambda (id) (close-file! id)) #:on-reorder (lambda (ids) (put-in-order! ids))
;;              #:trailing (icon-button 'add #:name "New" #:action new-file!))
;;   (tab-item id title #:icon name #:edited? #f #:closable? #t #:tooltip s #:context-menu m)     edited?: there is something to
;;       save, which a dot after the title shows. closable?: whether it can be closed where the strip has an #:on-close
;;
;; The strip reports and stores no tabs: who closes or moves one changes the list it was given. The chosen tab is as every
;; control's value: given a signal, the strip shows that; given a plain id, or none, it keeps its own. An id that is no tab's
;; is none chosen.
;;
;; Tabs give way to each other, the longest title first, down to narrowest. Those that have no room then are in a menu behind a
;; button at the end (#:overflow 'menu), the chosen one always among those that show; or the strip scrolls ('scroll). #:placement
;; is where the strip stands beside what it is for: 'top 'bottom, or 'start 'end, where the tabs are one above the other.
;;
;; The pointer: a press chooses; the × or the middle button closes; a drag along the strip moves the tab, and #:on-drag-out
;; gives the drag that a tab can leave the strip as. The keyboard: the chosen tab is one stop in the Tab order; the arrows, Home and
;; End choose, with Control and Shift an arrow moves the tab, Delete and Mod+W close it.
;;
;; Every tab is an element of its own, kept by its id, so it has a tooltip, a context menu and the focus as any other has. The
;; strip has the tabs that show as its children; the menu's have none.
(require "../base/contract.rkt" racket/list racket/math racket/string "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" "../tree/semantics.rkt"
         (only-in "../tree/action.rkt" perform) "../mechanisms/layout.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt" "../runtime/behavior.rkt" "../runtime/moving.rkt"
         (only-in "../tree/drag.rkt" drag? drag drag-data drag-dragged drag-actions drag-preview drag-on-end drag-within-window? drop-event-data drop-event-x
                  drop-event-y drop-event-actions drop-target)
         "../drawing/icon.rkt" (only-in "../drawing/look.rkt" text-size) "../paint-kit/base.rkt" (only-in "../drawing/theme.rkt" theme-axis theme-metric)
         (only-in "../tree/keys.rkt" key-lookup) (only-in "../mechanisms/menu-item.rkt" menu-item) "menu-button.rkt" (only-in "button.rkt" button)
         (only-in "image.rkt" image) (only-in "../base/words.rkt" word) (only-in "../mechanisms/accessibility.rkt" vnode))
(define menu/c (or/c #f list? (procedure-arity-includes/c 0) (procedure-arity-includes/c 1)))
(define placement/c (or/c 'top 'bottom 'start 'end))
(provide tab-strip tab-strip-type tab-strip-style-names strip-tab-style-names menu/c placement/c
         (contract-out
          [tab-item (->* (any/c string?)
                         (#:icon (or/c #f icon-name?) #:edited? any/c #:closable? any/c #:tooltip (or/c #f string?) #:context-menu menu/c)
                         item?)]
          [tab-item? (-> any/c boolean?)]
          [rename item-id tab-item-id (-> item? any/c)]
          [rename item-title tab-item-title (-> item? string?)]
          [rename item-icon tab-item-icon (-> item? (or/c #f icon-name?))]
          [rename item-edited? tab-item-edited? (-> item? boolean?)]
          [rename item-closable? tab-item-closable? (-> item? boolean?)]
          [tab-strip? (-> any/c boolean?)]
          [tab-strip-value (-> tab-strip? any/c)]
          [tab-strip-tab (->* (tab-strip?) (any/c) (or/c #f element?))]
          [tab-strip-more-button (-> tab-strip? (or/c #f element?))]
          [tab-strip-panel! (-> tab-strip? element? void?)]
          [tab-strip-step! (-> tab-strip? exact-integer? any)]
          [tab-strip-close! (-> tab-strip? any)]
          [draw-tab-mark! (-> gfx? element? (or/c 'top 'bottom 'left 'right) real? real? real? real? any)]))

(struct item (id title icon edited? closable? tooltip context-menu) #:transparent #:reflection-name 'tab-item)
(define (tab-item id title #:icon [icon #f] #:edited? [edited? #f] #:closable? [closable? #t] #:tooltip [tooltip #f] #:context-menu [context-menu #f])
  (item id title icon (and edited? #t) (and closable? #t) tooltip context-menu))

(define (tab-item? v) (item? v))

(define (data el k [default #f]) (hash-ref (element-data el) k default))
(define (data! el k v) (hash-set! (element-data el) k v))

;; ---- the strip and what is in it ----------------------------------------------------------------------

(define (items-of s) (property s 'tabs))
(define (ids-of s) (map item-id (items-of s)))
(define (tab-strip-value s) (property s 'value))
(define (index-in s id) (index-where (items-of s) (lambda (i) (equal? (item-id i) id))))
(define (upright? s) (and (memq (property s 'placement) '(start end)) #t))
(define (rtl? el) (eq? (property el 'direction) 'rtl))
(define (backwards? s) (and (rtl? s) (not (upright? s))))      ; whether the tabs go from right to left
;; The element of the tab with this id, the chosen one's without an id; #f while it is not among those that show.
(define (tab-strip-tab s [id (tab-strip-value s)])
  (define t (hash-ref (data s 'elements (hash)) id #f))
  (and t (element-parent t) t))
(define (tab-strip-more-button s) (let ([b (data s 'more)]) (and b (element-parent b) b)))
;; For what the strip is part of: the element that shows the chosen tab's page, which assistive technology is led to.
(define (tab-strip-panel! s el) (data! s 'panel el) (void))

(define (focus! el) (let ([r (element-root-of el)]) (when r (root-focus! r el))))
(define (choose! s id)
  (unless (equal? id (tab-strip-value s))
    (set-uncontrolled! s 'value id)
    (run-callback! s 'on-change id)))
;; Chooses a tab and gives it the focus, unless the program kept the one it had. One that did not show has to be laid out first.
(define (go! s id)
  (choose! s id)
  (when (equal? id (tab-strip-value s))
    (cond [(tab-strip-tab s id) => focus!]
          [else (data! s 'enter #t) (invalidate! s '(measure))])))
;; From anywhere in what the strip is for: the next tab, or the one before, going round. The focus stays where it is.
(define (tab-strip-step! s by)
  (define ids (ids-of s))
  (define to (roving-step (length ids) (index-in s (tab-strip-value s)) by #:wrap? #t))
  (when to (choose! s (list-ref ids to))))
(define (can-close? s i) (and i (item-closable? i) (property s 'on-close) #t))
(define (close! s i) (when (can-close? s i) (run-callback! s 'on-close (item-id i))))
(define (tab-strip-close! s) (close! s (let ([i (index-in s (tab-strip-value s))]) (and i (list-ref (items-of s) i)))))
;; The tab with this id goes to the place `to` among the others.
(define (move! s id to)
  (define ids (ids-of s))
  (define-values (before after) (split-at (remove id ids) to))
  (define moved (append before (cons id after)))
  (unless (equal? moved ids) (run-callback! s 'on-reorder moved)))

;; ---- a tab ------------------------------------------------------------------------------------------------

;; How the theme marks the chosen tab: a line at the side of its page ('underline), or a ground of its own ('pill).
(define (indicator el) (theme-axis (element-theme el) 'tab-indicator))

(define gap 6)
(define pad 12)
(define close-size 16)

(define (strip-of t) (element-parent t))
(define (item-of t) (property t 'item))
(define (chosen? t) (let ([s (strip-of t)]) (and s (equal? (item-id (item-of t)) (tab-strip-value s)))))
(define (closable-now? t) (let ([s (strip-of t)]) (and s (can-close? s (item-of t)))))
(define (icon-size-of el) (theme-metric (element-theme el) 'icon-size))
(define (close-reach el) (max close-size (theme-metric (element-theme el) 'touch-size)))
;; A tab's look with a part's rules over it: what the part does not set, its font say, is the tab's.
(define (part-look t part) (if part (look-over (element-look t) (element-look t part)) (element-look t)))
(define (shown-title i) (if (item-edited? i) (string-append (item-title i) " \u2022") (item-title i)))

;; How long t is with its whole title. Measured in the chosen one's font, the wider, so choosing a tab moves no other.
(define (natural-width s t)
  (define i (item-of t))
  (define-values (w h) (text-size (shown-title i) (look-ref (part-look t 'selected) 'font)))
  (+ (* 2 pad) (exact-ceiling w) (if (item-icon i) (+ (icon-size-of t) gap) 0) (if (can-close? s i) (+ (close-reach t) gap) 0)))

;; The × in the tab's coordinates, side wide, and where a press is on it, which is larger for a finger.
(define (square-at-end t side)
  (define b (element-bounds t))
  (define in (+ gap (/ (- (close-reach t) side) 2)))
  (rect (if (rtl? t) in (- (rect-w b) in side)) (floor (/ (- (rect-h b) side) 2)) side side))
(define (close-rect t) (square-at-end t (close-reach t)))
(define (over-close? t x y) (and (closable-now? t) (rect-contains? (close-rect t) x y)))

(define (tab-paint t g w h)
  (define i (item-of t)) (define s (strip-of t))
  (define on? (property t 'chosen?)) (define hover? (has-state? t 'hover))
  (define look (part-look t (cond [on? 'selected] [hover? 'hover] [else #f])))
  (define radius (look-ref look 'radius 0))
  (define ink (look-ref look 'foreground))
  ;; one mark for the chosen tab: its ground, or the line that the strip draws. A drawer that a theme gives the ground is asked all the same
  (when (or (not on?) (eq? (indicator t) 'pill) (look-ref look 'draw)) (draw-look! g 1 3 (- w 2) (- h 6) look))
  (define icon-size (icon-size-of t))
  (define before (+ pad (if (item-icon i) (+ icon-size gap) 0)))
  (define after (if (closable-now? t) (+ gap (close-reach t) gap) pad))
  (when (item-icon i)
    (draw-icon! g (item-icon i) (if (rtl? t) (- w pad icon-size) pad) (floor (/ (- h icon-size) 2)) icon-size ink #:direction (property t 'direction)))
  (draw-text-in! g (shown-title i) (if (rtl? t) after before) 0 (max 0 (- w before after)) h look)
  (when (and (closable-now? t) (or on? hover?))
    (define c (square-at-end t close-size))
    (when (data t 'over-close?)
      (draw-look! g (rect-x c) (rect-y c) (rect-w c) (rect-h c) (element-look t 'close-hover) (fill-ground radius)))
    (draw-icon! g 'dismiss (+ (rect-x c) 2) (+ (rect-y c) 2) (- close-size 4) ink))
  (when (focused? t) (draw-ring! g t 4 4 (- w 8) (- h 8) look)))

(define (tab-key t e)
  (define s (strip-of t)) (define i (item-of t)) (define ids (ids-of s)) (define at (index-in s (item-id i)))
  (define pressed (key-event-key e))
  (define key (if (backwards? s) (case pressed [(left) 'right] [(right) 'left] [else pressed]) pressed))
  (define mods (event-mods e))
  (define moving? (and (property s 'on-reorder) (memq 'control mods) (memq 'shift mods) (= (length mods) 2)))
  (define-values (less more) (if (upright? s) (values 'up 'down) (values 'left 'right)))
  (define (move-by! d) (when (< -1 (+ at d) (length ids)) (move! s (item-id i) (+ at d))) #t)
  (cond
    [(and moving? (eq? key less)) (move-by! -1)]
    [(and moving? (eq? key more)) (move-by! 1)]
    [(and (can-close? s i) (key-lookup close-keys pressed mods)) (close! s i) #t]
    [(pair? mods) #f]
    [else (roving-behavior t e #:count (length ids) #:current at #:axis (if (upright? s) 'vertical 'horizontal) #:wrap? #t
                           #:select! (lambda (to) (go! s (list-ref ids to))))]))
(define close-keys (hash '(meta #\w) #t 'delete #t))

(define (tab-event t e)
  (define s (strip-of t))
  (define (over?) (over-close? t (event-x e) (event-y e)))
  (case (and s (event-type e))
    [(pointer-down)
     (case (pointer-event-button e)
       [(middle) (data! t 'middle? #t)]
       [(left) (data! t 'closing? (over?))
               (unless (over?) (go! s (item-id (item-of t))))])
     #t]
    [(pointer-move pointer-leave)
     (define on-close? (and (has-state? t 'hover) (over?)))
     (unless (eq? on-close? (data t 'over-close?)) (data! t 'over-close? on-close?) (invalidate! t '(paint)))
     #t]
    [(pointer-up)
     (define close? (if (eq? (pointer-event-button e) 'middle) (data t 'middle?) (and (data t 'closing?) (over?))))
     (data! t 'closing? #f) (data! t 'middle? #f)
     (when close? (close! s (item-of t)))
     #t]
    [(key-down) (tab-key t e)]
    [else #f]))

(define-element strip-tab
  #:style-names (#:parts (hover selected close-hover))
  #:properties (append look-properties
                       (properties [item (item #f "" #f #f #f #f #f) paint accessibility #:undescribed #:contract item?]
                                   [chosen? #f paint accessibility #:undescribed #:contract boolean?]))
  #:paint tab-paint
  #:on-event tab-event
  #:drag (lambda (t x y) (and (not (over-close? t x y)) (tab-drag (strip-of t) t)))
  ;; one stop in the Tab order; the first tab while none is chosen
  #:focusable? (lambda (t) (or (chosen? t)
                               (let ([s (strip-of t)]) (and s (not (index-in s (tab-strip-value s))) (eq? t (car (element-children s)))))))
  #:role 'tab
  #:semantics (lambda (t)
                (define i (item-of t)) (define s (strip-of t))
                (define (select arg) (choose! s (item-id i)))
                (define actions (hasheq 'press select 'select select))
                (define panel (and s (chosen? t) (data s 'panel)))
                (semantics #:role 'tab #:name (item-title i) #:text (item-title i)
                           #:states (if (chosen? t) '(selected) '())
                           #:relations (if panel (hasheq 'controls (list panel)) (hasheq))
                           #:actions (if (closable-now? t) (hash-set actions 'close (lambda (arg) (close! s i))) actions)
                           #:extras (append (if (item-edited? i) (list (cons 'description (word 'unsaved))) '())
                                            (if s `((position . ,(add1 (index-in s (item-id i)))) (set-size . ,(length (items-of s)))) '()))))
  #:rows (lambda (t)
           (if (closable-now? t)
               (list (vnode '(close) 'button (word 'close-tab) #:bounds (close-rect t)
                            #:actions (hasheq 'press (lambda (arg) (close! (strip-of t) (item-of t))))))
               '())))

;; ---- dragging a tab ---------------------------------------------------------------------------------------

;; A tab's drag is the program's, #:on-drag-out's, or one that only its own strip takes. The strip knows its own by the data
;; dragged. A tab that was only moved along the strip has gone nowhere, so then a program's drag hears that nothing took it.
(struct carried (strip id))
(define (tab-drag s t)
  (define id (item-id (item-of t)))
  (define out? (property s 'on-drag-out))
  (define given (and out? (perform #:default #f #:element s #:name 'on-drag-out out? id)))
  (define d
    (cond
      [(drag? given)
       (drag (drag-dragged given) #:actions (drag-actions given) #:preview (drag-preview given) #:within-window? (drag-within-window? given)
             #:on-end (lambda (action) ((drag-on-end given) (and (not (data s 'dropped-here?)) action))))]
      [(property s 'on-reorder) (drag (drag-data #:value (carried s id)) #:actions '(move) #:within-window? #t)]
      [else #f]))
  (data! s 'dropped-here? #f)
  (data! s 'dragged (and d (cons id (drag-dragged d))))
  d)
(define (strip-target s)
  (and (property s 'on-reorder)
       (let ()
         (define (id-of e) (let ([d (data s 'dragged)]) (and d (eq? (cdr d) (drop-event-data e)) d)))
         (define (aim! at) (unless (equal? at (data s 'aim)) (data! s 'aim at) (invalidate! s '(paint))))
         (drop-target #:over (lambda (e)
                               (define mine (id-of e))
                               (aim! (and mine (place-at s (car mine) (drop-event-x e) (drop-event-y e))))
                               (and mine (car (drop-event-actions e))))
                      #:on-leave (lambda () (aim! #f))
                      #:on-drop (lambda (e action)
                                  (define mine (id-of e))
                                  (when mine
                                    (data! s 'dropped-here? #t)
                                    (move! s (car mine) (car (place-at s (car mine) (drop-event-x e) (drop-event-y e))))))))))
;; Where a drop of the tab id at (x, y) puts it: (cons index at), its index among the others, and where along the strip that is marked.
(define (place-at s id x y)
  (define-values (from to) (if (upright? s) (values rect-y rect-bottom) (if (backwards? s) (values rect-right rect-x) (values rect-x rect-right))))
  (define at (if (upright? s) y x))
  (define others (for/list ([t (in-list (shown-tabs s))] #:unless (equal? (item-id (item-of t)) id)) t))
  (define (past? t) (let ([middle (let ([b (element-bounds t)]) (/ (+ (from b) (to b)) 2))]) (if (backwards? s) (< at middle) (> at middle))))
  (define before (takef others past?))
  (define all (remove id (ids-of s)))
  (define (index-of-tab t) (index-of all (item-id (item-of t))))
  (cond [(pair? before) (let ([t (last before)]) (cons (add1 (index-of-tab t)) (to (element-bounds t))))]
        [(pair? others) (cons (index-of-tab (car others)) (from (element-bounds (car others))))]
        [else (cons (length (takef (ids-of s) (lambda (i) (not (equal? i id))))) (if (backwards? s) (rect-w (element-bounds s)) 0))]))

;; ---- the layout -------------------------------------------------------------------------------------------

(define (shown-tabs s) (filter strip-tab? (element-children s)))
(define (thickness s) (+ (look-ref (element-look s) 'control-height) (theme-metric (element-theme s) 'dock-strip-pad)))
(define narrowest 96)              ; how short a tab gets before some go into the menu
(define narrowest-scrolled 48)

;; Every tab's element, made once for its id and brought up to date, in the list's order.
(define (elements-for! s)
  (define was (data s 'elements (hash)))
  (define items (items-of s))
  (define now
    (for/fold ([now (hash)]) ([i (in-list items)])
      (define id (item-id i))
      (when (hash-has-key? now id) (element-error s (raise-arguments-error 'tab-strip "two tabs have one id" "id" id)))
      (define t (hash-ref was id (lambda () (strip-tab))))
      (unless (equal? i (property t 'item))
        (set-property! t 'item i)
        (set-property! t 'tooltip (item-tooltip i))
        (set-property! t 'context-menu (item-context-menu i)))
      (set-property! t 'chosen? (equal? id (tab-strip-value s)))
      (hash-set now id t)))
  (data! s 'elements now)
  (for/list ([i (in-list items)]) (hash-ref now (item-id i))))

;; Lengths that fill `room` at the most: the longest give way first, all to one length, and none below least.
(define (give-way lengths room least)
  (define cap
    (let loop ([ls (sort lengths <)] [left room])
      (cond [(null? ls) +inf.0]
            [(<= (* (car ls) (length ls)) left) (loop (cdr ls) (- left (car ls)))]
            [else (max least (floor (/ left (length ls))))])))
  (if (infinite? cap) lengths (for/list ([l (in-list lengths)]) (min l cap))))
(define (sum ls) (apply + ls))

;; Which tabs show where not all can, as (values from to): from `first`, as near to where it was as the chosen one allows, so that
;; choosing one that shows moves nothing.
(define (window-of least room first chosen)
  (define n (length least))
  (define v (list->vector least))
  (define (between a b) (for/sum ([i (in-range a b)]) (vector-ref v i)))
  (define from
    (let* ([from (min first (max 0 (sub1 n)))] [from (if (and chosen (< chosen from)) chosen from)])
      (let loop ([from from]) (if (and chosen (< from chosen) (> (between from (add1 chosen)) room)) (loop (add1 from)) from))))
  (define to (let loop ([to (min n (add1 from))]) (if (and (< to n) (<= (between from (add1 to)) room)) (loop (add1 to)) to)))
  (values (let loop ([from from]) (if (and (= to n) (> from 0) (<= (between (sub1 from) to) room)) (loop (sub1 from)) from)) to))

(define (strip-layout s c)
  (define up? (upright? s)) (define th (thickness s))
  (define tabs (elements-for! s))
  (define trailing (property s 'trailing))
  (define tail (if trailing (let ([z (intrinsic-size trailing)]) (if up? (size-h z) (size-w z))) 0))
  (define widths (map (lambda (t) (natural-width s t)) tabs))
  (define natural (if up? (map (lambda (t) th) tabs) widths))
  (define-values (least-length most) (if up? (values (constraints-min-h c) (constraints-max-h c)) (values (constraints-min-w c) (constraints-max-w c))))
  (define len (max least-length (min most (+ (sum natural) tail))))
  (define across (if up?
                     (max (constraints-min-w c) (min (constraints-max-w c) (apply max th widths)))
                     (max (constraints-min-h c) (min (constraints-max-h c) th))))
  (define room (max 0 (- len tail)))
  (define scrolls? (eq? (property s 'overflow) 'scroll))
  (define least (let ([m (if scrolls? narrowest-scrolled narrowest)]) (if up? natural (map (lambda (n) (min n m)) natural))))
  (define crowded? (> (sum least) room))
  (define chosen (index-in s (tab-strip-value s)))
  (define tabs-room (if (and crowded? (not scrolls?)) (max 0 (- room th)) room))
  (define-values (from to) (if (and crowded? (not scrolls?)) (window-of least tabs-room (data s 'from 0) chosen) (values 0 (length tabs))))
  (define (shown-of ls) (take (drop ls from) (- to from)))
  (define lengths
    (let ([given (if up? (shown-of natural) (give-way (shown-of natural) tabs-room (if scrolls? narrowest-scrolled narrowest)))])
      ;; a single tab that is wider than the strip is as wide as there is room
      (if (and crowded? (not scrolls?)) (map (lambda (l) (min l tabs-room)) given) given)))
  (define more (and crowded? (not scrolls?) (more-for s)))
  (define showing (shown-of tabs))
  (define left-out (focus-left-out s showing))
  (set-children! s (append showing (if more (list more) '()) (if trailing (list trailing) '())))
  (data! s 'from from)
  ;; scrolling
  (define spare (if scrolls? (max 0 (- (sum lengths) room)) 0))
  (define now (list (tab-strip-value s) lengths room))
  (define offset
    (exact-round
     (max 0 (min spare
                 (cond [(or (not scrolls?) (not chosen) (equal? now (data s 'shown))) (data s 'offset 0)]
                       [else (define start (sum (take lengths chosen)))      ; a new choice or size: the chosen tab comes into view
                             (max (- (+ start (list-ref lengths chosen)) room) (min start (data s 'offset 0)))])))))
  (data! s 'shown now) (data! s 'offset offset) (data! s 'spare spare)
  (define back? (backwards? s))
  (define-values (w h) (if up? (values across len) (values len across)))
  (set-element-clip-rect! s (and (positive? spare) (if up? (rect 0 0 w room) (rect (if back? (- w room) 0) 0 room h))))
  (define (put! el at l)
    (layout-child! el (if up? (tight across l) (tight l across)))
    (cond [up? (place-child! el 0 at)]
          [back? (place-child! el (- w at l) 0)]
          [else (place-child! el at 0)]))
  (define end (for/fold ([at (- offset)]) ([t (in-list showing)] [l (in-list lengths)]) (put! t at l) (+ at l)))
  (define after (min room end))
  (when more (put! more after th))
  (when trailing
    (define z (intrinsic-size trailing))
    (define at (if more (+ after th) after))
    (layout-child! trailing (tight (min (size-w z) w) (min (size-h z) h)))
    (define-values (tw t-h) (values (min (size-w z) w) (min (size-h z) h)))
    (cond [up? (place-child! trailing (floor (/ (- w tw) 2)) at)]
          [else (place-child! trailing (if back? (- w at tw) at) (floor (/ (- h t-h) 2)))]))
  (when (or left-out (data s 'enter))
    (element-after-layout! s (lambda ()
                               (data! s 'enter #f)
                               (define t (or (tab-strip-tab s) (findf element-focusable? (shown-tabs s))))
                               (when t (focus! t)))))
  (size w h))
;; Whether a tab has the focus that will not show, or is chosen no more: the chosen one is to take it.
(define (focus-left-out s showing)
  (define r (element-root-of s)) (define f (and r (root-focused r)))
  (and f (strip-tab? f) (eq? (element-parent f) s) (or (not (memq f showing)) (not (property f 'chosen?)))))

(define (strip-intrinsic s)
  (define tabs (elements-for! s))
  (define widths (map (lambda (t) (natural-width s t)) tabs))
  (define trailing (property s 'trailing))
  (define z (if trailing (intrinsic-size trailing) (size 0 0)))
  (define th (thickness s))
  (if (upright? s)
      (size (apply max th (size-w z) widths) (+ (* th (length tabs)) (size-h z)))
      (size (+ (sum widths) (size-w z)) (max th (size-h z)))))

;; The button after the tabs that show, as long as the strip is thick: a menu of those that do not.
(define (more-for s)
  (or (data s 'more)
      (let ([b (menu-button (lambda ()
                              (define showing (map (lambda (t) (item-id (item-of t))) (shown-tabs s)))
                              (for/list ([i (in-list (items-of s))] #:unless (member (item-id i) showing))
                                (menu-item (string-replace (shown-title i) "&" "&&") (lambda () (go! s (item-id i))))))
                            (lambda (open! open?)
                              (define name (word 'more-tabs))
                              (button #:style 'icon-button #:min-width 0 #:name name #:tooltip name #:action open! #:focus-on-press? #f
                                      #:has-popup? #t #:expanded? open? (image 'chevron-down #:size #f #:look-from 'parent))))])
        (data! s 'more b)
        b)))

;; ---- what the strip draws -----------------------------------------------------------------------------------

;; The line that marks the chosen one of tabs, in the look of el's part 'indicator: along the edge of (x y w h) that is next to the page.
(define line-width 3)
(define (draw-tab-mark! g el side x y w h)
  (define look (element-look el 'indicator))
  (define (bar! x y w h) (draw-look! g x y (max 0 w) (max 0 h) look (fill-ground 1.5)))
  (case side
    [(bottom) (bar! (+ x pad) (- (+ y h) line-width) (- w (* 2 pad)) line-width)]
    [(top) (bar! (+ x pad) y (- w (* 2 pad)) line-width)]
    [(left) (bar! x (+ y (floor (/ h 4))) line-width (- h (* 2 (floor (/ h 4)))))]
    [(right) (bar! (- (+ x w) line-width) (+ y (floor (/ h 4))) line-width (- h (* 2 (floor (/ h 4)))))]))
(define (page-side s)
  (case (property s 'placement)
    [(top) 'bottom] [(bottom) 'top] [(start) (if (rtl? s) 'left 'right)] [(end) (if (rtl? s) 'right 'left)]))

;; Where the mark is, as an index, or between two on its way from the tab that was chosen before. It moves when another tab is
;; chosen, not when tabs come and go beside the same one.
(define (mark-place s)
  (define id (tab-strip-value s)) (define at (index-in s id)) (define was (data s 'marked))
  (data! s 'marked (and at (cons id at)))
  (cond [(not at) #f]
        [else (unless (and was (or (= (cdr was) at) (not (equal? (car was) id)))) (motion-value! s 'place at))
              (motion-value s 'place at #:part 'indicator)]))
(define (strip-paint-over s g w h)
  (define place (and (eq? (indicator s) 'underline) (mark-place s)))
  (when place
    (define i (exact-floor place)) (define part (- place i))
    (define (bounds-at i)
      (define ids (ids-of s))
      (define t (and (< -1 i (length ids)) (tab-strip-tab s (list-ref ids i))))
      (and t (element-bounds t)))
    ;; on its way from a tab that shows no more, it is at the chosen one
    (define a (or (bounds-at i) (bounds-at (add1 i)) (bounds-at (index-in s (tab-strip-value s)))))
    (define b (or (and (positive? part) (bounds-at (add1 i))) a))
    (define (mix f) (+ (f a) (* part (- (f b) (f a)))))
    (when a (draw-tab-mark! g s (page-side s) (mix rect-x) (mix rect-y) (mix rect-w) (mix rect-h))))
  (define aim (data s 'aim))
  (when aim
    (define at (max 0 (min (- (if (upright? s) h w) 2) (- (cdr aim) 1))))
    (define mark (look-ref (element-look s 'indicator) 'background (look-ref (element-look s) 'foreground)))
    (when mark (if (upright? s) (fill-rect! g mark 0 at w 2) (fill-rect! g mark at 0 2 h)))))
(define (strip-paint s g w h)
  (define look (element-look s))
  (define ground (look-ref look 'background)) (define line (look-ref look 'border))
  (when ground (fill-rect! g ground 0 0 w h))
  (when line
    (case (page-side s)
      [(bottom) (fill-rect! g line 0 (- h 1) w 1)] [(top) (fill-rect! g line 0 0 w 1)]
      [(left) (fill-rect! g line 0 0 1 h)] [(right) (fill-rect! g line (- w 1) 0 1 h)])))

(define-element tab-strip
  #:style-names (#:parts (indicator))
  #:properties (append look-properties
                       (properties [tabs '() measure paint accessibility #:undescribed #:contract (listof item?)]
                                   [value #f measure paint accessibility]
                                   [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))]
                                   [on-close #f measure accessibility #:contract (or/c #f (takes/c (-> any/c any)))]
                                   [on-reorder #f #:contract (or/c #f (takes/c (-> list? any)))]
                                   [on-drag-out #f #:undescribed #:contract (or/c #f (takes/c (-> any/c (or/c #f drag?))))]
                                   [overflow 'menu measure #:contract (or/c 'menu 'scroll)]
                                   [placement 'top measure paint accessibility #:contract placement/c]
                                   [trailing #f measure #:undescribed #:contract (or/c #f element?)]
                                   [clip-children? #t paint #:undescribed #:contract boolean?]))
  #:intrinsic strip-intrinsic
  #:min-content (lambda (s) 0)
  #:layout strip-layout
  #:paint strip-paint
  #:paint-over strip-paint-over
  #:drop strip-target
  #:on-event (lambda (s e)
               (cond
                 ;; given the focus itself, it passes it to the tab that can have it
                 [(and (eq? (event-type e) 'focus) (let ([r (element-root-of s)]) (and r (eq? (root-focused r) s))))
                  (define t (findf element-focusable? (shown-tabs s)))
                  (and t (begin (focus! t) #t))]
                 [(and (wheel-event? e) (positive? (data s 'spare 0)))
                  (define steps (if (zero? (wheel-event-dx e)) (wheel-event-dy e) (wheel-event-dx e)))
                  (data! s 'offset (max 0 (min (data s 'spare) (+ (data s 'offset 0) (* wheel-step steps)))))
                  (invalidate! s '(measure paint))
                  #t]
                 [else #f]))
  #:role 'tab-list
  #:semantics (lambda (s) (semantics #:role 'tab-list #:name (or (property s 'name) (word 'open-tabs)) #:states (list (if (upright? s) 'vertical 'horizontal)))))
