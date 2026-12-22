#lang racket/base
;; A drawn menu bar (layer 4; primitive): the row of menu titles Rally draws on Windows and Linux,
;; where it owns no native menu (macOS keeps its own bar: host/cocoa/menu.rkt). It shows a
;; menu-bar.rkt value, the same data set-menu-bar! gives the native bar, and opens each menu as
;; controls/menu.rkt's menu in a popup under its title.
;;
;;   (menu-bar-frame content #:bar mb #:os os)   a window's top element: the bar above content
;;   (menu-bar-frame-set-bar! f mb)               show new data; an open menu is updated in place
;;   (menu-bar-frame-strip f)  (menu-bar-frame-content f)
;;   (menu-strip-open-index s)    the title whose menu is open, or #f
;;   (menu-strip-active-index s)  the title the keyboard is on, or #f (the bar is not in use)
;;   (menu-strip-open-menu s)     the open menu element, or #f
;;   (menu-strip-title-rect s i)  title i's rectangle in the strip's coordinates
;;
;; The pointer: a press on a title opens its menu (and a press on the open one closes it); while a
;; menu is open, moving onto another title opens that one instead. The keyboard: Alt pressed and
;; released alone, or F10, puts the focus on the first title with the mnemonics underlined, and
;; does so again to leave; Alt+letter opens the menu whose mnemonic it is. On the bar Left and
;; Right move, Down, Up, Return and Space open, a letter opens by mnemonic, Escape leaves (the
;; focus goes back where it was). In a menu Left and Right open the next menu, Escape closes the
;; menu back to its title. Commands' shortcuts run them from anywhere in the window, before the
;; focused element sees the key (root-add-key-hook!), as a native menu bar's key equivalents do.
;; Mnemonics are the labels' "&" marks, or chosen (menu-bar.rkt's assign-mnemonics).
;;
;; Accessibility: the strip is a 'menu-bar node whose titles are 'menu-item nodes, expanded while
;; their menu is open, each with 'press and 'show-menu; the open menu is a 'menu node.
;; Element style 'menu-strip: the band's 'background and 'border (its bottom line), parts 'hover
;; and 'open for a title's highlight.
(require racket/contract/base racket/list racket/math "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../semantics.rkt" "../action.rkt"
         "../layout.rkt" "../root.rkt" "../input.rkt" "../accessibility.rkt" "../menu-bar.rkt" (only-in "../words.rkt" word)
         (only-in "../look.rkt" text-size draw-label! label-layout) (only-in "../text-layout.rkt" text-layout-selection) "../controls/base.rkt"
         (only-in "../controls/menu.rkt" menu menu-item menu-item? menu-item-enabled? menu-entries menu-set-entries!
                  menu-close-submenu!)
         "popup.rkt")
(define os/c (or/c 'macosx 'windows 'unix))
(provide menu-strip-type menu-bar-frame-type
         (contract-out
          [menu-bar-frame (->* (element?) (#:bar (or/c #f menu-bar*?) #:os os/c) element?)]
          [menu-bar-frame? (-> any/c boolean?)]
          [menu-bar-frame-set-bar! (-> menu-bar-frame? (or/c #f menu-bar*?) void?)]
          [menu-bar-frame-strip (-> menu-bar-frame? menu-strip?)]
          [menu-bar-frame-content (-> menu-bar-frame? element?)]
          [menu-strip? (-> any/c boolean?)]
          [menu-strip-open-index (-> menu-strip? (or/c #f exact-nonnegative-integer?))]
          [menu-strip-active-index (-> menu-strip? (or/c #f exact-nonnegative-integer?))]
          [menu-strip-open-menu (-> menu-strip? (or/c #f element?))]
          [menu-strip-title-rect (-> menu-strip? exact-nonnegative-integer? rect?)]))

(define title-pad 10)   ; a title's inset on each side
(define band-pad 3)     ; above and below the titles

(define (this-os) (let ([o (system-type 'os)]) (if (memq o '(macosx windows)) o 'unix)))

;; ---- the data ---------------------------------------------------------------------------------------

(define (data el k [default #f]) (hash-ref (element-data el) k default))
(define (data! el k v) (hash-set! (element-data el) k v))

(define (menus el) (let ([mb (property el 'bar)]) (if mb (menu-bar*-menus (menu-bar-commands mb)) '())))
(define (titles el) (map (lambda (m) (menu-label-text (bar-menu*-label m))) (menus el)))
(define (mnemonics el) (assign-mnemonics (map bar-menu*-label (menus el))))

;; What the element that had the focus before the bar took it does with the editing commands now. Kept while a
;; menu is open, when the focus is the menu's.
(define (edits-now el)
  (define r (root-of el))
  (or (data el 'edits)
      (if r (root-edits r #:from (data el 'return-focus)) (hasheq))))

;; The menu's entries for controls/menu.rkt: labels keep their marks (the menu shows them without),
;; shortcuts become text in the system's terms.
(define (entries-of el i)
  (define edits (edits-now el))
  (define os (property el 'os))
  (let entries ([items (bar-menu*-items (list-ref (menus el) i))])
    (for/list ([c (in-list items)])
      (cond
        [(menu-separator? c) 'separator]
        [(bar-submenu*? c) (struct-copy bar-submenu* c [items (entries (bar-submenu*-items c))])]
        [else
         (menu-item (menu-command*-label c) (menu-command*-action c)
                    #:enabled? (menu-command-ready? c edits)
                    #:shortcut (let ([s (menu-command*-shortcut c)]) (and s (shortcut->string s #:os os)))
                    #:check (menu-command-check c)
                    #:icon (menu-command*-icon c))]))))

;; ---- geometry ---------------------------------------------------------------------------------------

(define (font-of el) (look-ref (element-look el) 'font))
(define (bar-height el)
  (if (null? (menus el)) 0 (+ (look-ref (element-look el) 'control-height 24) (* 2 band-pad))))

;; Each title's (x . width), left to right; right to left, mirrored at draw and hit time.
(define (title-spans el)
  (define font (font-of el))
  (for/fold ([x 4] [acc '()] #:result (reverse acc)) ([t (in-list (titles el))])
    (define-values (tw th) (text-size t font))
    (define w (+ (exact-ceiling tw) (* 2 title-pad)))
    (values (+ x w) (cons (cons x w) acc))))

(define (menu-strip-title-rect el i)
  (define span (list-ref (title-spans el) i))
  (define w (rect-w (element-bounds el)))
  (define x (if (eq? (property el 'direction) 'rtl) (- w (car span) (cdr span)) (car span)))
  (rect x band-pad (cdr span) (max 0 (- (bar-height el) (* 2 band-pad)))))

(define (title-at el x y)
  (for/first ([i (in-range (length (menus el)))]
              #:when (rect-contains? (menu-strip-title-rect el i) x y))
    i))

;; ---- the state --------------------------------------------------------------------------------------
;; element-data: 'open (index or #f), 'popup and 'menu (the open menu's), 'active (the keyboard's
;; title), 'hover, 'underline? (mnemonics shown), 'alt-tap? (Alt is down and nothing else was
;; pressed), 'return-focus (what had the focus before the bar took it)

(define (menu-strip-open-index el) (data el 'open))
(define (menu-strip-active-index el) (data el 'active))
(define (menu-strip-open-menu el) (data el 'menu))
(define (root-of el) (let ([o (element-owner (element-root el))]) (and o (o 'root))))
(define (changed! el) (invalidate! el '(paint accessibility)))

(define (close-menu! el)
  (define p (data el 'popup)) (define m (data el 'menu)) (define r (root-of el))
  (data! el 'open #f) (data! el 'popup #f) (data! el 'menu #f)
  (when m (menu-close-submenu! m))
  (data! el 'edits #f)
  (when (and r m (memq m (root-overlays r))) (root-close-overlay! r m))
  (when (and p (memq p (element-children el))) (remove-child! el p))
  (changed! el))

(define (open-menu! el i #:keyboard? keyboard?)
  (close-menu! el)
  (define n (length (menus el)))
  (define edits (edits-now el))
  (define m (menu (entries-of el i)
                  #:on-close (lambda () (ran! el))
                  ;; the neighbouring menu: right to left, the next one is to the left
                  #:keys (let ([d (if (eq? (property el 'direction) 'rtl) -1 1)])
                           (hash 'left (lambda () (step! el (- d))) 'right (lambda () (step! el d))))))
  ;; opened from the keyboard, the first command is highlighted, as Down on a title does
  (when keyboard?
    (define first-on (for/first ([e (in-list (menu-entries m))] [j (in-naturals)]
                                 #:when (and (menu-item? e) (menu-item-enabled? e)))
                       j))
    (set-property! m 'selected first-on))
  (define p (popup #:open? #t #:anchor (menu-strip-title-rect el i) #:placement 'below m))
  (set-property! p 'on-dismiss (lambda () (dismissed! el p)))
  (data! el 'edits edits)
  (data! el 'open i) (data! el 'popup p) (data! el 'menu m)
  (when (data el 'active) (data! el 'active i))
  (append-child! el p)
  (invalidate! el '(measure paint accessibility))
  (void (< i n)))

;; Left and Right in an open menu: the neighbouring menu, from the keyboard.
(define (step! el d)
  (define n (length (menus el))) (define i (data el 'open))
  (when (and i (positive? n))
    (unless (data el 'active) (enter! el))
    (open-menu! el (modulo (+ i d) n) #:keyboard? #t)))

;; A command ran: the menu has closed; the bar is left and the focus goes back.
(define (ran! el)
  (close-menu! el)
  (leave! el))

;; Escape or a press outside closed the menu: from the keyboard, back to its title.
(define (dismissed! el p)
  (when (eq? p (data el 'popup))
    (define i (data el 'open))
    (close-menu! el)
    (when (data el 'active) (data! el 'active i))))

;; The bar takes the focus, the keyboard on the first title (or i).
(define (enter! el [i 0])
  (define r (root-of el))
  (when (and r (pair? (menus el)))
    (unless (data el 'active)
      (define f (root-focused r))
      (data! el 'return-focus (and f (not (eq? f el)) f)))
    (data! el 'active i)
    (data! el 'underline? #t)
    (changed! el)
    (unless (eq? (root-focused r) el) (root-focus! r el))))

;; The bar gives the focus back to what had it.
(define (leave! el)
  (define r (root-of el)) (define back (data el 'return-focus))
  (define had? (data el 'active))
  (data! el 'active #f) (data! el 'underline? #f) (data! el 'return-focus #f)
  (changed! el)
  (when (and r had?)
    (define f (root-focused r))
    (when (or (not f) (eq? f el))
      (root-focus! r (and back (element-root-of? r back) back)))))
(define (element-root-of? r el) (eq? (element-root el) (root-element r)))

(define (toggle! el)
  (cond [(or (data el 'active) (data el 'open)) (close-menu! el) (leave! el)]
        [else (enter! el)]))

;; ---- keys before the focused element (the root's key hook) ------------------------------------------

(define (mnemonic-index el ch)
  (index-of (mnemonics el) (char-downcase ch)))

;; The enabled command whose shortcut is key with mods, or #f. A key with no modifier that types a
;; character is never taken: it is text.
(define (shortcut-command el key mods)
  (and (not (and (null? mods) (char? key)))
       ;; the commands inside submenus too
       (for*/first ([m (in-list (menus el))]
                    [c (in-list (bar-items-commands (bar-menu*-items m)))]
                    #:when (shortcut-matches? (menu-command*-shortcut c) key mods #:os (property el 'os)))
         (and (menu-command*-enabled? c) c))))

(define (key-hook el)
  (lambda (type key mods)
    (cond
      [(null? (menus el)) #f]
      [(eq? key 'alt)
       (case type
         [(key-down)
          (data! el 'alt-tap? (null? (remq 'alt mods)))
          (unless (data el 'underline?) (data! el 'underline? #t) (changed! el))
          #f]
         [(key-up)
          (define tap? (data el 'alt-tap?))
          (data! el 'alt-tap? #f)
          (cond [tap? (toggle! el) #t]
                [else (unless (or (data el 'active) (data el 'open)) (data! el 'underline? #f) (changed! el))
                      #f])]
         [else #f])]
      [(not (eq? type 'key-down)) #f]
      [else
       (data! el 'alt-tap? #f)
       (cond
         [(and (eq? key 'f10) (null? mods)) (toggle! el) #t]
         [(and (char? key) (equal? mods '(alt)) (mnemonic-index el key))
          => (lambda (i) (enter! el i) (open-menu! el i #:keyboard? #t) #t)]
         [(shortcut-command el key mods)
          => (lambda (c)
               (when (or (data el 'open) (data el 'active)) (close-menu! el) (leave! el))
               (root-perform! (root-of el) (menu-command*-action c))
               #t)]
         [else #f])])))

;; ---- the strip's own events --------------------------------------------------------------------------

(define (strip-key! el e)
  (define n (length (menus el))) (define i (or (data el 'active) 0))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (define k (let ([k (key-event-key e)]) (if rtl? (case k [(left) 'right] [(right) 'left] [else k]) k)))
  (cond
    [(or (zero? n) (not (data el 'active))) #f]
    [(not (null? (remq 'shift (event-mods e)))) #f]
    [(eq? k 'left) (data! el 'active (modulo (sub1 i) n)) (changed! el) #t]
    [(eq? k 'right) (data! el 'active (modulo (add1 i) n)) (changed! el) #t]
    [(eq? k 'home) (data! el 'active 0) (changed! el) #t]
    [(eq? k 'end) (data! el 'active (sub1 n)) (changed! el) #t]
    [(memq k '(down up enter)) (open-menu! el i #:keyboard? #t) #t]
    [(eqv? k #\space) (open-menu! el i #:keyboard? #t) #t]
    [(eq? k 'escape) (leave! el) #t]
    [(and (char? k) (mnemonic-index el k)) => (lambda (j) (open-menu! el j #:keyboard? #t) #t)]
    [else #f]))

(define (strip-event el e)
  (case (event-type e)
    [(pointer-move)
     (define i (title-at el (event-x e) (event-y e)))
     (unless (eqv? i (data el 'hover)) (data! el 'hover i) (changed! el))
     #t]
    [(pointer-leave) (data! el 'hover #f) (changed! el) #f]
    [(pointer-down)
     (define i (title-at el (event-x e) (event-y e)))
     (when (and i (eq? (pointer-event-button e) 'left))
       (if (eqv? i (data el 'open)) (close-menu! el) (open-menu! el i #:keyboard? #f)))
     #t]
    [(key-down) (strip-key! el e)]
    ;; the focus went elsewhere (not into the bar's own menu): the bar is no longer in use
    [(blur) (unless (data el 'open) (when (data el 'active) (data! el 'active #f) (data! el 'underline? #f)
                                       (data! el 'return-focus #f) (changed! el)))
            #f]
    [else #f]))

;; While a menu is open the pointer belongs to it (a modal overlay), so the frame, the root's
;; element, hears the moves over the bar and switches menus.
(define (frame-event el e)
  (define s (strip-of el))
  (and (eq? (event-type e) 'pointer-move) (data s 'open)
       (let* ([b (element-bounds s)] [x (- (event-x e) (rect-x b))] [y (- (event-y e) (rect-y b))]
              [i (title-at s x y)])
         (when (and i (not (eqv? i (data s 'open))))
           (open-menu! s i #:keyboard? (and (data s 'active) #t)))
         #f)))

;; ---- painting and size -----------------------------------------------------------------------------

;; Where the mnemonic letter is in the title as shown: the mark's place, else the first letter of a
;; word that is it, else its first place.
(define (mnemonic-position label ch)
  (or (menu-label-mnemonic-index label)
      (and ch
           (let ([text (menu-label-text label)])
             (or (for/first ([c (in-string text)] [i (in-naturals)]
                             #:when (and (char-ci=? c ch) (or (zero? i) (char-whitespace? (string-ref text (sub1 i))))))
                   i)
                 (for/first ([c (in-string text)] [i (in-naturals)] #:when (char-ci=? c ch)) i))))))

(define (paint el g w h)
  (define look (element-look el))
  (define bg (look-ref look 'background)) (define line (look-ref look 'border))
  (when bg (fill-rect! g bg 0 0 w h))
  (when line (fill-rect! g line 0 (- h 1) w 1))
  (define font (font-of el)) (define radius (look-ref look 'radius 0))
  (define open (data el 'open)) (define active (data el 'active)) (define hover (data el 'hover))
  (define ms (mnemonics el)) (define underline? (data el 'underline?))
  (for ([m (in-list (menus el))] [i (in-naturals)] [ch (in-list ms)])
    (define r (menu-strip-title-rect el i))
    (define part (cond [(eqv? i open) 'open] [(or (eqv? i active) (eqv? i hover)) 'hover] [else #f]))
    (define pl (if part (element-look el part) look))
    (define hb (and part (look-ref pl 'background)))
    (when hb (fill-rounded-rect! g hb (rect-x r) (rect-y r) (rect-w r) (rect-h r) (max 0.01 radius)))
    (when (and (eqv? i active) (not open) (has-state? el 'focused))
      (draw-focus-ring* g (rect-x r) (rect-y r) (rect-w r) (rect-h r) look))
    (define text (menu-label-text (bar-menu*-label m)))
    (define ink (look-ref pl 'foreground (look-ref look 'foreground)))
    (define-values (tw th) (text-size text font))
    (define tx (+ (rect-x r) title-pad)) (define ty (+ (rect-y r) (floor (/ (- (rect-h r) th) 2))))
    (draw-label! g text tx ty font ink)
    (define at (and underline? (mnemonic-position (bar-menu*-label m) ch)))
    (when at
      ;; under the letter where the layout drew it, which in joined or right-to-left text no width of a
      ;; beginning of the label gives
      (for ([span (in-list (text-layout-selection (label-layout text font ink) at (add1 at)))])
        (fill-rect! g ink (+ tx (rect-x span)) (+ ty th -2) (max 1 (rect-w span)) 1)))))

(define (strip-layout el c)
  ;; the open menu's popup takes no room; laying it out opens it (popup.rkt)
  (for ([k (in-list (element-children el))]) (layout-child! k (tight 0 0)) (place-child! k 0 0))
  (sync-open-menu! el)
  (size (if (infinite? (bc-max-w c)) (size-w (strip-intrinsic el)) (bc-max-w c)) (bar-height el)))

(define (strip-intrinsic el)
  (define spans (title-spans el))
  (size (if (null? spans) 0 (+ 4 (car (last spans)) (cdr (last spans)))) (bar-height el)))

;; New data while a menu is open: the same menu element takes the new entries; a menu that is gone
;; closes.
(define (sync-open-menu! el)
  (define i (data el 'open)) (define m (data el 'menu))
  (when (and i m)
    (if (< i (length (menus el)))
        (menu-set-entries! m (entries-of el i))
        (begin (close-menu! el) (leave! el)))))

(define (a11y-titles el)
  (define open (data el 'open)) (define active (data el 'active)) (define n (length (menus el)))
  (for/list ([t (in-list (titles el))] [i (in-naturals)] [m (in-list (menus el))])
    (define (show arg) (enter! el i) (open-menu! el i #:keyboard? #t))
    (vnode i 'menu-item t
           #:states (append '(has-popup) (if (eqv? i open) '(expanded) '(collapsed)) (if (eqv? i active) '(selected) '()))
           #:bounds (menu-strip-title-rect el i)
           #:actions (hasheq 'press show 'show-menu show)
           #:presents m #:text t #:position (add1 i) #:set-size n)))

(define-element menu-strip
  #:properties (append look-properties
                       (properties [bar #f measure paint accessibility #:contract (or/c #f menu-bar*?)]
                                   [os (this-os) measure paint #:contract os/c]))
  #:intrinsic strip-intrinsic
  #:layout strip-layout
  #:paint paint
  #:on-event strip-event
  ;; a stop for the keyboard only while the bar is in use (Alt, F10), never in the Tab order
  #:focusable? (lambda (el) (and (data el 'active) #t))
  #:role 'menu-bar
  #:semantics (lambda (el) (semantics #:role 'menu-bar #:name (word 'menu-bar)))
  #:rows a11y-titles
  #:active-row (lambda (el) (and (not (data el 'open)) (data el 'active))))

;; ---- the frame --------------------------------------------------------------------------------------

(define (strip-of el) (car (element-children el)))
(define (menu-bar-frame-strip el) (strip-of el))
(define (menu-bar-frame-content el) (cadr (element-children el)))

(define (frame-layout el c)
  (define s (strip-of el)) (define k (menu-bar-frame-content el))
  ;; the bar's keys come first in whichever root the frame is in
  (define r (let ([o (element-owner el)]) (and o (o 'root))))
  (when (and r (not (eq? (data el 'hooked) r)))
    (data! el 'hooked r)
    (root-add-key-hook! r (key-hook s)))
  (define nat (frame-intrinsic el))
  (define w (if (infinite? (bc-max-w c)) (size-w nat) (bc-max-w c)))
  (define h (if (infinite? (bc-max-h c)) (size-h nat) (bc-max-h c)))
  (define bh (min h (size-h (layout-child! s (bc w w 0 h)))))
  (place-child! s 0 0)
  (layout-child! k (tight w (max 0 (- h bh))))
  (place-child! k 0 bh)
  (size w h))

(define (frame-intrinsic el)
  (define a (intrinsic-size (strip-of el))) (define b (intrinsic-size (menu-bar-frame-content el)))
  (size (max (size-w a) (size-w b)) (+ (size-h a) (size-h b))))

(define-element menu-bar-frame*
  #:intrinsic frame-intrinsic
  #:layout frame-layout
  #:hit (lambda (el x y) #f)
  #:on-event frame-event
  #:role 'generic-container)

(define (menu-bar-frame content #:bar [mb #f] #:os [os (this-os)])
  (menu-bar-frame* (menu-strip #:bar mb #:os os) content))
(define (menu-bar-frame? v) (menu-bar-frame*? v))
(define menu-bar-frame-type menu-bar-frame*-type)
(define (menu-bar-frame-set-bar! f mb)
  (define s (strip-of f))
  (unless (eq? mb (property s 'bar)) (set-property! s 'bar mb))
  (void))
