#lang racket/base
;; Menus (layer 4): a function over the items primitive with role 'menu. An element's
;; 'context-menu property builds one, and the root opens it at the pointer (root.rkt); a drawn menu
;; bar (elements/menu-strip.rkt) opens one under each title.
;;
;;   (button "Copy" #:context-menu (lambda () (menu (list (menu-item "Copy" copy!)
;;                                                        menu-separator
;;                                                        (menu-item "Paste" paste! #:enabled? #f)))))
;;
;;   An application's entries are actions; menu-item is what one is while a menu shows it, and is Rally's own.
;;   (menu-item label action #:enabled? #t #:shortcut #f #:check #f #:icon #f)   mechanisms/menu-item.rkt's
;;   an action (action.rkt) is an entry too: its title, its first shortcut in the system's terms, its
;;       icon, and whether it is enabled and checked when the menu opens. A list of entries is all an element's #:context-menu
;;       needs: (button "Copy" #:context-menu (list copy paste menu-separator select-all))
;;   (submenu label entry ... #:enabled? #t)           menu-bar.rkt's: a row that
;;       shows a menu of its own beside it while it is highlighted. What a menu bar takes a menu takes too, so a
;;       bar's list serves a context menu. Right, Return, Space or a click goes into
;;       that menu, and Left or Escape comes back out, one level; a command chosen anywhere closes them
;;       all, as does a press outside. Its entries are what a menu's are, so submenus nest.
;;   menu-separator                                         a line between groups
;;   (menu entries #:on-close thunk #:keys hash)            the element; a list among the entries is spliced in, and
;;       (menu-entries m) gives them back. on-close runs when an item runs, before its action. keys: more key bindings, as an
;;       element's #:keys (a menu bar's Left and Right)
;;   (menu-set-entries! m entries)   new entries for an open menu, in place: the same element, the
;;                                   highlight kept on the same position
;;   (menu-show-mnemonics! m on?)     underlines the letters that run the items, here and in an open submenu
;;
;;   menus                          the menu-service (runtime/menu-service.rkt) of all this, which a window gives its root
;;
;; Keys and pointer are the items primitive's menu profile: Up and Down over the enabled items,
;; wrapping; Home, End; a letter jumps (or runs the item it marks); Return, Space or a click runs;
;; Escape closes (the root's).
(require "../base/contract.rkt" (only-in racket/list flatten) "../tree/element.rkt" "../tree/action.rkt" (only-in "../tree/paste-check.rkt" call-as-pressed) "../runtime/element-services.rkt" "../runtime/menu-service.rkt" "../mechanisms/menu-item.rkt" "../mechanisms/item-source.rkt" (only-in "../tree/keys.rkt" key-spec/c)
         (only-in "../mechanisms/menu-bar.rkt" menu-entry? submenu menu-label-text menu-label-mnemonic menu-label-mnemonic-index menu-separator shortcut->string
                  submenu* submenu? submenu*-label submenu*-items submenu*-enabled? submenu*-on menu-entry-off-because
                  menu-command? menu-command*-label menu-command*-action menu-command*-on
                  menu-command-shortcut menu-command*-icon menu-command-check)
         "../base/geom.rkt" "../mechanisms/layout.rkt" "../elements/text.rkt" "../elements/button.rkt"
         "../mechanisms/style.rkt" "../elements/list-view.rkt" (only-in "../paint-kit/base.rkt" draw-style-ground!))
(define-style-names menu #:from list-view)
;; What a menu takes: its own items, actions, a bar's commands, separators, and submenus of these.
(define (given-entry? v)
  (or (menu-item? v) (menu-entry? v)
      (and (submenu? v) (andmap given-entry? (submenu*-items v)))))
(define entries/c (listof (or/c menu-item? 'separator submenu?)))
(define given/c
  (flat-named-contract '(listof (or/c menu-entry? (listof menu-entry?)))
                       (lambda (v) (and (list? v) (andmap (lambda (e) (or (given-entry? e) (and (list? e) (andmap given-entry? e)))) v)))))
(define keys/c (hash/c key-spec/c (procedure-arity-includes/c 0)
                       #:flat? #t))
(provide (contract-out
          [menu (->* (given/c) (#:on-close (or/c #f (-> any)) #:keys keys/c) element?) #:called (entries)]
          [menu? (-> any/c boolean?)]
          [menu-entries (-> menu? entries/c)]
          [menu-set-entries! (-> menu? given/c void?)]
          [menu-highlight (-> menu? (or/c #f exact-nonnegative-integer?))]
          [menu-open-submenu (-> menu? (or/c #f menu?))]
          [menu-close-submenu! (-> menu? void?)]
          [menu-show-mnemonics! (-> menu? boolean? void?)]
          [menu-activate! (-> menu? exact-nonnegative-integer? void?)]
          [menus menu-service?])
         menu-style-names menu-entry? submenu menu-separator menu-item menu-item? menu-item-label menu-item-enabled? menu-item-shortcut menu-item-action
         menu-item-check menu-item-icon)

(define (as-item e)
  (cond [(action? e)
         (define keys (action-keys-now e))
         (menu-item (action-title e) e #:enabled? (or (action-offered? e) (action-off-because e) #f) #:shortcut (and (pair? keys) (shortcut->string (car keys)))
                    #:check (action-check-now e) #:icon (action-icon e))]
        [(menu-command? e)
         (define s (menu-command-shortcut e))
         (menu-item (menu-command*-label e) (menu-command*-action e) #:enabled? (menu-command*-on e)
                    #:shortcut (and s (shortcut->string s)) #:check (menu-command-check e) #:icon (menu-command*-icon e))]
        ;; a submenu's entries are items too, so that new entries are compared as what they show
        [(submenu? e) (submenu* (submenu*-label e) (map as-item (submenu*-items e)) (submenu*-on e))]
        [else e]))
;; menu-separator is menu-bar.rkt's, the same binding, so both modules can be required together

;; entries are keyed by position, so two items with the same label stay distinct, and a menu given
;; new entries keeps its highlight where it was
;; open-index: the position of the submenu that is open now, or #f
;; rtl?: whether the menu reads right to left now
(define (entries-source entries [open-index (lambda () #f)] [rtl? (lambda () #f)])
  (define (command p) (and (menu-item? (cdr p)) (cdr p)))
  (define (submenu p) (and (submenu? (cdr p)) (cdr p)))
  (list-source (for/list ([e (in-list entries)] [i (in-naturals)]) (cons i e))
               #:key car
               #:presents cdr
               #:label (lambda (p) (cond [(command p) (menu-label-text (menu-item-label (command p)))]
                                         [(submenu p) (menu-label-text (submenu*-label (submenu p)))]
                                         [else ""]))
               #:enabled? (lambda (p) (cond [(command p) (or (menu-item-enabled? (command p)) (menu-item-off-because (command p)))]
                                            [(submenu p) (submenu*-on (submenu p))]
                                            [else #f]))
               ;; a submenu's row points to where its menu opens
               #:detail (lambda (p) (cond [(command p) (menu-item-shortcut (command p))] [(submenu p) (if (rtl?) "\u25C2" "\u25B8")] [else #f]))
               #:checked? (lambda (p) (and (command p) (menu-item-check (command p))))
               ;; a submenu that can open says so to assistive technology, and whether it is open
               #:popup (lambda (p) (and (submenu p) (submenu*-enabled? (submenu p))
                                        (if (eqv? (open-index) (car p)) 'open 'closed)))
               #:mnemonic (lambda (p) (define label (cond [(command p) => menu-item-label] [(submenu p) => submenu*-label] [else #f]))
                                      (and label (menu-label-mnemonic-index label)))
               ;; the mark of a check item is in the icon's place
               #:icon (lambda (p) (and (command p) (not (menu-item-check (command p))) (menu-item-icon (command p))))
               #:separator? (lambda (p) (eq? (cdr p) menu-separator))))

;; ---- submenus ---------------------------------------------------------------------------------------
;; A menu's submenu is a menu of its own in an overlay beside the row. element-data: 'menu-sub, the open
;; one as (cons index menu); 'menu-parent on that menu.

(define (open-sub el) (hash-ref (element-data el) 'menu-sub #f))
(define (open-index el) (let ([s (open-sub el)]) (and s (car s))))
(define (menu-open-submenu el) (let ([s (open-sub el)]) (and s (cdr s))))
(define (submenu-at el i)
  (define entries (menu-entries el))
  (define e (and i (< i (length entries)) (list-ref entries i)))
  (and (submenu? e) (submenu*-enabled? e) e))

(define (entry-off-because e) (if (menu-item? e) (menu-item-off-because e) (menu-entry-off-because e)))
(define (entry-at-off el i) (let ([entries (menu-entries el)]) (and i (< i (length entries)) (entry-off-because (list-ref entries i)))))
;; Row i where it is in the window
(define (row-place el i)
  (define b (element-absolute-bounds el))
  (rect-translate (list-view-row-rect el i) (rect-x b) (rect-y b)))
;; An entry that is off says why beside its row, with the step that it offers. The menus stay until that is taken.
(define (explain-entry! el i)
  (define r (element-root-of el))
  (when r (root-explain! r el (entry-at-off el i) #:anchor (lambda () (row-place el i)) #:placement 'right #:before-offer (lambda () (close-up! el)))))

;; Closes el's open submenu, and that one's, without a word to anyone.
(define (menu-close-submenu! el)
  (define s (open-sub el))
  (when s
    (hash-remove! (element-data el) 'menu-sub)
    (invalidate! el '(accessibility))
    (menu-close-submenu! (cdr s))
    (define r (element-root-of el))
    (when (and r (memq (cdr s) (root-overlays r))) (root-close-overlay! r (cdr s))))
  (void))

;; el and all above it are done with: a command ran in a menu below, or the pointer was pressed outside.
;; Each closes and says so (on-close), up to the first menu, whose on-close is its opener's.
(define (close-up! el)
  (menu-close-submenu! el)
  (define r (element-root-of el))
  (when (and r (memq el (root-overlays r))) (root-close-overlay! r el))
  (define on-close (hash-ref (element-data el) 'menu-on-close #f))
  (when on-close (perform #:element el #:name 'on-close on-close))
  (void))

;; Shows entry i's submenu beside its row, the keys still el's; -> the submenu, or #f when i is not one.
(define (show-submenu! el i)
  (define sub (submenu-at el i))
  (define now (open-sub el))
  (define r (element-root-of el))
  (cond
    [(not (and sub r)) (menu-close-submenu! el) #f]
    [(and now (= (car now) i)) (cdr now)]
    [else
     (menu-close-submenu! el)
     (define given (hash-ref (element-data el) 'menu-keys (hash)))
     (define child
       (make-menu (submenu*-items sub)
                  #:on-close (lambda () (hash-remove! (element-data el) 'menu-sub) (close-up! el))
                  ;; Escape and the arrow that points back come out, one level; what else the opener bound (a
                  ;; bar's arrow to the next menu) holds here too
                  #:keys given
                  #:back (lambda () (menu-close-submenu! el))))
     (hash-set! (element-data child) 'menu-parent el)
     (set-property! child 'show-mnemonics (property el 'show-mnemonics))
     (hash-set! (element-data el) 'menu-sub (cons i child))
     (invalidate! el '(accessibility))
     (root-open-overlay! r child
                         #:anchor (row-place el i)
                         #:placement 'right #:from el   ; right to left, it opens to the left
                         ;; a press outside: the whole chain goes
                         #:on-dismiss (lambda () (hash-remove! (element-data el) 'menu-sub) (close-up! el)))
     child]))

;; Goes into entry i's submenu: the keys are its own, on its first command.
(define (enter-submenu! el i)
  (define child (show-submenu! el i))
  (define r (element-root-of el))
  (when (and child r)
    (unless (menu-highlight child)
      (set-property! child 'selected
                     (for/first ([e (in-list (menu-entries child))] [j (in-naturals)]
                                 #:when (or (and (menu-item? e) (menu-item-enabled? e)) (submenu-at child j) (entry-off-because e)))
                       j)))
    (root-focus! r child))
  (void))

;; The highlight moved to entry i: its submenu shows, and any other goes. A menu the pointer has come into
;; takes the keys.
(define (highlighted! el i)
  (aim-clear! el)   ; a key or the pointer chose: nothing waits
  (show-submenu! el i)
  (define r (element-root-of el))
  (when r (root-note-off! r el (entry-at-off el i) (row-place el i)))
  (when (and r (hash-ref (element-data el) 'menu-parent #f) (not (eq? (root-focused r) el)))
    (root-focus! r el)))

;; ---- the pointer on its way to a submenu (#197) -----------------------------------------------------------
;; A straight line from a submenu's row to an item lower in the submenu crosses the rows below it. So while a
;; submenu is open, a move that heads for it leaves the highlight where it is: one that lands inside the
;; triangle from the pointer's last place to the two corners of the submenu's near edge (the list view asks
;; aim-hold? at each move, through list-view-hold-selection!). The row under the
;; pointer is taken up after aim-delay ms without the pointer reaching the submenu.
;; element-data: 'menu-aim, the pointer's last place as (cons x y); 'menu-aim-row, the row held back.

(define aim-delay 300)
(define aim-slop 4)   ; the triangle reaches this far above and below the submenu

(define (inside-triangle? px py ax ay bx by cx cy)
  (define (side x1 y1 x2 y2) (- (* (- px x2) (- y1 y2)) (* (- x1 x2) (- py y2))))
  (define d1 (side ax ay bx by)) (define d2 (side bx by cx cy)) (define d3 (side cx cy ax ay))
  (not (and (or (< d1 0) (< d2 0) (< d3 0)) (or (> d1 0) (> d2 0) (> d3 0)))))

;; Nothing is held back any more.
(define (aim-clear! el)
  (when (hash-ref (element-data el) 'menu-aim-row #f)
    (hash-remove! (element-data el) 'menu-aim-row)
    (element-wake! el 0 #f)))

;; list-view's select-hold: the pointer moved to (x, y) in el, over row i or none. #t: leave the highlight.
(define (aim-hold? el i x y)
  (define last (hash-ref (element-data el) 'menu-aim #f))
  (hash-set! (element-data el) 'menu-aim (cons x y))
  ;; the pointer is in this menu, so its opener holds nothing back for it
  (define parent (hash-ref (element-data el) 'menu-parent #f))
  (when parent (aim-clear! parent))
  (define open (open-sub el))
  (define heading?
    (and open last i (not (= i (car open)))
         (let* ([mine (element-absolute-bounds el)] [its (element-absolute-bounds (cdr open))]
                ;; the submenu's near edge, in el's coordinates
                [edge (- (if (>= (rect-x its) (+ (rect-x mine) (/ (rect-w mine) 2))) (rect-x its) (rect-right its))
                         (rect-x mine))]
                [top (- (rect-y its) (rect-y mine) aim-slop)]
                [bottom (+ (- (rect-bottom its) (rect-y mine)) aim-slop)])
           (and (not (and (= x (car last)) (= y (cdr last))))
                (inside-triangle? x y (car last) (cdr last) edge top edge bottom)))))
  (cond
    [heading?
     (hash-set! (element-data el) 'menu-aim-row i)
     (element-wake! el aim-delay
                    (lambda (now)
                      (define row (hash-ref (element-data el) 'menu-aim-row #f))
                      (hash-remove! (element-data el) 'menu-aim-row)
                      (when row (void (list-view-select! el row)))))
     #t]
    ;; the pointer has not moved: what was held stays held
    [(and last (= x (car last)) (= y (cdr last))) (and (hash-ref (element-data el) 'menu-aim-row #f) #t)]
    [else
     (aim-clear! el)
     ;; over the highlighted row of a submenu that a key closed: the pointer shows it again
     (when (and i (not open) (eqv? i (menu-highlight el))) (show-submenu! el i))
     #f]))

;; Runs entry i, as a click on it does: a submenu is gone into; for a command the menus close, each with its
;; on-close, and then the action runs.
(define (menu-activate! el i)
  (define entries (menu-entries el))
  (define e (and (< i (length entries)) (list-ref entries i)))
  (cond
    [(submenu-at el i) (enter-submenu! el i)]
    [(and (menu-item? e) (menu-item-enabled? e))
     (define r (element-root-of el))
     ;; what the first menu of the chain was opened at (a context menu's element)
     (define from (let up ([m el])
                    (define parent (hash-ref (element-data m) 'menu-parent #f))
                    (if parent (up parent) (hash-ref (element-data m) 'opened-at #f))))
     (close-up! el)
     ;; an editing command goes to the element with the focus, or to what the menu opened at
     (if r
         (call-as-pressed el (lambda () (root-perform! r (menu-item-action e) #:from from)))
         (perform #:element el (menu-item-action e)))]
    [(entry-at-off el i) (list-view-select! el i) (explain-entry! el i)]
    [else (void)])
  (void))

;; The letters the entries mark, each bound to run its entry; extra bindings (a bar's) are kept. The arrow
;; that points to where submenus open (Right; Left where the direction is right to left) goes into the
;; highlighted submenu, else does what the opener bound it to. The other arrow, and Escape, come back out of a
;; submenu (back), and in a first menu do what the opener bound.
(define (bind-keys! el)
  (define entries (menu-entries el))
  (define given (hash-ref (element-data el) 'menu-keys (hash)))
  (define back (hash-ref (element-data el) 'menu-back #f))
  (define marks
    (for/fold ([h (hash)]) ([e (in-list entries)] [i (in-naturals)])
      (define label (cond [(menu-item? e) (menu-item-label e)] [(submenu? e) (submenu*-label e)] [else #f]))
      (define m (and label (menu-label-mnemonic label)))
      (if m (hash-set h m (lambda () (menu-activate! el i))) h)))
  (define (opener k)
    (define f (hash-ref given k #f))
    (when f (perform #:element el f)))
  (define (arrow k)
    (lambda ()
      (define in (if (eq? (property el 'direction) 'rtl) 'left 'right))
      (define i (menu-highlight el))
      (cond [(and (eq? k in) (submenu-at el i)) (enter-submenu! el i)]
            [(and (eq? k in) i (submenu? (list-ref entries i)) (entry-at-off el i)) (explain-entry! el i)]
            [(eq? k in) (opener k)]
            [back (back)]
            [else (opener k)])))
  (define arrows? (or back (ormap submenu? entries)))
  (define with-arrows
    (for/fold ([h (if back (hash-set given 'escape back) given)])
              ([k (in-list '(left right))] #:when (or arrows? (hash-ref given k #f)))
      (hash-set h k (arrow k))))
  (set-property! el 'keys (for/fold ([h with-arrows]) ([(k v) (in-hash marks)]) (hash-set h k v))))

(define (menu given #:on-close [on-close #f] #:keys [keys (hash)])
  (make-menu given #:on-close on-close #:keys keys #:back #f))
;; back: for a submenu, what takes the keys back to the menu it opened from
(define (make-menu given #:on-close on-close #:keys keys #:back back)
  (define entries (map as-item (flatten given)))
  (define el
    (list-view #:source (entries-source entries (lambda () (open-index el)) (lambda () (eq? (property el 'direction) 'rtl)))
               #:role 'menu #:style 'menu
               #:on-select (lambda (p) (highlighted! el (car p)))
               #:on-activate (lambda (p) (menu-activate! el (car p)))))
  (hash-set! (element-data el) 'menu-entries entries)
  (hash-set! (element-data el) 'menu-on-close on-close)
  (hash-set! (element-data el) 'menu-keys keys)
  (hash-set! (element-data el) 'menu-back back)
  (hash-set! (element-data el) 'before-offer (lambda () (close-up! el)))
  (list-view-hold-selection! el (lambda (i x y) (aim-hold? el i x y)))
  (bind-keys! el)
  el)

(define (menu-set-entries! el given)
  (define entries (map as-item (flatten given)))
  (unless (equal? entries (menu-entries el))
    (define sel (menu-highlight el))
    (hash-set! (element-data el) 'menu-entries entries)
    (set-property! el 'source (entries-source entries (lambda () (open-index el)) (lambda () (eq? (property el 'direction) 'rtl))))
    (set-property! el 'selected (and sel (< sel (length entries)) (not (eq? (list-ref entries sel) menu-separator)) sel))
    (bind-keys! el)
    ;; an open submenu whose row is still one takes its new entries in place; else it goes
    (define open (open-sub el))
    (when open
      (define still (submenu-at el (car open)))
      (if still (menu-set-entries! (cdr open) (submenu*-items still)) (menu-close-submenu! el))))
  (void))

(define (menu-show-mnemonics! el on?)
  (set-property! el 'show-mnemonics on?)
  (define sub (menu-open-submenu el))
  (when sub (menu-show-mnemonics! sub on?)))

(define (menu? v)
  (and (list-view? v) (eq? (list-view-role v) 'menu) (hash-has-key? (element-data v) 'menu-entries)))
(define (menu-entries m) (hash-ref (element-data m) 'menu-entries))
;; The index of the highlighted entry, or #f.
(define (menu-highlight m) (property m 'selected))

;; The menu that an element's #:context-menu gives, a list or a menu that is made, with its editing commands, in submenus too, shown
;; as the element it opens at can do them now.
(define (menu-for-context given edits)
  (define (ready e)
    (define a (and (menu-item? e) (menu-item-action e)))
    (cond [(and (action? a) (action-edit a)) (menu-item-with-enabled e (or (action-ready? a edits) (action-off-because a edits) #f))]
          [(submenu? e) (submenu* (submenu*-label e) (map ready (submenu*-items e)) (submenu*-on e))]
          [else e]))
  (define el (if (list? given) (menu given) given))
  (when (menu? el) (menu-set-entries! el (map ready (menu-entries el))))
  el)

;; Why something is off, and the step that would allow it (runtime/root/off.rkt)
(define (explanation why offer take! close! live?)
  (column #:gap 8 #:padding 12 #:max-width 340 #:style 'menu #:shadow-radius 'radius-overlay #:backdrop draw-style-ground! #:align 'start #:role 'dialog #:name why #:live (and live? 'polite)
          #:keys (hash 'escape close! 'left close!)
          (text why #:wrap? #t)
          (button (menu-label-text (action-title offer)) #:action take!)))

(define menus (menu-service menu menu-for-context menu-set-entries!
                            (lambda (el on?) (when (menu? el) (menu-show-mnemonics! el on?)))     ; a context menu may be any element
                            menu-close-submenu! explanation))
