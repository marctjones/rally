#lang racket/base
;; list-view (layer 4; primitive): one collection of rows over an item source (item-source.rkt), with a
;; selection, keyboard navigation, type-ahead and an optional hierarchy. A list, a tree, a menu and a
;; tab strip are this element with a different role, which picks the navigation profile:
;;
;;   'list      Up, Down, Page Up, Page Down, Home, End; Return or a double click activates
;;   'tree      the list's keys, plus Right (open, then first child) and Left (close, then parent);
;;              a chevron per branch; a double click opens or closes and activates
;;   'menu      the selection follows the pointer and wraps; disabled rows and separators are
;;              skipped; a click, Return or Space activates; details (shortcuts) at the end
;;   'tab-list  horizontal: Left and Right (mirrored right to left) select and wrap, Home, End
;;   'list-box  the list's keys; a single click activates (a choice's list of choices)
;;
;; #:activate-on 'click makes one click activate a list or tree row too (a sidebar of files, where a
;; click opens one); a click on a chevron still only opens or closes.
;;
;;   (list-view #:source (tree-source roots children #:label name-of #:key path-of) #:role 'tree
;;          #:expanded (hash) #:selected key
;;          #:on-select (lambda (item) ...) #:on-activate (lambda (item) ...)
;;          #:on-expand (lambda (item open?) ...))
;;   (list-view #:source (list-source cmds #:label name #:cells (lambda (c) (list (category c) (keys c))))
;;              #:columns '(("Command" #f) ("Category" 120) ("Shortcut" 120)) #:empty "No commands")
;;   a plain list with columns: the label is the first, the source's cells the rest; a non-empty
;;   heading adds a heading row. #:empty is what the list says when it has no rows.
;;   While rows are selected the list takes Copy, from the Edit menu, a context menu or the keys: each row's text on a line of its
;;   own, rows out of view too, with the cells of a list with columns after a tab. #:copy says otherwise (copy-rows.rkt); its
;;   procedure is given the items, in the rows' order.
;;   (list-view-select! el key)  (list-view-scroll-to! el key)  (list-view-rows el)  (list-view-expand! el key open?)  (list-view-top el)
;;
;; With #:tile-size (cons width height) a list shows its items as tiles, as many beside each other as it is wide for (rally #640): a source's
;; icon over its label and detail, or #:row's element. The arrows go in both directions; all else is as in a list, and one can be turned into the other.
;;
;; A list or tree is virtualized: only the rows in
;; view are drawn or reported to assistive technology, so 100,000 rows cost what 30 do, whatever height each is
;; (#:row-height). It has a scroll bar when not every row is in view, and scrolls by
;; pixels, so the first and the last row may show in part; the keys bring the selected row fully into view. A menu, a tab
;; strip and a choice's list measure every row and show them all. Selection and open rows
;; are keys, so they survive the source changing under them; closing a branch over the selection
;; moves it to the row that closed. Like every control, it reports changes through its callbacks
;; and does not write into signals it is given.
;;
;; Two motions, each by a transition that names it (rally #275): the list's own style says how long a notch of a wheel takes, 'scroll
;; (a trackpad's scrolling is followed as it comes), and the part 'indicator how the mark goes to the row selected next, 'place.
;;
;; Element style parts ('list-view by default; menus use 'menu, tab strips 'tab-list): 'selected,
;; 'scroll-bar (its background is the thumb), 'hover, 'selected-hover (row backgrounds and text), 'indicator (the selected row's accent mark),
;; 'expander (the chevron), 'detail (a shortcut), 'disabled (a disabled row's text).
(require "../base/contract.rkt" racket/list racket/set "../base/geom.rkt" "../tree/element.rkt" "../mechanisms/layout.rkt" "../tree/semantics.rkt"
         "../mechanisms/item-source.rkt" "../tree/drag.rkt" "../paint-kit/scroll-bar.rkt" "../mechanisms/style.rkt" "../paint-kit/base.rkt"
         (only-in "list/state.rkt" kept list-view-hold-selection!) (only-in "list/kind.rkt" list-view-role column/c columns measured? many?)
         (only-in "list/rows.rkt" list-view-rows said-of-none n-rows) (only-in "list/measured.rkt" intrinsic)
         (only-in "list/geometry.rkt" list-view-top list-view-visible-rows list-view-row-rect list-view-row-at)
         (only-in "list/scroll.rkt" seen scrolls realize-row! list-view-scroll-to!) (only-in "../mechanisms/row-selection.rkt" keys/c) (only-in "list/selection.rkt" list-view-select! list-view-expand! texts-of can-copy?) (only-in "copy-rows.rkt" copy/c)
         (only-in "list/headings.rkt" heading-key heading-on) (only-in "list/paint.rkt" paint-list) (only-in "list/row-views.rkt" layout)
         (only-in "list/drag.rkt" place/c row-drop row-drop? make-row-drop drag-at drop-of paint-drop-mark) (only-in "list/pointer.rkt" on-event off-row-at)
         (only-in "list/semantics.rkt" a11y-rows))

(provide list-view list-view-type list-view-style-names popup-list-style-names tab-list-style-names list-view?
         column/c
         (contract-out [list-view-rows (-> list-view? rows?)]
                       [list-view-role (-> list-view? symbol?)]
                       [list-view-top (-> list-view? exact-nonnegative-integer?)]
                       [list-view-visible-rows (-> list-view? exact-nonnegative-integer?)]
                       [list-view-scroll-to! (-> list-view? any/c any)]
                       [list-view-expand! (-> list-view? any/c boolean? any)]
                       [list-view-select! (-> list-view? any/c boolean?)]
                       [list-view-hold-selection! (-> list-view? (or/c #f (-> (or/c #f exact-nonnegative-integer?) real? real? any/c)) void?)]
                       [list-view-row-rect (-> list-view? exact-nonnegative-integer? rect?)]
                       [list-view-row-at (-> list-view? real? real? (or/c #f exact-nonnegative-integer?))]
                       [rename make-row-drop row-drop
                               (-> #:over (-> drop-event? any/c place/c (or/c #f drop-action/c))
                                   #:on-drop (-> drop-event? drop-action/c any/c place/c any)
                                   row-drop?)]
                       [row-drop? (-> any/c boolean?)]))

;; What an event of a described list says of a row.
(define (row-key el it) (source-key (property el 'source) it))

(define-element list-view
  #:style-names (#:parts (hover selected selected-hover selected-view indicator scroll-bar expander detail disabled))
  #:keeps '(kept)
  #:properties (append look-properties
                  (properties [source (list-source '()) #:undescribed measure paint accessibility #:contract item-source?]
                         [expanded (hash) measure paint accessibility #:contract (and/c hash? immutable?)]
                         [selected #f paint accessibility]
                         [row #f measure paint accessibility #:contract (or/c #f (procedure-arity-includes/c 2))]
                         [drag-row #f #:contract (or/c #f (procedure-arity-includes/c 1))]
                         [drop-row #f #:contract (or/c #f row-drop?)]
                         [show-mnemonics #f paint #:contract boolean?]
                         [row-height #f measure paint #:contract (or/c #f (>/c 0) 'content (procedure-arity-includes/c 1))]
                         ;; not smaller, as how many tiles are in view goes by it
                         [tile-size #f measure paint accessibility #:contract (or/c #f (cons/c (>=/c 16) (>=/c 16)))]
                         [columns #f measure paint #:contract (or/c #f (listof column/c))]
                         [empty #f paint accessibility #:contract (or/c #f string?)]
                         [empty-while-arriving #f paint accessibility #:contract (or/c #f string?)]
                         [on-select #f #:event (row-key selected) #:contract (or/c #f (takes/c (-> any/c any)))]
                         [on-activate #f #:event row-key #:contract (or/c #f (takes/c (-> any/c any)))]
                         [on-expand #f #:event ((lambda (el it open?) (list (row-key el it) open?)) expanded) #:contract (or/c #f (takes/c (-> any/c boolean? any)))]
                         [activate-on 'double #:contract (or/c 'double 'click)]
                         [copy #t #:undescribed #:contract copy/c]
                         [selection 'one paint accessibility #:contract (or/c 'one 'many)]
                         [selected-keys (set) paint accessibility #:contract keys/c]
                         [on-select-keys #f #:event ((lambda (el keys) (set->list keys)) selected-keys) #:contract (or/c #f (takes/c (-> any/c any)))]
                         [sorted #f paint accessibility
                                 #:contract (or/c #f (cons/c exact-nonnegative-integer? (or/c 'ascending 'descending)))]
                         [on-sort #f accessibility #:event (lambda (el column direction) (cons column direction))    ; as #:sorted takes it
                                  #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? (or/c 'ascending 'descending) any)))]))
  #:content 'source
  #:intrinsic intrinsic
  #:layout layout
  #:paint (lambda (el g w h)
            (unless (element-datum el 'off-at #f) (hash-set! (element-data el) 'off-at (off-row-at el)))
            (paint-list el g w h))
  #:paint-over paint-drop-mark
  #:drag drag-at
  #:drop drop-of
  #:on-event on-event
  #:pans (lambda (el) (if (and (not (measured? el)) (seen el)) '(y) '()))
  #:focusable? #t
  #:repaint-boundary? #t   ; the first and the last row may show in part
  #:role 'list
  ;; 'select takes a row's key, so a row that is not in view can be chosen and shown
  #:semantics (lambda (el)
                (semantics #:role (list-view-role el)
                           #:states (append (if (many? el) '(multiselectable) '())
                                            (if (rows-arriving? (list-view-rows el)) '(busy) '()))
                           #:actions (let ([a (hasheq 'select (lambda (key) (list-view-select! el key)))])
                                       (if (measured? el) a (hash-set a 'realize-row (lambda (i) (realize-row! el i)))))
                           #:extras (append (let ([nothing (said-of-none el)]) (if nothing (list (cons 'description nothing)) '()))   ; heard as the focus comes
                                            (case (list-view-role el)
                                              [(tree) (list (cons 'row-count (n-rows el)))]
                                              [(table) (list (cons 'row-count (n-rows el)) (cons 'column-count (length (or (columns el) '(#f)))))]
                                              [else '()]))))
  ;; what it takes from a menu, as it takes the shortcuts: Copy, and Select All where several can be chosen
  #:edits (lambda (el)
            (define copying (if (and (property el 'copy) (not (measured? el))) (hasheq 'copy (can-copy? el)) (hasheq)))
            (cond [(not (element-enabled? el)) (hasheq)]
                  [(many? el) (hash-set copying 'select-all (positive? (n-rows el)))]
                  [else copying]))
  #:scrolls scrolls
  #:rows a11y-rows
  #:row-texts texts-of
  #:active-row (lambda (el)
                 (define on (heading-on el))
                 (if on (heading-key on) (property el 'selected))))
;; The element styles of a list in a popup and of a strip of tabs name the same parts.
(define-style-names popup-list #:from list-view)

(define-style-names tab-list #:from list-view)
