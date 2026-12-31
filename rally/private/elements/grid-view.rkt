#lang racket/base
;; grid-view (layer 4; primitive; design §12 M7): a spreadsheet's grid over a grid source
;; (grid-source.rkt), virtualized in both directions: only the rows and columns in view are read,
;; drawn or reported to assistive technology, so a million rows cost what thirty do.
;;
;;   (grid-view #:source (grid-source #:rows ... #:columns ... #:cell ...)
;;              #:selection (cell-selection 0 0) #:frozen-rows 1 #:column-widths (hash 0 160)
;;              #:on-select (lambda (sel) ...)            a grid-selection
;;              #:on-edit (lambda (edit) ...)             a cell-edit: put its text in its range
;;              #:check-edit (lambda (row col text) ...)  what is wrong with a text before it is an edit, in words, or #f. The editor stays
;;                                                        open with the text and shows the words; Escape gives up
;;              #:choices (lambda (row col) ...)          the texts one of which the cell may be, or #f: editing it opens them as a menu
;;              #:on-clear (lambda (range) ...)           Delete: empty the cells of a grid-range
;;              #:on-column-resize (lambda (col width) ...)
;;              (grid-view-selected-range gv)    the cells selected, grown so that they cut no merged cell
;;              #:row-height 24, 'content or (lambda (row) ...)   #:on-row-resize (lambda (row height) ...)
;;              #:on-scroll (lambda (range) ...)          after other cells came into view: the grid-range of those that show beside
;;                                                        the frozen rows and columns, in part too; #f when there are none
;;              #:copy #t, #f or (lambda (range) ...)     what Copy copies (copy-rows.rkt): the cells selected, a tab between two and
;;                                                        a line for each row; the procedure's string or clip; #f: the application's
;;              #:on-draft (lambda (text-or-#f) ...)      the cell editor's text as it changes
;;              #:words 'unicode                          what a word is while a cell is edited, as a text view's
;;              #:on-key (lambda (key-event) ...)         a key the grid does not use; #t if it was used
;;              #:drag-cells (lambda (what range) ...)    what the selection drags; #:drop-cells a grid-drop (below)
;;              #:on-column-move (lambda (first last before) ...)   selected columns were dragged by a heading; #f refuses
;;              #:sorted (cons 2 'ascending)  #:on-sort (lambda (col direction) ...)   as list-view's (sorting.rkt): a press on a heading
;;                                                        asks for the rows in its order, and selects nothing. With Shift it selects the column
;;              #:column-menu (lambda (col) ...)          a heading's menu: a list of actions, a menu or #f
;;              #:on-row-add (lambda (col text) ...)      text for a new row, typed in the line after the last
;;              )
;;
;; It shows the source's cells with column letters across the top and row numbers down the side
;; (#:headings? #f hides both), header rows in a medium weight, row headers shaded and section rows
;; as a band. #:frozen-rows rows stay at the top while the rest scroll, and #:frozen-columns columns at the left. Columns are #:column-width
;; wide unless #:column-widths says otherwise; dragging a heading's right edge resizes a column and a
;; double click there fits it to the text in view. It scrolls by pixels, so the first row and column in view
;; may show in part, under the headings and the frozen rows and columns; the keys bring the active cell fully into view.
;;
;; The selection is a rectangle with an active cell (grid-source.rkt's grid-selection). The keys
;; (the Tables design §5.2, modern conventions):
;;   arrows, Shift-arrows        move the active cell; extend the selection
;;   Mod-arrows (Shift)          to the edge of the data, as spreadsheets do (and extend)
;;   Home, End, Mod-Home, Mod-End  the row's first and last cell; the table's first and last
;;   Page Up, Page Down          a screen of rows;  Tab, Shift-Tab: the next and previous cell
;;   Mod-C                       copy the selected cells, when there is a selection
;;   Mod-A                       every cell;  Delete, Backspace: on-clear with the selection
;;   Return                      edit the active cell, keeping its text
;;   typing                      edit the active cell, replacing its text (an input method's too)
;;   Up from the first row       with #:on-sort: to the headings. Left, Right; Return and Space sort; Down and Escape go back
;; and while a cell is being edited, in an editor drawn over the cell:
;;   Return, Shift-Return        commit and move down or up;  Tab, Shift-Tab: commit, move right, left
;;   Mod-Return                  commit the text to every selected cell
;;   Alt-Return                  a line break in the cell;  Escape: cancel
;;   the pointer in it           the caret, a word, all of it at a third click, a selection by dragging; a press on
;;                               the selection drags its text, and text dropped there goes in (rally #337)
;;   the field's keys            text-field.rkt's: the caret, the selection, Mod-C, Mod-V, Mod-Z ...
;; A shortcut the editor does not use commits the edit and goes on to the application (Mod-S saves
;; what was typed). A click elsewhere, or the focus leaving the grid, commits too.
;;
;; Like every control, it reports changes through its callbacks and does not change the data: an
;; edit is a cell-edit handed to on-edit, which updates the application's model and gives the grid a
;; change of the source's #:revision (or a new source) to show it. With no on-edit the grid is read-only. Selection, scroll and
;; column widths are the grid's own unless bound to signals (one way: the callbacks report them).
;;
;;   (grid-view-selection el)  (grid-view-active-cell el): the cell typing edits, (row . column) or #f
;;   (grid-view-editing? el)  (grid-view-draft el)
;;   (grid-view-begin-edit! el [text])  (grid-view-set-draft! el text)  (grid-view-commit! el #:all? b)
;;   (grid-view-cancel-edit! el)  (grid-view-scroll-to! el row col)  (grid-view-top el)  (grid-view-left el)
;;   (grid-view-cell-rect el row col)  (grid-view-visible-rows el)  (grid-view-column-width el col)
;;
;; With #:on-row-add there is one more line under the last row, for a new one (rally #107). To the grid it is a row like
;; the others, one past the source's last, which can be selected alone and typed in; the source is never asked for it.
;;
;; Element style parts ('grid-view): 'gridline (border: the lines between cells), 'heading (the
;; letters and numbers), 'heading-selected (those of the selection), 'header (a header row's cells),
;; 'row-header, 'section, 'selected (selected cells), 'active (the active cell's ring when the grid
;; has no focus; with it, the focus colour), 'editor and 'editor-selection (the cell editor).
;; Accessibility: role 'grid with its row and column counts; the rows in view are 'row nodes holding
;; 'cell nodes (and 'column-header and 'row-header ones), each with its row and column index, the
;; actions 'select and, when editable, 'set-value.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" (only-in "../base/text-words.rkt" word-rule/c) "../tree/element.rkt" "../tree/semantics.rkt" "../mechanisms/input.rkt" "text-drag.rkt"
         "../tree/drag.rkt" "../mechanisms/grid-source.rkt" "../mechanisms/line-editing.rkt" "../paint-kit/scroll-bar.rkt" "../paint-kit/base.rkt"
         (only-in "grid/state.rkt" kept draft-field)
         (only-in "grid/table.rkt" index/c nrows grid-view-text-at grid-view-edit-text-at grid-view-row-label grid-view-takes-text? ncols headings? grid-view-column-width)
         (only-in "grid/geometry.rkt" view-x grid-view-visible-rows grid-view-top grid-view-left grid-view-cell-rect intrinsic shown-rows shown-columns)
         (only-in "grid/scroll.rkt" lay-out grid-view-scroll-to!)
         (only-in "grid/selection.rkt" grid-view-selection grid-view-selected-range current grid-view-active-cell grid-view-select!)
         (only-in "grid/editing.rkt" edit grid-view-editing? grid-view-draft grid-view-begin-edit! grid-view-set-draft! grid-view-cancel-edit! grid-view-commit!)
         (only-in "grid/editor.rkt" line-of) (only-in "grid/drag.rkt" grid-place/c grid-drop grid-drop? make-grid-drop drag-cells drop-of)
         (only-in "grid/pointer.rkt" on-event cursor-at) (only-in "grid/paint.rkt" paint-view) (only-in "grid/semantics.rkt" a11y-rows)
         (only-in "grid/copy.rkt" texts-of can-copy?) (only-in "copy-rows.rkt" copy/c))

(provide grid-view grid-view-type grid-view-style-names grid-place/c
         (contract-out
          [rename make-grid-drop grid-drop
                  (-> #:over (-> drop-event? grid-place/c (or/c #f drop-action/c))
                      #:on-drop (-> drop-event? drop-action/c grid-place/c any)
                      grid-drop?)]
          [grid-drop? (-> any/c boolean?)]
          [grid-view? (-> any/c boolean?)]
          [grid-view-selection (-> grid-view? (or/c #f grid-selection?))]
          [grid-view-selected-range (-> grid-view? (or/c #f grid-range?))]
          [grid-view-active-cell (-> grid-view? (or/c #f (cons/c index/c index/c)))]
          [grid-view-select! (-> grid-view? any/c boolean?)]
          [grid-view-editing? (-> grid-view? boolean?)]
          [grid-view-draft (-> grid-view? (or/c #f string?))]
          [grid-view-begin-edit! (->* (grid-view?) ((or/c #f string?)) boolean?)]
          [grid-view-set-draft! (-> grid-view? string? boolean?)]
          [grid-view-commit! (->* (grid-view?) (#:all? boolean?) boolean?)]
          [grid-view-cancel-edit! (-> grid-view? void?)]
          [grid-view-scroll-to! (-> grid-view? index/c index/c void?)]
          [grid-view-top (-> grid-view? index/c)]
          [grid-view-left (-> grid-view? index/c)]
          [grid-view-text-at (-> grid-view? index/c index/c string?)]
          [grid-view-edit-text-at (-> grid-view? index/c index/c string?)]
          [grid-view-row-label (-> grid-view? index/c string?)]
          [grid-view-takes-text? (-> grid-view? index/c index/c boolean?)]
          [grid-view-visible-rows (-> grid-view? exact-positive-integer?)]
          [grid-view-column-width (-> grid-view? index/c (>/c 0))]
          [grid-view-cell-rect (-> grid-view? index/c index/c (or/c #f rect?))]))

(define-element grid-view
  #:style-names (#:parts (gridline heading heading-selected header row-header section selected active editor editor-selection scroll-bar))
  #:keeps '(kept)
  #:properties (append look-properties
                  (properties [source (vector-grid-source '()) #:undescribed measure paint accessibility #:contract grid-source?]
                              [selection #f paint accessibility #:contract (or/c #f grid-selection?)]
                              [frozen-rows 0 paint accessibility #:contract exact-nonnegative-integer?]
                              [frozen-columns 0 paint accessibility #:contract exact-nonnegative-integer?]
                              [headings? #t measure paint accessibility #:contract boolean?]
                              [row-height #f measure paint accessibility #:contract (or/c #f (>/c 0) 'content (procedure-arity-includes/c 1))]
                              [on-row-resize #f #:contract (or/c #f (takes/c (-> index/c (>/c 0) any)))]
                              [column-width 100 measure paint accessibility #:contract (>/c 0)]
                              [column-widths (hash) measure paint accessibility
                                             #:contract (and/c immutable? (hash/c exact-nonnegative-integer? (>/c 0) #:flat? #t))]
                              [empty #f paint accessibility #:contract (or/c #f string?)]
                              [on-select #f #:event ((lambda (el s) (list (grid-selection-row s) (grid-selection-column s) (grid-selection-end-row s) (grid-selection-end-column s))) selection)
                                         #:contract (or/c #f (takes/c (-> grid-selection? any)))]
                              [on-edit #f #:event #t #:contract (or/c #f (takes/c (-> cell-edit? any)))]
                              [check-edit #f #:contract (or/c #f (takes/c (-> index/c index/c string? (or/c #f string?))))]
                              [choices #f #:contract (or/c #f (takes/c (-> index/c index/c (or/c #f (listof string?)))))]
                              [on-clear #f #:contract (or/c #f (takes/c (-> grid-range? any)))]
                              [on-column-resize #f #:event ((lambda (el column width) (cons column width)) column-widths) #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? (>/c 0) any)))]
                              [on-column-move #f #:contract (or/c #f (takes/c (-> index/c index/c index/c any/c)))]
                              [sorted #f paint accessibility #:contract (or/c #f (cons/c index/c (or/c 'ascending 'descending)))]
                              [on-sort #f accessibility #:event (lambda (el column direction) (cons column direction))    ; as #:sorted takes it
                                       #:contract (or/c #f (takes/c (-> index/c (or/c 'ascending 'descending) any)))]
                              [column-menu #f accessibility #:contract (or/c #f (takes/c (-> index/c (or/c #f list? element?))))]
                              [on-row-add #f measure paint accessibility #:contract (or/c #f (takes/c (-> index/c string? any)))]
                              [on-scroll #f #:contract (or/c #f (takes/c (-> (or/c #f grid-range?) any)))]
                              [copy #t #:undescribed #:contract copy/c]
                              [words 'unicode #:contract word-rule/c]
                              [on-draft #f #:contract (or/c #f (takes/c (-> (or/c #f string?) any)))]
                              [on-key #f #:contract (or/c #f (takes/c (-> key-event? any/c)))]
                              [drag-cells #f #:contract (or/c #f (takes/c (-> (or/c 'cells 'rows 'columns) grid-range? (or/c #f drag?))))]
                              [drop-cells #f #:contract (or/c #f grid-drop?)]))
  #:content 'source
  #:intrinsic intrinsic
  #:layout lay-out
  #:paint paint-view
  #:damage-differences? #t
  #:pans (lambda (el) '(x y))
  #:on-event on-event
  #:drag (lambda (el x y) (or (drag-selection el (line-of el)) (drag-cells el (- x (view-x el)) y)))
  #:drop drop-of
  #:cursor cursor-at
  #:edits (lambda (el)
            (cond [(not (element-enabled? el)) (hasheq)]
                  [(grid-view-editing? el) (field-edits (draft-field (edit el)))]
                  [(current el) (if (property el 'copy) (hasheq 'select-all #t 'copy (can-copy? el)) (hasheq 'select-all #t))]
                  [else (hasheq)]))
  #:focusable? #t
  #:repaint-boundary? #t   ; the first and last rows and columns may show in part
  #:role 'grid
  ;; 'select takes a key as the rows' nodes have them: '(cell r c), or '(row r) for the whole row
  #:semantics (lambda (el)
                (semantics #:role 'grid
                           #:states (if (or (property el 'on-edit) (property el 'on-row-add)) '(multiselectable) '(multiselectable read-only))
                           #:actions (hasheq 'select (lambda (key) (grid-view-select! el key)))
                           #:extras (let ([rs (shown-rows el)] [cs (map car (shown-columns el))] [nothing (and (zero? (nrows el)) (property el 'empty))])
                                      (list* (cons 'row-count (nrows el)) (cons 'column-count (ncols el))
                                            (cons 'visible-row-index (if (pair? rs) (apply min rs) 0))
                                            (cons 'visible-row-count (length rs))
                                            (cons 'visible-column-index (if (pair? cs) (apply min cs) 0))
                                            (cons 'visible-column-count (length cs))
                                             (if nothing (list (cons 'description nothing)) '())))))
  #:rows a11y-rows
  #:row-texts texts-of
  #:active-row (lambda (el)
                 (define s (grid-view-selection el))
                 (and s (list 'cell (grid-selection-row s) (grid-selection-column s)))))
