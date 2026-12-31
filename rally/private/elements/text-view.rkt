#lang racket/base
;; A text of many lines, to read and to edit (layer 4; docs/DESIGN.md section 11, C2, #123 and #148). It shows a
;; document of the text package (rally-text's editor-state), of any size: only the rows in view are laid out and
;; painted. text-flow.rkt lays the text out and text-view-state.rkt says what a key does.
;;
;;   (text-view (text-document "Dear all,") #:grow 1 #:on-change (lambda (document transaction) ...))
;;       #:decorations   a decoration set, a source (text-decoration.rkt), or a list of them, for this view alone; the
;;                       document's own providers are shown in every view of it
;;       #:keymap        keys to commands (text-view-state.rkt); #f, the default: the system's own (keys.rkt)
;;       #:scroll-marks  positions in the text whose lines are marked on the scroll bar, for a match or an error
;;       #:gutter        the gutter's columns, left to right: (list (cons 'numbers 4)), a name and a width in digits
;;       #:on-gutter     (lambda (column line) ...) when a column is clicked at a line, counted from 1 as
;;                       the text package counts them
;;       #:wrap?         #f: rows are as long as their lines, and the view scrolls sideways
;;       #:measure       the widest a row may be, in digits, or #f; the text is then centred
;;       #:pages         a page-setup (mechanisms/page-layout.rkt), and the text is on sheets of that paper, one below another (rally #436), as wide as
;;                       the paper is between its margins: #:wrap?, #:measure and #:gutter have no say then. A point of the paper is one
;;                       pixel. #f, the default: one column as wide as the view
;;       #:pages-across  how many of the sheets are side by side, in rows from the first on, or 'fit: as many as the view has room for (rally #521). 1 is the default
;;       #:on-pages      (lambda (count) ...) once it is known how many pages there are, and when that changes
;;       #:on-margin     (lambda (view) ...) when a text in a margin or at a page's foot is opened, with the text view that edits it, and with #f when that is closed (rally #622)
;;       #:floating      a name -> a floating (tree/floating.rkt), or #f: a picture or an element that stands beside, over or under the text for a character with the property 'floating, a name
;;                       (rally #537). Give another procedure when one of its answers is another. A press on such a picture selects its character
;;       #:lines         how many lines of its font it asks room for, where its height is not given; #f: 100 pixels; 'all: as high as its text is,
;;                       at the width it gets, and higher or lower as the text changes. #:max-height stops that, and the rest is scrolled to (rally #582)
;;       #:zoom          how many times as large the text is shown: its font, and the indents, spaces, tab stops, borders and column widths that a
;;                       rich text says (rally #477). What a program's decorations say is as it says it. Sheets of paper are drawn that many times as large, with all
;;                       that is on them (rally #521)
;;       #:paragraph-space   what is left free between two paragraphs, the first of which asks for a space after it and the second for one before:
;;                       'both, the default, or the 'larger of them, as Word and web pages have it (rally #531)
;;       #:line-after-table?  #f: where the text ends with a table, the empty line behind it does not show, for a view that is only a table (rally #583)
;;       #:read-only?    the caret and the selection work and edits do nothing
;;       #:styled?       #t: what is pasted or dropped keeps its bold, italic, links and so on, where the other program gives
;;                       them (rally #380); else it takes the style of the text around it. The document's own are shown
;;                       either way, and copied as HTML and RTF beside the text. The person styles it too: the commands
;;                       'bold, 'italic and 'paste-plain are in its menu, and what is typed goes on in the style of the text
;;                       it follows (#343). Underline, strike, code, a link and a heading of each level are commands too (#551)
;;       #:typed-properties   the names of the program's own text properties, such as an author's colour, that typed text goes on
;;                       with when the text it follows has them, as it does with bold (rally #363). '(), the default: typed
;;                       text has such a property only inside a range of it
;;       #:words         what a word is to the keys that go or delete by word, to a double click and to the commands (rally #877): 'unicode, the default, as
;;                       Unicode has it, with dictionaries for Chinese, Japanese and Thai; 'programmer, a run of letters, digits, _ and ', for code; or
;;                       a procedure that says whether a character is of a word (base/text-words.rkt)
;;       #:change        the transaction that led to the document given with it, from the application (rally #391): the
;;                       view's places move by its edits, and its selection, if it has one, becomes the view's
;;       #:on-undo       (lambda (command) ...) with 'undo or 'redo, from a key, a menu or a menu bar, for a program that keeps one history of more
;;                       than this text (rally #434): the document's own is then not used. #:can-undo? and #:can-redo? say whether there is
;;                       anything to undo or redo. #f: the document's own history
;;       #:on-selection  (lambda (from to) ...) after the selection changes: the ends of its main range. Also when a command
;;                       switched a style for what is typed next
;;       #:on-scroll     (lambda (position) ...) after another row is the top one: where in the text it starts
;;       #:on-zoom       (lambda (by) ...) when a pinch, or the wheel with Command or Control, asks for text that many times as
;;                       large (behavior.rkt's zoom-behavior): the program changes its #:zoom, or its #:font. What is under
;;                       the pointer stays there. #f: those do not zoom (#384)
;;       #:completions   (lambda (document position) ...) says what could be typed at the caret: a (completions from
;;                       choices) of text-view-state.rkt, or #f. It is asked as the person types a word, and by the command
;;                       'complete, on a thread of its own; an answer for a text or a caret that has changed since
;;                       is dropped. The choices show in a list at the caret, which leaves the keys with the text: only
;;                       Up, Down, Page Up, Page Down, Return, Tab and Escape are the list's while it is open (#352). A choice may run a
;;                       procedure of the view and the place instead of putting text in (#625)
;;       #:overlay       (lambda (g where) ...) draws over the text and what is in it, each time the view is painted, and
;;                       so as it scrolls and as the text changes (#351). (where position) is text-view-position-rect of
;;                       this view and (where from to) its text-view-range-rects. It is cut at the text's column, takes no
;;                       part in layout and gets no input. What it draws may depend on the text and on nothing else:
;;                       to draw something else, give another procedure
;;
;;   (text-view-document el)  (text-view-selection el) -> anchor, caret  (text-view-select! el anchor caret)
;;   (text-view-set-selection! el selection)   several ranges at once, a selection of the text package (rally #355);
;;                                     (text-view-state-selection (text-view-state-of el)) is what is selected now
;;   (text-view-scroll-to! el position)   shows the row that holds position at the top, or as near it as the text's end
;;                                     allows; before the view is first laid out too
;;   (text-view-page-count el)         how many pages the text has, or #f while they are being worked out, which is soon after an edit; and
;;                                     without #:pages
;;   (text-view-page-info el page)     a page-info: the number that page has, its section, and which of the section's pages it is, or #f
;;   (text-view-page-at el position)   the page, from 1, that shows position, or #f; (text-view-scroll-to-page! el page) shows one from its upper edge
;;   (text-view-edit-margin! el 'header page)   opens a page's header or footer, or with 'foot and a name what is at the foot for that, to be edited where it stands (margin.rkt), when it
;;                                     is a margin-text; -> the text view that it is edited in, or #f. A double click does it for a header or a footer, and a click at the foot
;;   (text-view-margin-view el)        that view, or #f while none is open; (text-view-close-margin! el) closes it, as Escape and a press on the text do
;;   (text-view-run! el 'undo)         runs a command, as its key would
;;   (text-view-refusal el 'merge-cells)   why a command is off in the document, an off-because for its button's #:enabled?, or #f
;;   (text-view-styles el)             the styles that all of what is selected has, or that what is typed next will have, as
;;                                     '(bold): for a toolbar. They may be others after on-selection and after on-change
;;   (text-view-dispatch! el tr)       applies a transaction made from text-view-document, as an edit of this view's
;;   (text-view-completions el)        the completions whose list is open at the caret, or #f; (text-view-completion-list el)
;;                                     is that list, a list-view, or #f
;;   (text-view-position-rect el position [affinity])   where the caret would be drawn at a position, in the view's own
;;                                     coordinates, one pixel wide and as high as its row; #f when the position is inside
;;                                     a fold, in a row that is not in view, or the view has not been laid out
;;   (text-view-range-rects el from to)   a rectangle for each piece of each row in view that shows [from, to)
;;   (text-view-position-at el x y)    the position nearest a point of the view, or #f before it is laid out
;;
;; Give the same signal of a document to two views and set it in on-change, and they edit one text, each with its own
;; caret, selection and scroll: a view that is given a document it did not make moves its places by what changed. It works
;; that out from the two texts, as one edit; an application that knows better says so with #:change.
;; Decorations the application has not made anew after an edit move with the text meanwhile.
;; An element in the text (inline-view in text-decoration.rkt) is a child of the view while its row is in view, or while
;; it has the focus. It is made from its inputs when its row first shows, and kept, with its state, when it scrolls away.
;; With a border in its look, as the style class 'field gives it, it is drawn as a box to type in: controls/text-area.rkt.
;; A press on the selection drags its text once it moves (rally #248), and puts the caret there if it does not. Text
;; dropped on the view goes in where the pointer is, as one edit; a text that is only read gives copies and takes none.
;; #:drag and #:drop come first.
;; Typing, deleting, moving and the clipboard act at every caret. Alt with a click adds one, or takes away the one that is
;; there; with a drag it adds a selection; Alt and Shift with a drag select a rectangle from the caret on. What the view
;; tells of one place, on-selection, the completions and the input method's, is of the main one, the last one added.
;; Tab leaves the text, but for a table's cell: there it goes to the next one. A program editor binds it in its keymap.
;;
;; A document whose line breaks say so (rally-text/rich-text.rkt, rally #363) is shown with its paragraphs' attributes and its
;; tables, and edited in place. Give it rich-text-extension among its #:extensions, which keeps a table whole through every
;; edit. Whole cells are copied as a table and pasted cell by cell; with #:styled?, so are those of other programs.
;;
;; This module has the element, its properties and its public names. The rest is in text/, a module for each part, each of which requires only
;; those before it: state, document, column, edge-lines, sheets, geometry, edges, floats, bar, completions, change, scroll, inlines, drag, keys, pointer, paint, semantics; margin, before inlines. The rows in view
;; are a placement (mechanisms/placed-text.rkt), made by the scroll in geometry.rkt; whatever is drawn, hit or told of is asked of that.
(require "../base/contract.rkt" (only-in "../tree/action.rkt" off-because?) "../base/geom.rkt" "../base/text-lib.rkt" (only-in "../base/text-words.rkt" word-rule/c) "../drawing/gfx.rkt" "../tree/element.rkt" "../tree/floating.rkt" "../tree/text-decoration.rkt"
         "../mechanisms/text-view-state.rkt" "../mechanisms/page-layout.rkt" (only-in "../mechanisms/text-flow.rkt" flow-afresh) "../drawing/look.rkt" "../drawing/text-layout.rkt" "../paint-kit/base.rkt"
         "text/state.rkt" (only-in "text/document.rkt" carry-edits! text-document) (prefix-in as: (only-in "text/document.rkt" text-view-document text-view-state-of text-view-selection))
         (only-in "text/geometry.rkt" boxed? text-view-position-rect text-view-range-rects text-view-position-at)
         (only-in "text/completions.rkt" text-view-completions text-view-completion-list completion-chosen)
         (only-in "text/change.rkt" watch-document! dispatch! text-view-styles text-view-refusal text-view-scroll-to! text-view-select! text-view-set-selection! text-view-run! set-view!)
         (only-in "text/column.rkt" paper flow-of) (only-in "text/sheets.rkt" page-of pages-of state-at-page) (only-in "text/state.rkt" laid-out?)
         (only-in "text/scroll.rkt" pans) (only-in "text/inlines.rkt" natural-size lay-out as-high-as-text?) (only-in "text/drag.rkt" drag-of drop-of)
         (only-in "text/margin.rkt" edit-margin! close-margin! text-view-margin-view) (only-in "text/keys.rkt" own-menu edits-of) (only-in "text/pointer.rkt" on-event cursor) (only-in "text/paint.rkt" paint paint-overlay)
         (only-in "text/semantics.rkt" shown-nodes text-view-semantics))
(define position/c exact-nonnegative-integer?)
(provide text-view text-view-type text-view-style-names
         (contract-out
          [text-view? (-> any/c boolean?)]
          [text-document (->* () (string? #:extensions list?) editor-state?)]
          [text-view-document (-> text-view? editor-state?)]
          [text-view-state-of (-> text-view? text-view-state?)]
          [text-view-selection (-> text-view? (values position/c position/c))]
          [text-view-select! (-> text-view? position/c position/c any)]
          [text-view-set-selection! (-> text-view? selection? any)]
          [text-view-scroll-to! (-> text-view? position/c any)]
          [text-view-page-count (-> text-view? (or/c #f exact-positive-integer?))]
          [text-view-measure-pages! (-> text-view? (-> any/c) (real-in 0 1))]
          [text-view-page-at (-> text-view? position/c (or/c #f exact-positive-integer?))]
          [text-view-page-info (-> text-view? exact-positive-integer? (or/c #f page-info?))]
          [text-view-page-setup (-> text-view? exact-positive-integer? page-setup?)]
          [text-view-scroll-to-page! (-> text-view? exact-positive-integer? any)]
          [text-view-edit-margin! (-> text-view? (or/c 'header 'footer 'foot) any/c (or/c #f text-view?))]
          [text-view-margin-view (-> text-view? (or/c #f text-view?))]
          [text-view-close-margin! (-> text-view? any)]
          [text-view-dispatch! (-> text-view? transaction? any)]
          [text-view-styles (-> text-view? (listof symbol?))]
          [text-view-refusal (-> text-view? symbol? (or/c #f off-because?))]
          [text-view-run! (-> text-view? (or/c symbol? procedure?) boolean?)]
          [text-view-position-rect (->* (text-view? position/c) (affinity/c) (or/c #f rect?))]
          [text-view-range-rects (-> text-view? position/c position/c (listof rect?))]
          [text-view-position-at (-> text-view? real? real? (or/c #f position/c))]
          [text-view-completions (-> text-view? (or/c #f completions?))]
          [text-view-completion-list (-> text-view? (or/c #f element?))]))

;; Once a program has asked for the document or the place in it, the view hears of the next one as it is set.
(define (text-view-document el) (watch-document! el) (as:text-view-document el))
(define (text-view-state-of el) (watch-document! el) (as:text-view-state-of el))
(define (text-view-selection el) (watch-document! el) (as:text-view-selection el))
(define (text-view-dispatch! el tr) (dispatch! el tr))
(define (in-pages? el) (watch-document! el) (and (paper el) (laid-out? el)))
(define (text-view-page-count el)
  (define p (and (in-pages? el) (pages-of el (flow-of el))))
  (and p (paged-known? p) (paged-count p)))
;; Works out pages until enough? says so, and answers how much of the text they hold: 1 once all are known.
(define (text-view-measure-pages! el enough?)
  (define f (flow-of el))
  (define p (pages-of el f))
  (define all? (paged-measure! p (flow-afresh f) enough?))
  (invalidate! el '(paint accessibility))
  (define-values (_n at) (paged-reached p))
  (if all? 1 (/ (or at 0) (add1 (editor-state-length (as:text-view-document el))))))
(define (text-view-page-at el pos)
  (cond
    [(in-pages? el)
     (define (reached) (let-values ([(n _pos) (paged-reached (pages-of el (flow-of el)))]) n))
     (define before (reached))
     (define page (page-of el (min pos (editor-state-length (as:text-view-document el))) 'after))
     ;; what was found out for it is news to the scroll bar and to a footer that says the count
     (unless (= before (reached)) (invalidate! el '(paint accessibility)))
     (add1 page)]
    [else #f]))
;; What page `page` is, from 1, or #f when there are fewer or the view has none. It works out those before it.
(define (text-view-page-info el page)
  (cond
    [(in-pages? el)
     (define f (flow-of el)) (define p (pages-of el f))
     (define (reached) (let-values ([(n _pos) (paged-reached p)]) n))
     (define before (reached))
     (define there? (paged-page! p f (sub1 page)))
     (unless (= before (reached)) (invalidate! el '(paint accessibility)))
     (and there? (paged-info p (sub1 page)))]
    [else #f]))
(define (text-view-page-setup el page) (paged-page-setup (pages-of el (flow-of el)) (sub1 page)))   ; of one that is known
(define (text-view-scroll-to-page! el page)
  (when (in-pages? el) (set-view! el #:reveal? #f (state-at-page el (as:text-view-state-of el) (sub1 page)))))

(define (text-view-edit-margin! el side where)
  (unless (or (eq? side 'foot) (exact-positive-integer? where)) (raise-argument-error 'text-view-edit-margin! "exact-positive-integer?" where))
  (watch-document! el)
  (edit-margin! el side where))
(define (text-view-close-margin! el) (close-margin! el))

(define-element text-view
  #:style-names (#:parts (selection scroll-bar table-line table-guide page desk))
  #:keeps (list 'document 'view carry-edits!)
  #:properties (append look-properties
                (properties [document (text-document) #:undescribed arrange paint accessibility #:contract editor-state?]
                            [decorations '() #:undescribed arrange paint accessibility #:contract (or/c decoration-source/c (listof decoration-source/c))]
                            [keymap #f #:undescribed #:contract (or/c #f text-keymap/c)]
                            [context-menu own-menu #:undescribed #:contract (or/c #f list? (takes/c (-> (or/c #f list? element?))) (takes/c (-> element? (or/c #f list? element?))))]
                            [gutter '() #:undescribed arrange paint #:contract (listof (cons/c symbol? (>/c 0)))]
                            [scroll-marks '() paint #:contract (listof exact-nonnegative-integer?)]
                            [wrap? #t arrange paint #:contract boolean?] [lines #f measure #:contract (or/c #f 'all exact-positive-integer?)] [measure #f arrange paint #:contract (or/c #f (>/c 0))]
                            [pages #f #:undescribed arrange paint accessibility #:contract (or/c #f page-setup?)]
                            [pages-across 1 #:undescribed arrange paint accessibility #:contract (or/c exact-positive-integer? 'fit)]
                            [floating #f #:undescribed arrange paint accessibility #:contract (or/c #f (takes/c (-> any/c (or/c #f floating?))))]
                            [zoom 1 #:undescribed arrange paint accessibility #:contract (and/c rational? (>/c 0))]
                            [line-spacing 1.25 arrange paint #:contract (>=/c 1)] [paragraph-space 'both #:undescribed arrange paint accessibility #:contract (or/c 'both 'larger)]
                            [line-after-table? #t #:undescribed arrange paint accessibility #:contract boolean?] [read-only? #f accessibility #:contract boolean?] [styled? #f #:contract boolean?]
                            [typed-properties '() #:contract list?]
                            [words 'unicode #:contract word-rule/c]
                            [change #f #:undescribed #:contract (or/c #f transaction?)]
                            [on-change #f #:contract (or/c #f (takes/c (-> editor-state? transaction? any)))]
                            [on-undo #f #:event #t #:contract (or/c #f (takes/c (-> (or/c 'undo 'redo) any)))]
                            [can-undo? #t #:contract boolean?] [can-redo? #t #:contract boolean?]
                            [on-selection #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? exact-nonnegative-integer? any)))]
                            [on-scroll #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))]
                            [on-pages #f #:contract (or/c #f (takes/c (-> exact-positive-integer? any)))]
                            [on-margin #f #:contract (or/c #f (takes/c (-> (or/c #f element?) any)))]
                            [on-zoom #f #:contract (or/c #f (takes/c (-> (and/c real? positive?) any)))]
                            [on-gutter #f #:contract (or/c #f (takes/c (-> symbol? exact-positive-integer? any)))]
                            [completions #f accessibility #:contract (or/c #f (takes/c (-> editor-state? exact-nonnegative-integer? any/c)))]
                            [overlay #f paint #:contract (or/c #f (takes/c (-> gfx? procedure? any)))]))
  #:content 'document
  #:intrinsic natural-size
  #:layout lay-out
  #:paint paint
  #:paint-over paint-overlay
  #:on-event on-event
  #:pans pans
  #:edits edits-of
  #:drag drag-of
  #:drop drop-of
  #:cursor cursor
  #:focusable? #t
  #:relayout-boundary? (lambda (el) (not (as-high-as-text? el)))
  #:repaint-boundary? #t
  #:damage-differences? #t
  #:overflow (lambda (el) (if (and (boxed? el) (typing? el)) (ring-reach el) 0))   ; the ring
  #:role 'text-input
  #:semantics text-view-semantics
  #:rows shown-nodes
  ;; the choice in the list at the caret is what a screen reader is on, though the keys stay with the text
  #:active-row completion-chosen)
