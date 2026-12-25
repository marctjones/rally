#lang racket/base
;; A text of many lines, to read and to edit (layer 4; docs/DESIGN.md section 11, C2, #123 and #148). It shows a
;; document of the text package (rally-text's editor-state), of any size: only the rows in view are laid out and
;; painted. The element is thin: text-flow.rkt places the text and text-view-state.rkt says what a key does; this
;; module keeps the current values, paints them and applies what a command returns.
;;
;;   (text-view (text-document "Dear all,") #:grow 1 #:on-change (lambda (document transaction) ...))
;;       #:decorations   a decoration set, a source (text-decoration.rkt), or a list of them, for this view alone; the
;;                       document's own providers are shown in every view of it
;;       #:keymap        keys to commands (text-view-state.rkt); #f, the default: the system's own (keys.rkt)
;;       #:gutter        the gutter's columns, left to right: (list (cons 'numbers 4)), a name and a width in digits
;;       #:on-gutter     (lambda (column line) ...) when a column is clicked at a line, counted from 1 as
;;                       the text package counts them
;;       #:wrap?         #f: rows are as long as their lines, and the view scrolls sideways
;;       #:measure       the widest a row may be, in digits, or #f; the text is then centred
;;       #:lines         how many lines of its font it asks room for, where its height is not given; #f: 100 pixels
;;       #:read-only?    the caret and the selection work and edits do nothing
;;       #:styled?       #t: what is pasted or dropped keeps its bold, italic, links and so on, where the other program gives
;;                       them (rally #380); else it takes the style of the text around it. The document's own are shown
;;                       either way, and copied as HTML and RTF beside the text. The person styles it too: the commands
;;                       'bold, 'italic and 'paste-plain are in its menu, and what is typed goes on in the style of the text
;;                       it follows (#343)
;;       #:typed-properties   the names of the program's own text properties, such as an author's colour, that typed text goes on
;;                       with when the text it follows has them, as it does with bold (rally #363). '(), the default: typed
;;                       text has such a property only inside a range of it
;;       #:change        the transaction that led to the document given with it, from the application (rally #391): the
;;                       view's places move by its edits, and its selection, if it has one, becomes the view's
;;       #:on-selection  (lambda (from to) ...) after the selection changes: the ends of its main range. Also when a command
;;                       switched a style for what is typed next
;;       #:on-scroll     (lambda (position) ...) after another row is the top one: where in the text it starts
;;       #:on-zoom       (lambda (by) ...) when a pinch, or the wheel with Command or Control, asks for text that many times as
;;                       large (behavior.rkt's zoom-behavior): the program changes its #:font. What is under the pointer
;;                       stays there. #f: those do not zoom (#384)
;;       #:completions   (lambda (document position) ...) says what could be typed at the caret: a (completions from
;;                       choices) of text-view-state.rkt, or #f. It is asked as the person types a word, and by the command
;;                       'complete, on a thread of its own; an answer for a text or a caret that has changed since
;;                       is dropped. The choices show in a list at the caret, which leaves the keys with the text: only
;;                       Up, Down, Page Up, Page Down, Return, Tab and Escape are the list's while it is open (#352)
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
;;   (text-view-run! el 'undo)         runs a command, as its key would
;;   (text-view-refusal el 'merge-cells)   why a command is off in the document, for a button that says so, or #f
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
;; edit. Whole cells are copied as a table and pasted cell by cell; with #:styled?, so are those of other programs. Rows stand one below another, and a table's row has the lines of its cells side by side (text-flow.rkt), so
;; everything here that is about letters asks for lines (lines-in-view) and what scrolls asks for rows.
(require racket/contract/base racket/list racket/math racket/string
         "../tree/signal.rkt" "../tree/invoker.rkt" "../mechanisms/item-source.rkt" "list-view.rkt"
         "../drawing/color.rkt" "../base/geom.rkt" "../drawing/gfx.rkt" "../drawing/look.rkt" "../tree/element.rkt" "../mechanisms/layout.rkt" "../tree/semantics.rkt" "../mechanisms/accessibility.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt" (only-in "../tree/keys.rkt" default-text-keymap) (only-in "../mechanisms/edit-menu.rkt" edit-menu edit-commands) (only-in "../tree/action.rkt" action) (only-in "../mechanisms/menu-bar.rkt" menu-separator) "../base/text-lib.rkt" (only-in "../base/rich-text.rkt" text-table-cell-from text-table-cell-to text-table-cell-row text-table-cell-column text-table-cell-row-span text-table-cell-column-span text-table-from text-table-rows text-table-column-count state-merged-cells styled-text->string) (only-in "../base/words.rkt" word)
         "../mechanisms/text-flow.rkt" "../mechanisms/flow-heights.rkt" "../drawing/text-layout.rkt" "../tree/text-decoration.rkt" "../drawing/text-style.rkt" "../mechanisms/text-view-state.rkt"
         "../paint-kit/base.rkt" "../runtime/behavior.rkt" "../paint-kit/scroll-bar.rkt" "paste.rkt" "text-drag.rkt" "../tree/drag.rkt")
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
          [text-view-dispatch! (-> text-view? transaction? any)]
          [text-view-styles (-> text-view? (listof symbol?))]
          [text-view-refusal (-> text-view? symbol? (or/c #f string?))]
          [text-view-run! (-> text-view? (or/c symbol? procedure?) boolean?)]
          [text-view-position-rect (->* (text-view? position/c) (affinity/c) (or/c #f rect?))]
          [text-view-range-rects (-> text-view? position/c position/c (listof rect?))]
          [text-view-position-at (-> text-view? real? real? (or/c #f position/c))]
          [text-view-completions (-> text-view? (or/c #f completions?))]
          [text-view-completion-list (-> text-view? (or/c #f element?))]))

(define pad 4)
;; A view with a border is a box to type in, with the box and the text at the same places as a text field's.
(define (boxed? el) (and (look-ref (element-look el) 'border #f) #t))
(define (pad-x el) (if (boxed? el) box-pad-x 8))
(define column-gap 8)
(define bar-width 8)
(define hold-step scroll-hold-step)   ; ms between the steps of a selection held past the edge, as a held bar's

(define (text-document [text ""] #:extensions [extensions '()])
  ;; a history among the extensions, with queues or a limit of its own, takes the place of the usual one
  (define history? (for/or ([e (in-list (flatten extensions))]) (and (state-field? e) (eq? (state-field-name e) 'history))))
  (make-editor-state text #:extensions (if history? extensions (cons (history-extension) extensions))))

;; ---- what the element keeps -------------------------------------------------------------------------

(define (ref el key [default #f]) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))

;; The document shown. When the property holds one this view did not make, the view's places move by what changed: what
;; #:change says, when it leads from the text held to the one given, and else what the two texts show.
(define (text-view-document el)
  (unless (ref el 'watching?)
    (put! el 'watching? #t)
    (watch-properties! el '(document change) (lambda () (take-change! el))))
  (define given (property el 'document))
  (define held (ref el 'document))
  (cond
    [(eq? given held) held]
    [(not held)
     (put! el 'document given)
     (put! el 'taken (property el 'change))   ; it led to the first document: there is nothing to move
     given]
    [(change-between el held given)
     => (lambda (tr)
          (put! el 'document given)
          (put! el 'taken tr)
          (moved! el (transaction-changes tr))
          (define sel (transaction-selection tr))
          (when sel
            (put! el 'view (view-selecting (view el) sel 'before))
            (put! el 'unsettled? 'reveal))
          given)]
    [else
     (put! el 'document given)
     (define a (editor-state-text held)) (define b (editor-state-text given))
     (unless (eq? a b) (moved! el (changes-between a b)))
     given]))
;; The property's transaction when it leads from held to given, else #f. 'taken, in the element's data, is the last one
;; that did: it is used once.
(define (change-between el held given)
  (define tr (property el 'change))
  (and tr (not (eq? tr (ref el 'taken)))
       (same-text? (editor-state-text (transaction-start tr)) (editor-state-text held))
       (same-text? (changes-apply (transaction-changes tr) (editor-state-text held)) (editor-state-text given))
       tr))
;; After the document or the change was set. The two arrive one after the other, so this does nothing until they fit
;; together; and several changes in one turn are each taken as they come, before the view is next laid out.
(define (take-change! el)
  (define held (ref el 'document)) (define given (property el 'document))
  (define tr (and held (not (eq? given held)) (change-between el held given)))
  (when tr
    (define before (view el))
    (text-view-document el)
    (when (transaction-selection tr)
      (define after (view el))
      (put! el 'view (struct-copy text-view-state before
                                  [selection (selection-within (text-view-state-selection before) (editor-state-length given))]))
      (set-view! el after)
      ;; again once it is laid out, since decorations that are still to arrive may move the rows
      (put! el 'unsettled? 'reveal))))
;; The state with sel selected, and nothing being composed.
(define (view-selecting s sel affinity)
  (struct-copy text-view-state (view-ranges s (selection-ranges sel) (selection-main-index sel) affinity) [preedit #f]))
(define (moved! el c)
  (heights-moved! el c)
  (put! el 'view (view-map (view el) c))
  (define g (ref el 'dragged))
  (when g
    (define (to p side) (changes-map-pos c p #:side side))
    (put! el 'dragged (struct-copy dragged g [from (to (dragged-from g) 'after)] [to (to (dragged-to g) 'before)])))
  (define s (ref el 'sources))
  (when s (put! el 'sources (cons (car s) (map-sources (cdr s) c)))))
(define (map-sources sources c) (for/list ([s (in-list sources)]) (if (decoration-set? s) (decoration-set-map s c) s)))

(define (view el) (ref el 'view initial-text-view-state))
(define (text-view-state-of el) (text-view-document el) (view el))
;; Whether one range is all of the selection; its ranges, and those of them that are not empty as (cons from to).
(define (ranges-of s) (selection-ranges (text-view-state-selection s)))
(define (one-range? s) (null? (cdr (ranges-of s))))
(define (selected-spans s) (for/list ([r (in-list (ranges-of s))] #:unless (sel-range-empty? r)) (cons (sel-range-from r) (sel-range-to r))))
;; Where the caret is when it is all there is of the selection, else #f.
(define (lone-caret s) (and (one-range? s) (= (text-view-state-anchor s) (text-view-state-caret s)) (text-view-state-caret s)))
(define (same-selection? a b) (equal? (text-view-state-selection a) (text-view-state-selection b)))
;; The selection held to a text of n characters.
(define (selection-within sel n)
  (if (selection-length-ok? sel n) sel (selection-update sel (lambda (r _i) (sel-range (min n (sel-range-anchor r)) (min n (sel-range-head r)))))))
(define (text-view-selection el) (let ([s (text-view-state-of el)]) (values (text-view-state-anchor s) (text-view-state-caret s))))

;; The view's own sources, as given or as moved by the edits since.
(define (sources el)
  (define given (property el 'decorations))
  (define held (ref el 'sources))
  (cond [(and held (eq? (car held) given)) (cdr held)]
        [else (define s (if (list? given) given (list given))) (put! el 'sources (cons given s)) s]))

;; ---- geometry -------------------------------------------------------------------------------------

(define (font el) (look-ref (element-look el) 'font))
(define (digit el) (let-values ([(w _h) (text-size "0" (font el))]) w))
(define (gutter-width el)
  (for/sum ([c (in-list (property el 'gutter))]) (+ (ceiling (* (cdr c) (digit el))) column-gap)))
(define (view-width el) (let ([s (ref el 'laying)]) (if s (size-w s) (rect-w (element-bounds el)))))
(define (full-height el) (let ([s (ref el 'laying)]) (if s (size-h s) (rect-h (element-bounds el)))))
(define (view-height el) (max 1 (- (full-height el) (* 2 pad))))
;; The scroll bar is down the right side, or under direction 'rtl the left, where the gutter starts after it.
(define (bar-left? el) (eq? (property el 'direction) 'rtl))
(define (gutter-left el) (+ (pad-x el) (if (bar-left? el) bar-width 0)))
;; (values x width): where the text's column starts, and how wide it is
(define (text-column el)
  (define left (+ (gutter-left el) (gutter-width el)))
  (define room (max 20 (- (view-width el) left (pad-x el) (if (bar-left? el) 0 bar-width))))
  (define most (and (property el 'measure) (* (property el 'measure) (digit el))))
  (if (and most (< most room)) (values (+ left (floor (/ (- room most) 2))) most) (values left room)))

;; The document as shown: with an input method's composition in place of the selection. -> flow, state to draw.
(define (shown el)
  (define d (text-view-document el)) (define s (view el))
  (define-values (_x w) (text-column el))
  (define look (element-look el))
  (define sel-ink (look-ref (element-look el 'selection) 'foreground #f))
  ;; what is selected, where its ink is another than the text's
  (define inked (if (and (active? el) (not (equal? sel-ink (look-ref look 'foreground)))) (selected-spans s) '()))
  (define key (list (text-view-document el) (text-view-state-preedit s) (and (text-view-state-preedit s) (view-selection-from s)) (and (pair? inked) (cons sel-ink inked))
                    (sources el) w (property el 'wrap?) (property el 'line-spacing) (font el) (look-ref look 'foreground) (element-theme el) (ref el 'sizes 0)))
  (define memo (ref el 'flow))
  (cond
    [(and memo (= (length key) (length (car memo))) (andmap same? key (car memo))) (values (cadr memo) (cddr memo))]
    [else
     (define own (map cdr (state-decorations d)))
     (define p (text-view-state-preedit s))
     (define from (view-selection-from s))
     (define c (and p (changes-single (editor-state-length d) from (view-selection-to s) (preedit-text p))))
     (define all (append own (sources el)))
     ;; the composition stands in place of the main range, so that one has no ink
     (define ink
       (let ([these (if p (filter (lambda (span) (not (= (car span) from))) inked) inked)])
         (if (null? these) '()
             (list (decoration-set (for/list ([span (in-list these)]) (style-range (car span) (cdr span) (text-style #:color sel-ink) #:priority 1001)))))))
     (define properties (if c (property-set-map (editor-state-properties d) c) (editor-state-properties d)))
     (define extra
       (append (if (= 0 (property-set-count properties)) '() (list (styled-text-source properties) (paragraph-source properties)))
               (if (and p (not (string=? (preedit-text p) "")))
                   (list (decoration-set (list (style-range from (+ from (string-length (preedit-text p))) 'composition #:priority 1000)))) '())
               (if c (map-sources ink c) ink)))
     (define f
       (make-text-flow (if c (changes-apply c (editor-state-text d)) (editor-state-text d))
                       #:theme (element-theme el) #:font (font el) #:ink (look-ref look 'foreground)
                       #:width (and (property el 'wrap?) w) #:spacing (property el 'line-spacing)
                       #:sources (append (if c (map-sources all c) all) extra) #:properties properties
                       #:view-size (lambda (v) (known-size el v))
                       #:cache (or (ref el 'cache) (let ([k (make-flow-cache)]) (put! el 'cache k) k))))
     (define state (if p (view-composing (view-map s c) (+ from (min (preedit-start p) (string-length (preedit-text p))))) s))
     (put! el 'flow (cons key (cons f (and p state))))
     (values f (and p state))]))
;; A width may come as 300 from one side and as 300.0 from the other.
(define (same? a b) (or (eq? a b) (if (and (number? a) (number? b)) (= a b) (and (pair? a) (equal? a b)))))
(define (flow-of el) (let-values ([(f _s) (shown el)]) f))

;; ---- changing what is shown -------------------------------------------------------------------------

(define (context el #:extend? [extend? #f] #:time [time (current-inexact-milliseconds)])
  (define f (flow-of el))
  (define row (flow-row-line-height (flow-place-line (flow-place-at f (text-view-state-top (view el))))))
  ;; an edit starts where a caret can be, also after a program's edit moved this one
  (view-context (text-view-document el) (settled el (view el)) f (max 1 (sub1 (exact-floor (/ (view-height el) (max 1 row))))) extend? time (property el 'styled?) (property el 'typed-properties)))
(define (text-view-styles el) (view-context-styles (context el)))
(define (text-view-refusal el command) (command-refusal (text-view-document el) command))

;; A new state, with the caret in sight unless only the scroll changed.
(define (set-view! el s0 #:reveal? [reveal? #t] #:edit? [edit? #f])
  (define old (view el))
  (define s (settled el s0))
  (unless (or edit? (and (same-selection? old s) (eq? (text-view-state-preedit old) (text-view-state-preedit s))))
    (close-completions! el))
  (put! el 'view s)
  (put! el 'revealed? reveal?)
  (put! el 'unsettled? (and reveal? (not (laid-out? el)) 'reveal))   ; with no size yet, there is no telling what is in sight
  (when (and reveal? (laid-out? el)) (reveal! el))
  (invalidate! el '(arrange paint accessibility))
  (unless (and (same-selection? old s) (equal? (text-view-state-switched old) (text-view-state-switched s)))
    (run-callback! el 'on-selection (view-selection-from s) (view-selection-to s)))
  (report-scroll! el))

;; s with its selection where there can be one in a rich text; any other text has a caret everywhere. While an input method
;; composes the caret stays: the flow then has more text than the document.
(define (settled el s)
  (cond
    [(or (text-view-state-preedit s) (= 0 (property-set-count (editor-state-properties (text-view-document el))))) s]
    [else (put! el 'view s) (view-settle s (flow-of el))]))

;; Tells the application where the top row starts, when that is not what it was last told. Before the first layout the
;; view has no rows to speak of, and what it said would replace the place about to be restored.
(define (laid-out? el) (not (rect-empty? (element-bounds el))))
(define (report-scroll! el)
  (define top (text-view-state-top (view el)))
  (when (and (laid-out? el) (not (= top (ref el 'reported 0))))
    (put! el 'reported top)
    (run-callback! el 'on-scroll top)))
(define (text-view-scroll-to! el position)
  (define top (min position (editor-state-length (text-view-document el))))
  (define s (struct-copy text-view-state (view el) [top top] [offset 0]))
  (cond
    [(laid-out? el) (set-view! el #:reveal? #f (view-scroll s (flow-of el) 0 (view-height el)))]
    [else (put! el 'view s) (put! el 'reported top) (put! el 'revealed? #f) (put! el 'unsettled? #t)]))
;; Before the view had a size: a caret to show ('reveal), or a place to scroll to, held to a row's start and to the
;; text's end. Done now that it has one.
(define (settle-scroll! el)
  (text-view-document el)   ; a change that comes with it may have a caret to show
  (define what (ref el 'unsettled?))
  (when what
    (put! el 'unsettled? #f)
    (if (eq? what 'reveal) (reveal! el) (put! el 'view (view-scroll (view el) (flow-of el) 0 (view-height el))))))

(define (reveal! el)
  (define s (view el))
  (define-values (f drawn) (shown el))
  (define-values (_x w) (text-column el))
  (define r (view-reveal (or drawn s) f (view-height el) (and (not (property el 'wrap?)) w)))
  (put! el 'view (struct-copy text-view-state s [top (min (text-view-state-top r) (editor-state-length (text-view-document el)))]
                              [offset (text-view-state-offset r)] [scroll-x (text-view-state-scroll-x r)])))

(define (dispatch! el tr)
  (unless (property el 'read-only?)
    (define-values (new tr*) (state-dispatch/filtered (transaction-start tr) tr))
    (when new
      (define before (view el))
      (define old-sources (ref el 'sources))
      (define old-dragged (ref el 'dragged))
      (define c (transaction-changes tr*))
      (moved! el c)
      (put! el 'document new)
      ;; An edit that says where the caret goes puts it there, in sight. Any other, a program's for one, leaves this
      ;; view's caret and scroll with their characters: the document's own selection is not where this view's is.
      (define sel (transaction-selection tr*))
      (define s (if sel
                    (view-selecting (view el) sel (if (transaction-doc-changed? tr*) 'before 'after))
                    (view el)))
      (put! el 'view s)
      ;; the application hears of it before the caret is revealed, since new decorations may move the rows
      (set-uncontrolled! el 'document new)
      (run-callback! el 'on-change new tr*)
      ;; What it stored may be another document than the edit made (#390). With the edit's text, the edit stands; with the
      ;; text from before it, it was refused, and the view is as it was; with any other, the caret is where
      ;; text-view-document's look at it has moved it.
      (define text-now (editor-state-text (text-view-document el)))
      (define outcome
        (cond [(same-text? text-now (editor-state-text new)) 'taken]
              [(same-text? text-now (editor-state-text (transaction-start tr*))) 'refused]
              [else 'changed]))
      (define next
        (case outcome
          [(taken) s]
          [(refused)
           (put! el 'sources old-sources)
           (put! el 'dragged old-dragged)
           (if sel (struct-copy text-view-state before [preedit #f]) before)]
          [else (view el)]))
      (put! el 'view (struct-copy text-view-state before
                                  [selection (selection-within (text-view-state-selection before) (rope-length text-now))]))
      (set-view! el next #:reveal? (and sel (not (eq? outcome 'refused))) #:edit? #t)
      (unless (eq? outcome 'refused) (completions-after-edit! el tr*)))))
(define (same-text? a b) (or (eq? a b) (and (= (rope-length a) (rope-length b)) (changes-empty? (changes-between a b)))))

(define (text-view-dispatch! el tr) (dispatch! el tr))
(define (text-view-select! el anchor caret)
  (define n (editor-state-length (text-view-document el)))
  (set-view! el (view-move (view-move (view el) (min anchor n)) (min caret n) 'after #:extend? #t)))
(define (text-view-set-selection! el selection)
  (define sel (selection-within selection (editor-state-length (text-view-document el))))
  (set-view! el (view-ranges (view el) (selection-ranges sel) (selection-main-index sel) 'after)))

;; Applies what a command returned: #f when the key was not for it.
(define (perform! el r)
  (cond [(text-view-state? r) (set-view! el r) #t]
        ;; a text that is only read gets no row more, so Tab leaves it from a table's last cell
        [(and (transaction? r) (property el 'read-only?) (eq? (transaction-annotation r user-event-annotation) 'table-row)) #f]
        [(transaction? r) (dispatch! el r) #t]
        [(eq? r 'paste-plain) (paste-clipboard! el (lambda (t) (dispatch! el (view-paste (context el) (line-breaks-of t))))) #t]
        [(eq? r 'paste)
         (define (put-in! t) (dispatch! el (view-paste (context el) (line-breaks-of t))))
         (if (property el 'styled?) (paste-styled-clipboard! el put-in! #:rich? (rich-document? el)) (paste-clipboard! el put-in!))
         #t]
        [(eq? r 'complete) (and (property el 'completions) (begin (ask-completions! el) #t))]
        [else (and r #t)]))
(define (rich-document? el) (and (state-merged-cells (text-view-document el)) #t))
(define (line-breaks-of t) (if (string? t) (regexp-replace* #rx"\r\n?" t "\n") t))   ; a styled text has these already
(define (text-view-run! el command)
  (define proc (if (symbol? command)
                   (hash-ref text-commands command (lambda () (raise-argument-error 'text-view-run! "the name of a text command" command)))
                   command))
  (perform! el (proc (context el))))

;; ---- input ----------------------------------------------------------------------------------------

;; It has the focus, or the menu that has it opened here.
(define (active? el) (or (has-state? el 'focused) (has-state? el 'menu)))
(define (typing? el) (and (active? el) (element-enabled? el)))
;; Its own menu: the editing commands of its keymap, and of a text that is only read those that leave it as it is.
(define (own-menu el)
  (define keymap (keymap-of el))
  (define has (hash-values keymap))
  (define (bound commands) (filter (lambda (c) (memq c has)) commands))
  (append (edit-menu #:keymap keymap #:commands (bound (if (property el 'read-only?) '(copy select-all) edit-commands)))
          (if (and (property el 'styled?) (not (property el 'read-only?))) (style-menu el keymap (bound '(paste-plain bold italic))) '())))
;; What a text that the person may style has besides, after a line.
(define (style-menu el keymap commands)
  (define on (text-view-styles el))
  (define items
    (for/list ([c (in-list commands)])
      (action c (word c) #:keys (for/first ([(k v) (in-hash keymap)] #:when (eq? v c)) (list k))
              #:checked? (if (eq? c 'paste-plain) 'none (and (memq c on) #t))
              #:run (lambda () (text-view-run! el c)))))
  (if (null? items) '() (cons menu-separator items)))
(define (keymap-of el) (or (property el 'keymap) (default-text-keymap)))
(define (on-key el e)
  (define key (key-event-key e)) (define mods (key-event-mods e))
  (define-values (command extend?) (key->command (keymap-of el) key mods))
  (define ch (and (char? key) key))
  (cond
    [(completion-key! el e) #t]
    [(and command (perform! el (command (context el #:extend? extend? #:time (event-time e))))) #t]
    [(and ch (not (char-iso-control? ch)) (not (memq 'control mods)) (not (memq 'meta mods)))
     (dispatch! el (view-replace (context el #:time (event-time e)) (string ch)))
     #t]
    [else #f]))

;; Those, each with whether there is anything for it to do now.
(define (edits-of el)
  (define d (text-view-document el)) (define s (view el))
  (define selected? (pair? (selected-spans s)))
  (define writable? (not (property el 'read-only?)))
  (define h (with-handlers ([exn:fail:contract? (lambda (e) #f)]) (state-history d)))   ; a document may keep none
  (define ready (hasheq 'copy selected? 'cut (and selected? writable?) 'paste writable? 'select-all (positive? (editor-state-length d))
                        'undo (and h writable? (history-can-undo? h)) 'redo (and h writable? (history-can-redo? h))))
  (if (and (element-enabled? el) (not (focus-inside? el)))
      (for/hasheq ([c (in-hash-values (keymap-of el))] #:when (hash-has-key? ready c)) (values c (hash-ref ready c)))
      (hasheq)))
;; An editing command from a menu is the view's when its keymap has that command: an application that keeps, say,
;; an undo of its own takes 'undo out of the keymap, and its menu's Undo is then its own too.
(define (on-edit el command)
  (and (for/or ([c (in-hash-values (keymap-of el))]) (eq? c command))
       (text-view-run! el command)
       #t))

(define (on-text el e)
  (define t (text-event-text e))
  (define s (view el))
  (case (text-event-type e)
    [(compose)
     (unless (property el 'read-only?)
       (set-view! el (struct-copy text-view-state s [preedit (and (not (string=? t "")) (preedit t (text-event-start e) (text-event-length e)))])))]
    [else
     (put! el 'view (struct-copy text-view-state s [preedit #f]))
     (if (string=? t "") (invalidate! el '(arrange paint)) (dispatch! el (view-replace (context el #:time (event-time e)) t)))])
  #t)

;; The row at y in the element, the last one when y is below it, and its top.
(define (row-at-y el f y)
  (define s (view el))
  (let loop ([r (flow-top-row f (text-view-state-top s))] [top (- pad (exact-round (text-view-state-offset s)))])
    (define bottom (+ top (flow-row-height r)))
    (cond [(< y bottom) (values r top)]
          [(flow-row-after f r) => (lambda (n) (loop n bottom))]
          [else (values r top)])))
;; The line there, as a place (text-flow.rkt).
(define (place-at-point el f x y)
  (define-values (r0 top) (row-at-y el f y))
  (define before (and (< y 0) (flow-row-before f r0)))
  (if before
      (flow-place-in f before (text-x el x) (flow-row-height before))
      (flow-place-in f r0 (text-x el x) (- y top))))
;; x in the element as one from the left end of the rows.
(define (text-x el x) (let-values ([(tx _w) (text-column el)]) (+ (- x tx) (text-view-state-scroll-x (view el)))))
(define (caret-x f p pos side) (+ (flow-place-x p) (flow-caret-x f (flow-place-line p) pos side)))
(define (position-at el x y)
  (define f (flow-of el))
  (define p (place-at-point el f x y))
  (flow-hit f (flow-place-line p) (- (text-x el x) (flow-place-x p))))

;; What a click of n selects at p: nothing, the word, the line with its break; the last line of a cell without it, for that
;; one ends the cell.
(define (unit-at el p n)
  (define t (editor-state-text (text-view-document el)))
  (case n
    [(1) (values p p)]
    [(2) (word-range t p)]
    [else (define line (rope-offset->line t p)) (define cell (flow-cell-range (flow-of el) p))
          (values (rope-line->offset t line) (min (if cell (cdr cell) (rope-length t)) (add1 (rope-line-end t line))))]))
(define (on-bar? el x)
  (and (if (bar-left? el) (< x scroll-bar-reach) (>= x (- (view-width el) scroll-bar-reach))) (bar-place el) #t))
(define (on-pointer-down el e)
  (define drags? (and (eq? (pointer-event-button e) 'left) (= (pointer-event-clicks e) 1) (not (mod? e 'shift))
                      (drags-at? el (event-x e) (event-y e))))
  (put! el 'pressed-on drags?)
  (unless drags? (claim-press! el))
  (cond [drags? (void)]
        [(and (eq? (pointer-event-button e) 'left) (on-bar? el (event-x e)))
         (scroll-bar-press! el (bar-of el) (event-y e))]
        [else (text-down! el e)]))
(define (text-down! el e)
  (define x (event-x e)) (define y (event-y e))
  (define-values (p side) (position-at el x y))
  (define column (gutter-column el x))
  (define s (view el))
  (define adds? (and (eq? (pointer-event-button e) 'left) (mod? e 'alt)))
  (cond
    [column
     (define t (editor-state-text (text-view-document el)))
     (run-callback! el 'on-gutter column (rope-offset->line t (flow-row-start (flow-place-line (place-at-point el (flow-of el) x y)))))]
    [(and adds? (mod? e 'shift))
     (define from (text-view-state-anchor s))
     (define from-side (if (= from (text-view-state-caret s)) (text-view-state-affinity s) 'after))
     (define f (flow-of el))
     (put! el 'drag (selecting 1 from from '() (list from from-side (caret-x f (flow-place-at f from from-side) from from-side))))
     (drag-on! el x y)]
    [(mod? e 'shift) (let ([a (if (text-view-state-corners s) (car (text-view-state-corners s)) (text-view-state-anchor s))]) (put! el 'drag (selecting 1 a a '() #f))) (drag-to! el p side)]
    ;; the other button keeps a selection it is pressed on, for a context menu about it
    [(and (eq? (pointer-event-button e) 'right) (for/or ([span (in-list (selected-spans s))]) (<= (car span) p (cdr span))))
     (void)]
    [(and adds? (= (pointer-event-clicks e) 1) (not (one-range? s)) (selection-range-at (text-view-state-selection s) p))
     => (lambda (i) (text-view-set-selection! el (selection-drop (text-view-state-selection s) i)))]
    [else
     (define n (min 3 (pointer-event-clicks e)))
     (define-values (from to) (unit-at el p n))
     (put! el 'drag (selecting n from to (if adds? (ranges-of s) '()) #f))
     (drag-to! el p side)]))
;; A selection being dragged out ('drag, in the element's data): the clicks it began with, and the unit it began on, from
;; and to; the ranges that stay beside it; and for a rectangle its first corner, (list position side x), else #f.
(struct selecting (clicks from to beside corner))
;; Extends the selection from the unit the drag began on to the one at p.
(define (drag-to! el p side)
  (define d (ref el 'drag))
  (when d
    (define n (selecting-clicks d)) (define a (selecting-from d)) (define b (selecting-to d)) (define beside (selecting-beside d))
    (define-values (from to) (unit-at el p n))
    (define back? (< from a))
    (define anchor (if back? b a)) (define head (if back? from (max to b)))
    (define caret-side (if (= n 1) side 'before))
    (set-view! el (if (null? beside)
                      (view-move (view-move (view el) anchor) head caret-side #:extend? #t)
                      (view-ranges (view el) (append beside (list (sel-range anchor head))) (length beside) caret-side)))))
;; To the point (x, y) of the view, where the pointer is.
(define (drag-on! el x y)
  (define d (ref el 'drag))
  (cond
    [(and d (selecting-corner d) (not (flow-table-at (flow-of el) (car (selecting-corner d))))) (drag-rectangle! el (selecting-corner d) x y)]
    [else (define-values (p side) (position-at el x y)) (drag-to! el p side)]))
;; A range in each row between the corner's and the one at y, from the corner's x to this one. Rows too short to have
;; any of it get none, unless all are: then each has a caret. A table's rows get none: a drag that starts in one selects as
;; without the keys.
(define (drag-rectangle! el corner x y)
  (define f (flow-of el)) (define s (view el))
  (define-values (tx _w) (text-column el))
  (define-values (pos side x0) (apply values corner))
  (define x1 (+ (- x tx) (text-view-state-scroll-x s)))
  (define r0 (flow-row-at f pos side)) (define-values (r1 _top) (row-at-y el f y))
  (define up? (< (flow-row-start r1) (flow-row-start r0)))
  (define end (flow-row-start (if up? r0 r1)))
  (define all   ; (cons range side), from the top down
    (let loop ([r (if up? r1 r0)])
      (cond [(and r (<= (flow-row-start r) end) (not (flow-line? r))) (loop (flow-row-after f r))]
            [(and r (<= (flow-row-start r) end))
             (define-values (a _side) (flow-hit f r x0))
             (define-values (b b-side) (flow-hit f r x1))
             (cons (cons (sel-range a b) b-side) (loop (flow-row-after f r)))]
            [else '()])))
  (define wide (filter (lambda (c) (not (sel-range-empty? (car c)))) all))
  (define cells (if (null? wide) all wide))
  (define main (if up? 0 (sub1 (length cells))))
  (set-view! el (view-ranges s (map car cells) main (cdr (list-ref cells main))
                             (for/hasheqv ([c (in-list cells)]) (values (sel-range-head (car c)) (cons (cdr c) #f))))))
;; The selection follows the pointer. Held past the edge, the text goes on scrolling, faster the further out it is.
(define (drag-at! el x y)
  (define h (rect-h (element-bounds el)))
  (drag-on! el x (max 0 (min y (sub1 h))))
  (put! el 'held (cons x y))
  (define past (cond [(< y 0) y] [(>= y h) (- y h -1)] [else 0]))
  (define sideways? (and (not (property el 'wrap?)) (not (<= 0 x (view-width el)))))
  (cond
    [(and (= past 0) (not sideways?)) (put! el 'holding? #f) (element-wake! el 0 #f)]
    [(not (ref el 'holding?)) (put! el 'holding? #t) (element-wake! el hold-step (lambda (now) (hold! el now)))]))
(define (hold! el now)
  (put! el 'holding? #f)
  (when (and (ref el 'drag) (ref el 'held) (element-enabled? el))
    (define-values (x y) (let ([at (ref el 'held)]) (values (car at) (cdr at))))
    (define h (rect-h (element-bounds el)))
    (define past (cond [(< y 0) y] [(>= y h) (- y h -1)] [else 0]))
    (unless (= past 0)
      (define step (min (view-height el) (+ 6 (/ (abs past) 2))))
      (put! el 'view (view-scroll (text-view-state-of el) (flow-of el) (if (< past 0) (- step) step) (view-height el))))
    (drag-on! el x (max 0 (min y (sub1 h))))
    (put! el 'holding? #t)
    (element-wake! el hold-step (lambda (now) (hold! el now)) #:from now)))
(define (let-go! el) (for ([k '(drag held holding? pressed-on)]) (put! el k #f)) (scroll-bar-release! el) (measure-later! el))

;; ---- dragging text ----------------------------------------------------------------------------------
;; 'pressed-on, in the element's data: the button went down on the selection, and has not moved yet nor been let go.
;; 'drop-at: where what is over the view would go, (cons position side).

;; 'dragged: what is being dragged out, and where it is in the document; edits meanwhile move it (moved!).
(struct dragged (data from to))

(define (drags-at? el x y)
  (define s (view el))
  ;; of several selections none is dragged: a press starts a new one
  (and (element-enabled? el) (not (text-view-state-preedit s)) (one-range? s) (< (view-selection-from s) (view-selection-to s))
       (not (on-bar? el x)) (not (gutter-column el x))
       (for/or ([r (in-list (range-bounds el (view-selection-from s) (view-selection-to s)))])
         (and (<= (rect-x r) x (rect-right r)) (<= (rect-y r) y) (< y (rect-bottom r))))))
(define (drag-of el x y)
  (and (ref el 'pressed-on)
       (let* ([s (view el)] [from (view-selection-from s)] [to (view-selection-to s)]
              [data (drag-data #:clip (styled-text->clip (document-slice (text-view-document el) from to)))])
         (put! el 'pressed-on #f)
         (put! el 'dragged (dragged data from to))
         (text-drag data #:actions (if (accepts? el (view-replace (context el) "" #:event 'drop)) '(move copy) '(copy))
                    #:on-end (lambda (action) (dragged-away! el action))))))
;; Whether the document would take tr: a text that is only read takes none, and its filters may refuse one.
(define (accepts? el tr) (and (not (property el 'read-only?)) (state-filter (transaction-start tr) tr) #t))
;; Elsewhere took it: what was moved goes, if it is still there as it was.
(define (dragged-away! el action)
  (define d (text-view-document el))   ; first, since it brings the range up to date
  (define g (ref el 'dragged))
  (put! el 'dragged #f)
  (when (and g (eq? action 'move) (<= (dragged-from g) (dragged-to g))
             (string=? (drag-data-text (dragged-data g)) (styled-text->string (document-slice d (dragged-from g) (dragged-to g)))))
    (dispatch! el (view-replace (context el) "" #:from (dragged-from g) #:to (dragged-to g) #:event 'drop))))

(define (set-drop-at! el at)
  (unless (equal? at (ref el 'drop-at)) (put! el 'drop-at at) (invalidate! el '(paint))))
;; What e's drop would do: (values action position side transaction). The transaction is #f when the drop leaves the text
;; as it is, on the very text that is dragged. The action is #f when the view does not take it. That is known before the
;; drop, since what a source is told was moved it deletes. text: what goes in, where more than the plain text is known.
(define (drop-of-event el e [text #f])
  (define s (dropped-text (drop-event-data e)))
  (define action (and s (not (text-view-state-preedit (view el))) (drop-event-action e)))
  (cond
    [(not action) (values #f #f #f #f)]
    [else
     (define-values (p side) (position-at el (drop-event-x e) (drop-event-y e)))
     (define g (ref el 'dragged))
     (define own (and g (eq? (dragged-data g) (drop-event-data e)) (cons (dragged-from g) (dragged-to g))))
     (define moved (and own (eq? action 'move) own))
     (define idle? (and own (if moved (<= (car own) p (cdr own)) (< (car own) p (cdr own)))))
     (define tr (and (not idle?) (view-drop (context el) (cond [own (document-slice (text-view-document el) (car own) (cdr own))]   ; with all its properties
                                                                 [else (line-breaks-of (or text s))])
                                              p #:moved moved)))
     (if (if tr (accepts? el tr) (not (property el 'read-only?))) (values action p side tr) (values #f #f #f #f))]))
(define (drop-of el)
  (drop-target
   #:over (lambda (e)
            (define-values (action p side tr) (drop-of-event el e))
            (set-drop-at! el (and tr (cons p side)))
            action)
   #:on-leave (lambda () (set-drop-at! el #f))
   #:on-drop (lambda (e _action)
               (define r (element-root-of el))
               (when r (root-focus! r el))
               (define data (drop-event-data e))
               (define g (ref el 'dragged))
               (define own? (and g (eq? (dragged-data g) data)))
               (define (drop! text)
                 (define-values (_a _p _s tr) (drop-of-event el e text))
                 (when own? (put! el 'dragged #f))   ; nothing is left for dragged-away!
                 (when tr (dispatch! el tr)))
               (if (and (property el 'styled?) (not own?))
                   (request-styled (lambda (forms on-answer) (request-drag-data data forms on-answer)) drop! #:rich? (rich-document? el))
                   (drop! #f)))))

;; ---- the scroll bar -------------------------------------------------------------------------------

;; How high all of the text is (flow-heights.rkt). They go from flow to flow with what an edit left alone, so they are known soon after a
;; text opens, and stay so. 'heights, in the element's data: a heights; edits: what led from the text of its flow to the document, or #f
;; where that is not known, as after an input method's composition.
(struct heights (of-flow [edits #:mutable]))
(define (heights-of el f)
  (define held (ref el 'heights))
  (cond
    [(and held (eq? (flow-heights-flow (heights-of-flow held)) f)) (heights-of-flow held)]
    [else
     (define t (editor-state-text (text-view-document el)))
     (define here? (eq? t (text-flow-text f)))   ; not so while an input method composes
     (define h (cond [(not held) (make-flow-heights f)]
                     [(and here? (heights-edits held)) => (lambda (c) (flow-heights-next (heights-of-flow held) f c))]
                     [else (flow-heights-next (heights-of-flow held) f)]))
     (put! el 'heights (heights h (and here? (changes-empty (rope-length t)))))
     h]))
(define (heights-moved! el c)
  (define held (ref el 'heights))
  (when (and held (heights-edits held)) (set-heights-edits! held (changes-compose (heights-edits held) c))))

;; What was not laid out yet is measured a little at a time once nothing has changed for a while, so that the scroll bar comes to say
;; what is so. Not in a text so long that this takes a computer many seconds: its bar goes on by what was measured, and a guess for the rest.
(define measure-delay 300)     ; ms after the last layout
(define measure-pause 12)      ; between two slices, for what the person does meanwhile
(define measure-slice 4)
(define measured-most 1000000) ; characters
(define (measure-later! el [wait measure-delay] [from (current-inexact-milliseconds)])
  (unless (or (ref el 'drag) (scroll-bar-held? el))   ; those have the element's one call to come; let-go! asks again
    (define f (flow-of el))
    (if (and (<= (rope-length (text-flow-text f)) measured-most) (bar-shown? el f (rows-in-view el f)) (not (heights-known? (heights-of el f))))
        (element-wake! el wait (lambda (now) (measure-some! el now)) #:from from)
        (element-wake! el 0 #f))))
(define (measure-some! el now)
  (define before (bar-place el))
  (define end (+ (current-inexact-milliseconds) measure-slice))
  (heights-measure! (heights-of el (flow-of el)) (lambda () (>= (current-inexact-milliseconds) end)))
  (define after (bar-place el))
  (unless (equal? before after) (invalidate! el '(paint)))
  (measure-later! el measure-pause now))
;; Whether some of the text is above what the view shows, and whether some is below it.
(define (above-and-below el f rows)
  (define s (view el))
  (values (or (> (text-view-state-top s) 0) (> (text-view-state-offset s) 0))
          (and (pair? rows)
               (or (flow-row-after f (car (last rows)))
                   (> (+ (cdr (last rows)) (flow-row-height (car (last rows)))) (add1 (full-height el))))
               #t)))
;; Whether there is a bar: not when all of the text is in view.
(define (bar-shown? el f rows)
  (define-values (above? below?) (above-and-below el f rows))
  (and (> (full-height el) 30) (or above? below?)))
;; The thumb's top and height, or #f when there is no bar. In half pixels, so that not every row that is measured moves it.
(define (bar-place el [f (flow-of el)] [rows (rows-in-view el f)])
  (cond
    [(bar-shown? el f rows)
     (define-values (above? below?) (above-and-below el f rows))
     (define hs (heights-of el f))
     (for ([r+y (in-list rows)]) (heights-note! hs (car r+y)))
     (define visible (view-height el))
     (define total (max visible (heights-total hs)))
     (define s (view el))
     (define (halves x) (/ (round (* 2 x)) 2))
     (define thumb
      (scroll-thumb (full-height el) visible total
                   (cond [(scroll-bar-dragged el)]   ; while it is dragged, where the pointer has it
                         [(not below?) 1]
                         [(not above?) 0]
                         [else (/ (+ (heights-row-top hs (flow-top-row f (text-view-state-top s))) (text-view-state-offset s)) (max 1 (- total visible)))])))
     (cons (halves (car thumb)) (halves (cdr thumb)))]
    [else #f]))
;; The view's bar, for paint-kit/scroll-bar.rkt, which drags the thumb and pages while a press is held.
(define (bar-of el)
  (scroll-bar 'vertical (lambda () (full-height el))
              (lambda () (bar-place el))
              (lambda (fraction)
                (define f (flow-of el))
                (define hs (heights-of el f))
                (define h (view-height el))
                (define-values (r off)
                  (if (>= fraction 1)
                      (values (flow-row-at f (rope-length (text-flow-text f))) 0)
                      (heights-row-at hs (* fraction (max 0 (- (heights-total hs) h))))))
                (set-view! el #:reveal? #f (view-scroll-to-row (text-view-state-of el) f r off h)))
              (lambda (way)
                (define page (* way (max wheel-step (- (view-height el) (* 2 wheel-step)))))
                (set-view! el #:reveal? #f (view-scroll (text-view-state-of el) (flow-of el) page (view-height el))))))

;; The gutter column at x, or #f.
(define (gutter-column el x)
  (for/fold ([left (gutter-left el)] [found #f] #:result found) ([c (in-list (property el 'gutter))])
    (define right (+ left (ceiling (* (cdr c) (digit el))) column-gap))
    (values right (or found (and (<= left x) (< x right) (car c))))))

(define (on-event el e)
  ;; a key that an element in the text did not take is not for the text
  (define on? (and (element-enabled? el)
                   (not (and (memq (event-type e) '(key-down compose commit copy cut paste select-all undo redo)) (focus-inside? el)))))
  (case (event-type e)
    [(key-down) (and on? (on-key el e))]
    [(compose commit) (and on? (on-text el e))]
    [(copy cut paste select-all undo redo) (and on? (on-edit el (event-type e)))]
    [(pointer-down) (when on? (on-pointer-down el e)) on?]
    [(pointer-move)
     (cond [(not (and on? (has-state? el 'pressed))) #f]
           [(scroll-bar-move! el (bar-of el) (event-y e)) #t]
           [(ref el 'pressed-on) #t]
           [(ref el 'drag) (drag-at! el (event-x e) (event-y e)) #t]
           [else #f])]
    [(pointer-up) (when (scroll-bar-dragged el) (invalidate! el '(paint))) 
     (when (ref el 'pressed-on)
       (define-values (p side) (position-at el (event-x e) (event-y e)))
       (set-view! el (view-move (view el) p side)))
     (let-go! el) #f]
    [(pinch) (zoom el e)]
    [(wheel) (or (zoom el e) (wheel! el e))]
    [(focus) (invalidate! el '(paint)) #f]
    [(blur)
     (let-go! el)
     (close-completions! el)
     (put! el 'view (struct-copy text-view-state (view el) [preedit #f]))
     (invalidate! el '(arrange paint)) #f]
    [else #f]))
;; How far a text that does not wrap is scrolled sideways at most: to the end of the widest row in view, or as far as it is.
(define (max-scroll-x el f)
  (define-values (_x w) (text-column el))
  (for/fold ([most (text-view-state-scroll-x (view el))]) ([r+y (in-list (rows-in-view el f))])
    (max most (- (flow-row-right (car r+y)) w))))
;; The ways a finger scrolls the text now; any other way it selects.
(define (pans el)
  (define f (flow-of el))
  (define-values (above? below?) (above-and-below el f (rows-in-view el f)))
  (append (if (or above? below?) '(y) '())
          (if (and (not (property el 'wrap?)) (> (max-scroll-x el f) 0)) '(x) '())))
;; -> whether there is text out of sight. When there is none the wheel is for what is around the view (#505).
(define (wheel! el e)
  (define s (text-view-state-of el))
  (define moved (view-scroll s (flow-of el) (* wheel-step (wheel-event-dy e)) (view-height el)))
  (set-view! el #:reveal? #f
             (if (property el 'wrap?) moved
                 (struct-copy text-view-state moved [scroll-x (max 0 (min (max-scroll-x el (flow-of el)) (+ (text-view-state-scroll-x moved) (* wheel-step (wheel-event-dx e)))))])))
  (pair? (pans el)))

;; ---- zooming (#384) ---------------------------------------------------------------------------------

;; Whether e asks for another size of text, which is the program's to give.
(define (zoom el e)
  (and (property el 'on-zoom)
       (zoom-behavior el e (lambda (by) (pin! el (event-x e) (event-y e)) (run-callback! el 'on-zoom by)))))
;; 'pinned, in the element's data: what was at the pointer before the text changed its size, until the next layout has put it
;; there again. A position; where across the view it was; and the point of its line, as a part of its height, that was at y.
(struct pinned (position side x part y))
(define (pin! el x y)
  (define s (text-view-state-of el))
  (when (and (laid-out? el) (not (ref el 'pinned)) (not (text-view-state-preedit s)))
    (define f (flow-of el))
    (define-values (p side) (position-at el x y))
    (define place (flow-place-at f p side))
    (define r+y (assq (flow-place-row place) (rows-in-view el f)))
    (when r+y
      (put! el 'pinned (pinned p side (- (caret-x f place p side) (text-view-state-scroll-x s))
                               (/ (- y (line-top (seen place (cdr r+y)))) (max 1 (flow-row-line-height (flow-place-line place)))) y))
      (invalidate! el '(arrange)))))
(define (settle-zoom! el)
  (define was (ref el 'pinned))
  (when was
    (put! el 'pinned #f)
    (define s (text-view-state-of el))
    (define f (flow-of el))
    (define p (min (pinned-position was) (rope-length (text-flow-text f))))
    (define place (flow-place-at f p (pinned-side was)))
    (define line (flow-place-line place))
    (define down (+ pad (flow-place-y place) (flow-row-space-before line) (* (pinned-part was) (flow-row-line-height line)) (- (pinned-y was))))
    (define scrolled (view-scroll (struct-copy text-view-state s [top (flow-row-start (flow-place-row place))] [offset 0]) f down (view-height el)))
    (put! el 'revealed? #f)
    (put! el 'view (if (property el 'wrap?) scrolled
                       (struct-copy text-view-state scrolled [scroll-x (max 0 (- (caret-x f place p (pinned-side was)) (pinned-x was)))])))))

;; ---- elements in the text ---------------------------------------------------------------------------

;; What is kept of each, by its key: the element, and the size it was last laid out at.
(struct inline (element size) #:mutable)
(define (inlines el) (or (ref el 'inlines) (let ([h (make-hash)]) (put! el 'inlines h) h)))
(define inlines-kept 500)
(define (view-key v) (inputs-key (inline-view-inputs v)))
;; What the rows are laid out with. One not made yet is taken for a small button.
(define (known-size el v)
  (define k (hash-ref (inlines el) (view-key v) #f))
  (if k (values (size-w (inline-size k)) (size-h (inline-size k))) (values 60 20)))
(define (focus-inside? el)
  (define r (element-root-of el))
  (define f (and r (root-focused r)))
  (and f (not (eq? f el)) (memq el (element-ancestors f)) #t))

;; Holds them, over the text's column, and cuts them at its edges. It is never hit itself. A press on one of them stops
;; here: it is not for the text, which would move its caret and start a selection.
(define-element text-inlines
  #:layout (lambda (el c) (size (constraints-max-w c) (constraints-max-h c)))
  #:hit (lambda (el x y) #f)
  #:on-event (lambda (el e) (eq? (event-type e) 'pointer-down))
  #:repaint-boundary? #t)

;; What the rows in view show that is not in the text, in its order: flow-shown, with bounds in the view.
(define (shown-in-view el)
  (define-values (f drawn) (shown el))
  (define-values (tx _w) (text-column el))
  (define x (- tx (text-view-state-scroll-x (or drawn (view el)))))
  (for*/list ([l (in-list (lines-in-view el f))] [p (in-value (seen-place l))] [s (in-list (flow-row-shown (flow-place-line p)))])
    (struct-copy flow-shown s [bounds (rect-translate (flow-shown-bounds s) (+ x (flow-place-x p)) (seen-y l))])))
;; The elements among them, each key once: the first is the one shown.
(define (spots el)
  (remove-duplicates (filter (lambda (s) (inline-view? (flow-shown-content s))) (shown-in-view el))
                     #:key (lambda (s) (view-key (flow-shown-content s)))))

;; Makes, lays out and places the elements of the rows in view. One that turns out another size than the rows were laid
;; out with moves the rows, and so may bring others into view: it goes round until none does.
(define (lay-inlines! el)
  (define-values (tx tw) (text-column el))
  (define table (inlines el))
  (let again ([n 0])
    (define now (spots el))
    (cond
      [(and (null? now) (not (ref el 'layer))) (void)]
      [else
       (define layer (or (ref el 'layer) (let ([l (text-inlines)]) (put! el 'layer l) (append-child! el l) l)))
       (define kids
         (for/list ([s (in-list now)])
           (define k (hash-ref table (view-key (flow-shown-content s)) #f))
           (define i (inline-view-inputs (flow-shown-content s)))
           (cond [k (define e (update-element! (inline-element k) i))
                    (unless (eq? e (inline-element k)) (set-inline-element! k e))
                    e]
                 [else (define e (inputs->element i))
                       (hash-set! table (view-key (flow-shown-content s)) (inline e (size 60 20)))
                       e])))
       (define away (for/first ([k (in-list (element-children layer))] #:when (and (not (memq k kids)) (holds-focus? el k))) k))
       (define all (if away (append kids (list away)) kids))
       (unless (and (= (length all) (length (element-children layer))) (andmap eq? all (element-children layer))) (set-children! layer all))
       (define changed?
         (for/fold ([changed? #f]) ([s (in-list now)] [e (in-list kids)])
           (define k (hash-ref table (view-key (flow-shown-content s))))
           (define s1 (layout-child! e (constraints 0 (max 1 (min tw (size-w (intrinsic-size e)))) 0 +inf.0)))
           (cond [(equal? s1 (inline-size k)) changed?] [else (set-inline-size! k s1) #t])))
       (cond
         [(and changed? (< n 8))
          (put! el 'sizes (add1 (ref el 'sizes 0)))
          (invalidate! el '(paint))
          (when (ref el 'revealed?) (reveal! el))   ; it was scrolled to by sizes that were guesses
          (again (add1 n))]
         [else
          (define left (- tx 2))
          ;; no further than where a press is on the scroll bar
          (layout-child! layer (constraints 0 (max 0 (min (+ tw 4 (pad-x el)) (- (view-width el) (if (bar-left? el) 0 scroll-bar-reach) left))) 0 (full-height el)))
          (place-child! layer left 0)
          (for ([s (in-list now)] [e (in-list kids)])
            (define at (flow-shown-bounds s))
            (set-element-text-range! e (cons (flow-shown-from s) (flow-shown-to s)))
            (place-child! e (- (rect-x at) left) (rect-y at)))
          (when away
            (set-element-text-range! away #f)
            (layout-child! away (constraints 0 tw 0 +inf.0))
            (place-child! away 0 (- -10 (size-h (element-size away)))))
          (when (> (hash-count table) inlines-kept)
            (for ([(key k) (in-hash (hash-copy table))] #:unless (memq (inline-element k) all)) (hash-remove! table key)))])])))
(define (holds-focus? el k)
  (define r (element-root-of el))
  (define f (and r (root-focused r)))
  (and f (or (eq? f k) (memq k (element-ancestors f))) #t))

(define (natural-size el)
  (define lines (property el 'lines))
  (define-values (_w line) (text-size "0" (font el)))
  (size 200 (if lines (+ (* 2 pad) (* lines (ceiling (* line (property el 'line-spacing))))) 100)))
(define (lay-out el c)
  (define s (constraints-clamp c (natural-size el)))
  (dynamic-wind (lambda () (put! el 'laying s)) (lambda () (settle-scroll! el) (settle-zoom! el) (lay-inlines! el) (measure-later! el)) (lambda () (put! el 'laying #f)))
  s)

;; ---- painting -------------------------------------------------------------------------------------

;; The lines in view: a place, and where its row's top is in the view. The letters, the caret and a selection are as high as the
;; line, which starts below the space it has above it, and may be out of view where that space is not.
(struct seen (place row-y))
(define (seen-line l) (flow-place-line (seen-place l)))
(define (seen-y l) (+ (seen-row-y l) (flow-place-y (seen-place l))))
(define (line-top l) (+ (seen-y l) (flow-row-space-before (seen-line l))))
(define (line-in-view? el l)
  (and (< (line-top l) (full-height el)) (> (+ (line-top l) (flow-row-line-height (seen-line l))) 0)))
;; In the text's order, each once: a line of a cell merged over two rows may show in both.
(define (lines-in-view el f)
  (define all (for*/list ([r+y (in-list (rows-in-view el f))] [p (in-list (flow-row-places f (car r+y)))]) (seen p (cdr r+y))))
  (if (andmap (lambda (l) (not (flow-place-cell (seen-place l)))) all)
      all
      (sort (remove-duplicates all eq? #:key seen-line) < #:key (lambda (l) (flow-row-start (seen-line l))))))
;; The rows in view: a list of (cons row y), y the row's top.
(define (rows-in-view el f)
  (define s (view el))
  (define h (full-height el))
  (let loop ([r (flow-top-row f (min (text-view-state-top s) (rope-length (text-flow-text f))))] [y (- pad (exact-round (text-view-state-offset s)))])
    (cond [(not (and r (< y h))) '()]
          [(<= (+ y (flow-row-height r)) 0) (loop (flow-row-after f r) (+ y (flow-row-height r)))]
          [else (cons (cons r y) (loop (flow-row-after f r) (+ y (flow-row-height r))))])))

(define (paint el g w h)
  (define look (element-look el))
  (define-values (f drawn) (shown el))
  (define s (or drawn (view el)))
  (define-values (tx tw) (text-column el))
  (define x (- tx (text-view-state-scroll-x s)))
  (define rows (rows-in-view el f))
  (define focused? (typing? el))
  (define sel-look (element-look el 'selection))
  (define sel (look-ref sel-look 'background))
  ;; of a selection of many ranges, those in view: a state for each, with the place its caret is in
  (define lines (lines-in-view el f))
  (define top (if (pair? lines) (flow-row-start (seen-line (car lines))) 0))
  (define bottom (if (pair? lines) (flow-row-end (seen-line (last lines))) 0))
  (define ranges
    (for/list ([q (in-list (view-singles s))] #:when (and (<= (view-selection-from q) bottom) (>= (view-selection-to q) top)))
      (cons q (flow-place-at f (text-view-state-caret q) (text-view-state-affinity q)))))
  ;; where the selection is whole cells of a table, where each of them starts: they are filled, and have no caret
  (define whole-cells (and (text-view-state-corners s) (for/hasheqv ([r (in-list (ranges-of s))]) (values (sel-range-from r) #t))))
  (hash-remove! (element-data el) 'caret-rect)
  (define drop-at (let ([at (ref el 'drop-at)]) (and at (<= (car at) (rope-length (text-flow-text f))) at)))
  (define drop-place (and drop-at (flow-place-at f (car drop-at) (cdr drop-at))))
  (define (at-place? place r p) (and place (eq? (flow-place-line place) r) (eq? (flow-place-row place) (flow-place-row p))))
  ;; p: a line's place; left: where its left end is; row-y: its top, with the space above it. y and rh: its line's top and height
  (define (paint-line p left row-y)
    (define r (flow-place-line p))
    (define cell (flow-place-cell p))
    (define x (+ left (flow-place-x p)))
    (define y (+ row-y (flow-row-space-before r))) (define rh (flow-row-line-height r))
    (define spans (for*/list ([q+place (in-list ranges)] [q (in-value (car q+place))]
                              #:when (and (not (and cell whole-cells)) (< (view-selection-from q) (view-selection-to q))
                                          (<= (view-selection-from q) (flow-row-end r)) (> (view-selection-to q) (flow-row-start r))))
                    (cons (view-selection-from q) (view-selection-to q))))
    (define line-ground (text-style-background (row-look-style (flow-row-look r))))
    (when line-ground
      (define-values (from width) (if cell (cell-room (flow-place-row p) cell left) (values 0 w)))
      (fill-rect! g (flow-color f line-ground) from y width rh))
    ;; beside a table's row the gutter has the marks of its first column
    (when (and (pair? (property el 'gutter)) (not (and cell (> (text-table-cell-column cell) 0)))) (paint-gutter el g f r row-y))
    (call-with-clip g (- tx 2) 0 (+ tw 4 (pad-x el)) h
      (lambda ()
        (draw-flow-row! g f r x row-y
          #:under (lambda ()
                    (for ([span (in-list spans)])
                      (define from (car span)) (define to (cdr span))
                      (for ([sp (in-list (flow-spans f r from to))]) (draw-look! g (+ x (car sp)) y (cdr sp) rh sel-look (fill-ground #f)))
                      ;; a line break that is selected shows as a little more than the line
                      (when (and (flow-row-last? r) (<= from (flow-row-end r)) (> to (flow-row-end r)))
                        (draw-look! g (+ x (if (flow-row-rtl? r) (- (flow-row-left r) 6) (flow-row-width r))) y 6 rh sel-look (fill-ground #f))))))
        ;; an image covers what is under it, so a selected one is tinted
        (when (and sel (pair? spans))
          (define covered (append* (for/list ([span (in-list spans)]) (flow-spans f r (car span) (cdr span)))))
          (define tint (color-with-alpha sel 0.5))
          (for ([b (in-list (flow-row-shown r))] #:when (inline-image? (flow-shown-content b)))
            (define at (flow-shown-bounds b))
            (when (for/or ([sp (in-list covered)]) (<= (car sp) (+ (rect-x at) 0.5) (+ (car sp) (cdr sp))))
              (fill-rect! g tint (+ x (rect-x at)) (+ row-y (rect-y at)) (rect-w at) (rect-h at)))))
        (when (at-place? drop-place r p)
          (fill-rect! g (look-ref look 'foreground) (floor (+ x (flow-caret-x f r (car drop-at) (cdr drop-at)))) (+ y 1) 1 (- rh 2)))
        (for ([q+place (in-list ranges)] #:when (at-place? (cdr q+place) r p))
          (define q (car q+place)) (define caret (text-view-state-caret q))
          (define cx (floor (+ x (flow-caret-x f r caret (text-view-state-affinity q)))))
          ;; the main one is where the input method's window goes
          (when (= caret (text-view-state-caret s)) (put! el 'caret-rect (rect cx y 1 rh)))
          (when (and focused? (not whole-cells) (= caret (text-view-state-anchor q))) (fill-rect! g (look-ref look 'foreground) cx (+ y 1) 1 (- rh 2)))))))
  ;; A table's row is cut at its edges, where a merged cell goes on in the next.
  (define (paint-table-row r row-y)
    (define rh (flow-row-height r))
    (call-with-clip g (- tx 2) 0 (+ tw 4 (pad-x el)) h
      (lambda ()
        (draw-flow-cells! g f r x row-y #:line (look-ref (element-look el 'table-line) 'border #f)
          #:over (lambda (cell b)
                   (when (and whole-cells (hash-ref whole-cells (text-table-cell-from cell) #f))
                     (draw-look! g (rect-x b) (rect-y b) (rect-w b) (rect-h b) sel-look (fill-ground #f)))))))
    (for ([p (in-list (flow-row-places f r))]) (paint-line p x (+ row-y (flow-place-y p)))))
  (define edge (if (boxed? el) 1 0))
  (when (boxed? el)
    (draw-box! g 0 0 w h look)
    (when focused? (draw-ring! g el 0 0 w h look)))
  (call-with-clip g edge edge (max 0 (- w edge edge)) (max 0 (- h edge edge))
    (lambda ()
      (when (and (look-ref look 'background) (not (boxed? el))) (fill-rect! g (look-ref look 'background) 0 0 w h))
      ;; each row in a clip of its own, so that a key repaints the rows it changed (#:damage-differences?). The clip
      ;; leaves room for letters that reach out of their row, as stacked accents do
      (for ([r+y (in-list rows)])
        (define r (car r+y)) (define row-y (cdr r+y))
        (cond
          [(flow-line? r)
           (define y (+ row-y (flow-row-space-before r))) (define rh (flow-row-line-height r))
           (define spill (ceiling (/ rh 2)))
           (call-with-clip g 0 (floor (- y spill)) w (ceiling (+ rh spill spill 1))
             (lambda () (for ([p (in-list (flow-row-places f r))]) (paint-line p x row-y))))]
          [else (call-with-clip g 0 row-y w (flow-row-height r) (lambda () (paint-table-row r row-y)))]))
      (paint-bar el g f rows w h))))

;; Where a cell's part of a row starts, and how wide it is, with the row's left end at x.
(define (cell-room row cell x)
  (define b (for/first ([c (in-list (flow-row-cells row))] #:when (eq? (flow-cell-cell c) cell)) (flow-cell-bounds c)))
  (values (+ x (rect-x b)) (rect-w b)))

(define (paint-gutter el g f r y)
  (when (flow-row-first? r)
    (define marks (row-look-gutter (flow-row-look r)))
    (for/fold ([left (gutter-left el)]) ([c (in-list (property el 'gutter))])
      (define right (+ left (ceiling (* (cdr c) (digit el)))))
      (for ([m (in-list marks)] #:when (eq? (gutter-mark-column m) (car c)))
        (draw-flow-text! g f (gutter-mark-text m) (or (gutter-mark-style m) 'line-number) right (+ y (flow-row-baseline r)) #:right? #t))
      (+ right column-gap))))

(define (paint-bar el g f rows w h)
  (define place (bar-place el f rows))
  (when place
    (draw-scroll-thumb! g el (if (bar-left? el) 2 (- w bar-width -2)) (+ (car place) 2) 4 (- (cdr place) 4)
                        (look-ref (element-look el) 'foreground))))

;; ---- a list of what could be typed, at the caret (#352) ----------------------------------------------
;; 'completer, in the element's data, once the view has asked: the list, what it shows and which of it is chosen.
;; cancel: stops the question that is out, so that its answer never arrives. shown: the completions that are open, or #f.
;; at: where the list was last put.
(struct completer (list choices chosen [cancel #:mutable] [shown #:mutable] [at #:mutable]))
(define (choice-label c) (if (string? c) c (completion-label c)))
(define (choice-text c) (if (string? c) c (completion-text c)))
(define (completer-of el)
  (or (ref el 'completer)
      (let* ([choices (signal (vector) #:equal? eq?)]
             [chosen (signal #f)]
             [items (list-view #:source (signal-map (lambda (cs) (list-source (range (vector-length cs)) #:label (lambda (i) (choice-label (vector-ref cs i))))) choices)
                               #:role 'list-box #:style 'popup-list #:min-width 160
                               #:selected chosen
                               #:on-select (lambda (i) (signal-set! chosen i) (invalidate! el '(accessibility)))
                               #:on-activate (lambda (i) (accept-completion! el i)))]
             [c (completer items choices chosen void #f #f)])
        (put! el 'completer c)
        c)))
(define (open-completions el) (let ([c (ref el 'completer)]) (and c (completer-shown c) c)))
(define (text-view-completions el) (let ([c (open-completions el)]) (and c (completer-shown c))))
(define (text-view-completion-list el) (let ([c (open-completions el)]) (and c (completer-list c))))

;; Runs (work) on a thread of its own, under a custodian of its own, and calls tell! with what it gave on the interface
;; thread. Gives the procedure that cancels it, after which nothing arrives.
;; An ordinary thread, not base/parallel-work.rkt's: each key typed in a word stops the work before it, and stopping a
;; parallel thread can hold up all of Racket for longer than a key may take (rally #396).
(define (start-work work tell!)
  (define c (make-custodian))
  (define answer (signal #f #:equal? eq?))
  (define (end!) (stop) (custodian-shutdown-all c))
  (define stop (signal-observe! answer (lambda (b) (end!) (tell! (unbox b)))))
  (parameterize ([current-custodian c] [current-subprocess-custodian-mode 'kill])
    (thread (lambda () (signal-post! answer (box (invoke-callback #:default #f work))))))
  end!)

;; Asks what could be typed at the caret. The list that is open stays until the answer is there.
(define (ask-completions! el)
  (define source (property el 'completions))
  (define s (view el))
  (define c (ref el 'completer))
  (when c ((completer-cancel c)) (set-completer-cancel! c void))
  (cond
    [(and source (typing? el) (not (property el 'read-only?)) (not (text-view-state-preedit s)) (lone-caret s))
     (define d (text-view-document el)) (define pos (text-view-state-caret s))
     (set-completer-cancel! (completer-of el) (start-work (lambda () (source d pos)) (lambda (v) (completions-arrived! el d pos v))))]
    [else (close-completions! el)]))
;; The answer for d with the caret at pos. It may be late: the text or the caret may be another by now.
(define (completions-arrived! el d pos v)
  (define c (completer-of el)) (define s (view el))
  (set-completer-cancel! c void)
  (define r (element-root-of el))
  (cond
    [(and r (completions? v) (pair? (completions-choices v)) (<= (completions-from v) pos)
          (eq? d (text-view-document el)) (typing? el) (not (text-view-state-preedit s))
          (eqv? pos (lone-caret s)))
     (define was (completer-shown c))
     (signal-set! (completer-choices c) (list->vector (completions-choices v)))
     (signal-set! (completer-chosen c) 0)
     (set-completer-shown! c v)
     (unless was
       (root-open-overlay! r (completer-list c) #:anchor (lambda () (completion-anchor el)) #:placement 'below #:kind 'suggestions #:from el
                           ;; Escape, or a press elsewhere
                           #:on-dismiss (lambda () (completions-closed! el))))
     (invalidate! el '(accessibility))]
    [else (close-completions! el)]))
;; Below the start of what a choice would replace, in the window's coordinates; where it was, once that is out of view.
(define (completion-anchor el)
  (define c (completer-of el)) (define v (completer-shown c))
  (define b (element-absolute-bounds el))
  (define at (and v (text-view-position-rect el (completions-from v))))
  (define a (cond [at (rect-translate at (rect-x b) (rect-y b))] [(completer-at c)] [else (rect (rect-x b) (rect-y b) 1 1)]))
  (set-completer-at! c a)
  a)
(define (completions-closed! el)
  (define c (ref el 'completer))
  (when c
    ((completer-cancel c)) (set-completer-cancel! c void)
    (when (completer-shown c)
      (set-completer-shown! c #f) (set-completer-at! c #f)
      (invalidate! el '(accessibility)))))
(define (close-completions! el)
  (define c (ref el 'completer))
  (when c
    (define r (element-root-of el))
    (when (and r (completer-shown c)) (root-close-overlay! r (completer-list c)))
    (completions-closed! el)))
;; The choice goes in, in place of what was typed of it, as one edit.
(define (accept-completion! el i)
  (define c (open-completions el))
  (define v (and c (completer-shown c)))
  (when (and v (< -1 i (length (completions-choices v))))
    (define to (view-selection-to (view el)))
    (close-completions! el)
    (dispatch! el (view-replace (context el) (choice-text (list-ref (completions-choices v) i))
                                #:from (min (completions-from v) to) #:to to #:event 'complete))))
;; Whether the choice may go in for what is typed. While a question is out the list is of an earlier text: a choice that does not go on
;; from the word as it is now would take away what the person typed since.
(define (goes-on? el c i)
  (define v (completer-shown c))
  (define to (view-selection-to (view el)))
  (or (eq? (completer-cancel c) void)
      (let ([typed (rope-ref-string (editor-state-text (text-view-document el)) (min (completions-from v) to) to)]
            [text (choice-text (list-ref (completions-choices v) i))])
        (and (string-prefix? text typed) (not (string=? text typed))))))
;; What a key does while the list is open: #t when it was the list's.
(define (completion-key! el e)
  (define c (open-completions el))
  (and c (null? (key-event-mods e))
       (case (key-event-key e)
         [(up down page-up page-down) (fire! (completer-list c) e) #t]
         [(enter tab) (define i (signal-peek (completer-chosen c))) (and i (goes-on? el c i) (begin (accept-completion! el i) #t))]
         [else #f])))
;; After an edit of this view's: typing a word asks, and so does deleting while the list is open; any other edit closes it.
(define (completions-after-edit! el tr)
  (when (property el 'completions)
    (define c (open-completions el))
    (define event (transaction-annotation tr user-event-annotation))
    (define s (view el))
    (define caret (text-view-state-caret s))
    (define (after-word?)
      (and (> caret 0) (let ([ch (rope-char-ref (editor-state-text (text-view-document el)) (sub1 caret))]) (or (char-alphabetic? ch) (char-numeric? ch) (char=? ch #\_)))))
    (cond
      [(and c (< caret (completions-from (completer-shown c)))) (close-completions! el)]
      [(or (and (eq? event 'typing) (or c (after-word?))) (and c (memq event '(delete delete-word)))) (ask-completions! el)]
      [else (close-completions! el)])))

;; ---- where a position is on screen (#351) -------------------------------------------------------------

;; The flow that is drawn has an input method's composition in place of the selection, so what follows it has moved.
;; A position of the document, as that flow counts; and back, where all of the composition is the selection's start.
(define (document->shown el pos)
  (define s (view el)) (define p (text-view-state-preedit s))
  (define from (view-selection-from s)) (define to (view-selection-to s))
  (cond [(or (not p) (<= pos from)) pos]
        [(< pos to) from]
        [else (+ pos (- (string-length (preedit-text p)) (- to from)))]))
(define (shown->document el pos)
  (define s (view el)) (define p (text-view-state-preedit s))
  (define from (view-selection-from s)) (define to (view-selection-to s))
  (define n (if p (string-length (preedit-text p)) 0))
  (cond [(or (not p) (<= pos from)) pos]
        [(< pos (+ from n)) from]
        [else (+ (- pos n) (- to from))]))
;; Whether pos is inside what a fold hides or something else is shown for, where no caret can stand.
(define (inside-unit? f pos)
  (define u (flow-hidden-range f pos pos))
  (and u (< (car u) pos (cdr u))))

(define (text-view-position-rect el pos [affinity 'after])
  (text-view-document el)
  (cond
    [(not (laid-out? el)) #f]
    [else
     (define-values (f drawn) (shown el))
     (define at (document->shown el pos))
     (cond
       [(or (> at (rope-length (text-flow-text f))) (inside-unit? f at)) #f]
       [else
        (define place (flow-place-at f at affinity))
        (define r+y (assq (flow-place-row place) (rows-in-view el f)))
        (define l (and r+y (seen place (cdr r+y))))
        (define-values (tx _w) (text-column el))
        (define x (- tx (text-view-state-scroll-x (or drawn (view el)))))
        (and l (line-in-view? el l)
             (rect (floor (+ x (caret-x f place at affinity))) (line-top l) 1 (flow-row-line-height (seen-line l))))])]))
(define (text-view-range-rects el from to)
  (text-view-document el)
  (define n (editor-state-length (text-view-document el)))
  (define a (min from to n)) (define b (min (max from to) n))
  (if (and (laid-out? el) (< a b)) (range-bounds el (document->shown el a) (document->shown el b)) '()))
(define (text-view-position-at el x y)
  (text-view-document el)
  (and (laid-out? el)
       (let-values ([(p _side) (position-at el x y)])
         (min (shown->document el p) (editor-state-length (text-view-document el))))))

;; What the application draws over the text, above the elements in it and inside the text's column.
(define (paint-overlay el g w h)
  (define over (property el 'overlay))
  (when over
    (define-values (tx tw) (text-column el))
    (define edge (if (boxed? el) 1 0))
    (call-with-clip g (- tx 2) edge (+ tw 4) (max 0 (- h edge edge))
      (lambda ()
        (over g (case-lambda [(pos) (text-view-position-rect el pos)]
                             [(from to) (text-view-range-rects el from to)]))))))

;; ---- what it means --------------------------------------------------------------------------------

;; Where [from, to) of the text is drawn, a rectangle for each piece of a row in view; for from = to, the caret's place.
(define (range-bounds el from to)
  (define-values (f drawn) (shown el))
  (define-values (tx _w) (text-column el))
  (define x (- tx (text-view-state-scroll-x (or drawn (view el)))))
  (define lines (filter (lambda (l) (line-in-view? el l)) (lines-in-view el f)))
  (define (at l left width) (rect (+ x (flow-place-x (seen-place l)) left) (line-top l) width (flow-row-line-height (seen-line l))))
  (cond
    [(< from to)
     (for*/list ([l (in-list lines)] [s (in-list (flow-spans f (seen-line l) from to))]) (at l (car s) (cdr s)))]
    [(for/last ([l (in-list lines)] #:when (<= (flow-row-start (seen-line l)) from (flow-row-end (seen-line l)))) l)
     => (lambda (l) (list (at l (flow-caret-x f (seen-line l) from) 0)))]
    [else '()]))

;; Three things make up the text as assistive technology has it. The runs, caret and selection are of the document. What
;; is shown and is not in it, a hint, an image, an element, is a node under the view, whose text-range says where it stands.
;; An element is one by being a child; these are the others. One keeps its id while an edit moves it: its key is what it
;; shows and which of its like it is.
(define (shown-nodes el)
  (define seen (make-hash))
  (append
   (selections-node el)
   (table-nodes el)
   (for*/list ([s (in-list (shown-in-view el))]
               [c (in-value (flow-shown-content s))]
               [name (in-value (cond [(string? c) (string-trim c)] [(inline-image? c) (inline-image-description c)] [else ""]))]
               #:unless (equal? name ""))
     (define role (if (string? c) 'label 'image))
     (define n (hash-ref seen (cons role name) 0))
     (hash-set! seen (cons role name) (add1 n))
     (vnode (list role name n) role name #:bounds (flow-shown-bounds s)
            #:text-range (cons (flow-shown-from s) (flow-shown-to s))))))
;; Each table in view, with the rows and cells of it that are: they say where one is, and the text in them is the view's
;; own, whose places they give. A row and a column are counted in the whole table.
(define (table-nodes el)
  (define f (flow-of el))
  (define s (view el))
  (define-values (tx _w) (text-column el))
  (define x (- tx (text-view-state-scroll-x s)))
  (define t (editor-state-text (text-view-document el)))
  (define selected (if (text-view-state-corners s) (for/hasheqv ([r (in-list (ranges-of s))]) (values (sel-range-from r) #t)) (hasheqv)))
  (define rows (filter (lambda (r+y) (flow-row-table (car r+y))) (rows-in-view el f)))
  (for/list ([of-table (in-list (group-by (lambda (r+y) (flow-row-table (car r+y))) rows eq?))])
    (define table (flow-row-table (caar of-table)))
    (define row-nodes
      (for/list ([r+y (in-list of-table)])
        (define r (car r+y)) (define y (cdr r+y))
        (define cells (flow-row-cells r))
        (define index (flow-row-index r))
        (vnode (list 'table-row (flow-row-start r)) 'row #f #:row-index index
               #:bounds (rect x y (flow-row-right r) (flow-row-height r))
               #:children
               (for/list ([c (in-list cells)]
                          ;; one that goes on from a row above is told of there, or in the first row in view
                          #:when (or (= index (text-table-cell-row (flow-cell-cell c))) (eq? r+y (car of-table))))
                 (define cell (flow-cell-cell c))
                 (define from (text-table-cell-from cell)) (define to (min (rope-length t) (text-table-cell-to cell)))
                 (define (text) (if (<= from to) (rope-ref-string t from to) ""))
                 (vnode (list 'table-cell from (text-table-cell-column cell)) 'cell (text) #:bounds (rect-translate (flow-cell-bounds c) x y)
                        #:row-index index #:column-index (text-table-cell-column cell) #:text-range (cons from (max from to))
                        #:row-span (text-table-cell-row-span cell) #:column-span (text-table-cell-column-span cell)
                        #:states (if (hash-ref selected from #f) '(selected) '()) #:text text
                        #:actions (hasheq 'select (lambda (_arg) (text-view-select! el from to))))))))
    (vnode (list 'table (text-table-from table)) 'grid (word 'table) #:children row-nodes
           #:value (format "~a × ~a" (length (text-table-rows table)) (text-table-column-count table))
           #:bounds (for/fold ([b (virtual-bounds (car of-table) x)]) ([r+y (in-list (cdr of-table))]) (rect-union b (virtual-bounds r+y x))))))
(define (virtual-bounds r+y x) (rect x (cdr r+y) (flow-row-right (car r+y)) (flow-row-height (car r+y))))
;; A text has one selection for a screen reader, the main one. That there are more is said, whenever their number changes.
(define (selections-node el)
  (define n (length (ranges-of (text-view-state-of el))))
  (if (> n 1) (list (vnode 'selections 'label (word 'selections n) #:live 'polite)) '()))

;; Where the run of a line ends: after its line break, if it has one. Runs follow one another, so in a table the last line of a
;; cell has the breaks up to the next line too, which end a row and are covered cells'.
(define (run-end f l next)
  (define r (seen-line l))
  (define end (flow-row-end r))
  (define t (text-flow-text f))
  (cond
    [(not (flow-row-last? r)) end]
    [(flow-place-cell (seen-place l))
     (cond [(and next (flow-place-cell (seen-place next)) (not (regexp-match? #rx"[^\r\n]" (rope-ref-string t end (flow-row-start (seen-line next))))))
            (flow-row-start (seen-line next))]
           [else (define line (rope-offset->line t end))
                 (if (< line (rope-line-count t)) (rope-line->offset t (add1 line)) end)])]
    [(flow-row-after f r) => flow-row-start]
    [else end]))
;; The rows in view are its runs, with places counted in the whole text; the text itself is read only when asked for.
(define (text-view-semantics el)
  (define d (text-view-document el)) (define t (editor-state-text d))
  (define (inside p) (max 0 (min p (editor-state-length (text-view-document el)))))
  (define (insert! s) (dispatch! el (view-replace (context el) s #:event 'paste)))
  (semantics
   #:role 'text-input #:text (lambda () (rope->string t))
   #:states (append (if (property el 'read-only?) '(multiline read-only) '(multiline))
                    (cond [(not (property el 'completions)) '()] [(open-completions el) '(expanded)] [else '(collapsed)]))
   #:relations (let ([c (open-completions el)]) (if c (hasheq 'controls (list (completer-list c))) (hasheq)))
   #:text-runs
   (lambda ()
     (define f (flow-of el))
     (define-values (tx _w) (text-column el))
     (define n (rope-length (text-flow-text f)))
     (define lines (lines-in-view el f))
     (text-content (for/list ([l (in-list lines)] [next (in-list (append (if (pair? lines) (cdr lines) '()) '(#f)))])
                     (define r (seen-line l)) (define a (flow-row-start r))
                     (define left (flow-row-left r))
                     (text-run a (rope-ref-string (text-flow-text f) a (run-end f l next))
                               (rect (+ tx (flow-place-x (seen-place l)) left) (line-top l) (max 0 (- (flow-row-width r) left)) (flow-row-line-height r))))
                   (min n (text-view-state-anchor (view el))) (min n (text-view-state-caret (view el))) n))
   #:text-bounds (lambda (from to) (range-bounds el from to))
   #:actions
   (hasheq 'set-value (lambda (s) (text-view-select! el 0 (editor-state-length (text-view-document el))) (insert! (if (string? s) s "")))
           'replace-selection (lambda (s) (when (string? s) (insert! s)))
           'set-selection (lambda (p)
                            (when (and (pair? p) (exact-integer? (car p)) (exact-integer? (cdr p)))
                              (text-view-select! el (inside (car p)) (inside (cdr p))))))))

(define-element text-view
  #:style-names (#:parts (selection scroll-bar table-line))
  #:keeps '(document view)
  #:properties (append look-properties
                (properties [document (text-document) arrange paint accessibility #:contract editor-state?]
                            [decorations '() arrange paint accessibility #:contract (or/c decoration-source/c (listof decoration-source/c))]
                            [keymap #f #:contract (or/c #f text-keymap/c)]
                            [context-menu own-menu #:contract (or/c #f list? (takes/c (-> (or/c #f list? element?))) (takes/c (-> element? (or/c #f list? element?))))]
                            [gutter '() arrange paint #:contract (listof (cons/c symbol? (>/c 0)))]
                            [wrap? #t arrange paint #:contract boolean?] [lines #f measure #:contract (or/c #f exact-positive-integer?)] [measure #f arrange paint #:contract (or/c #f (>/c 0))]
                            [line-spacing 1.25 arrange paint #:contract (>=/c 1)] [read-only? #f accessibility #:contract boolean?] [styled? #f #:contract boolean?]
                            [typed-properties '() #:contract list?]
                            [change #f #:contract (or/c #f transaction?)]
                            [on-change #f #:contract (or/c #f (takes/c (-> editor-state? transaction? any)))]
                            [on-selection #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? exact-nonnegative-integer? any)))]
                            [on-scroll #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))]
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
  #:cursor (lambda (el x y)
             (cond [(ref el 'drag) 'text]            ; a selection being dragged, wherever it has got to
                   [(or (scroll-bar-dragged el) (on-bar? el x) (gutter-column el x) (drags-at? el x y)) 'default]
                   [else 'text]))
  #:focusable? #t
  #:relayout-boundary? #t
  #:repaint-boundary? #t
  #:damage-differences? #t
  #:overflow (lambda (el) (if (and (boxed? el) (typing? el)) focus-margin 0))   ; the ring
  #:role 'text-input
  #:semantics text-view-semantics
  #:rows shown-nodes
  ;; the choice in the list at the caret is what a screen reader is on, though the keys stay with the text
  #:active-row (lambda (el) (let ([c (open-completions el)]) (and c (signal-peek (completer-chosen c)) (focus-in (completer-list c))))))
