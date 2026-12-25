#lang racket/base
;; An editor and a grid in a view described as data (docs/DESIGN.md §11, C3; rally #407): what a person does never waits for the
;; author, nothing typed is lost whenever an answer comes, and a description that is wrong, too much or too often changes no
;; more than it should. The arithmetic of the two sides' edits alone is in tree/text-sides.rkt.
(require rackunit racket/list racket/match racket/place
         "../rally/private/description/describe.rkt" "../rally/private/description/description-view.rkt" "../rally/private/description/place-view.rkt" "../rally/private/description/view-kinds.rkt" "../rally/private/description/view-queue.rkt"
         (only-in "../rally/private/tree/view-values.rkt" description-limits [description forged] [cell-data* forged-cell])
         "../rally/private/tree/element-author.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/invoker.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/base/text-lib.rkt" (only-in "../rally/private/base/rich-text.rkt" state-rich-text text-table-at text-table-rows) "../rally/private/drawing/text-style.rkt" "../rally/private/tree/text-decoration.rkt"
         "../rally/private/elements/signal-view.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/grid-view.rkt" (only-in "../rally/private/elements/grid/selection.rkt" select!) "../rally/private/host/headless.rkt" "../rally/private/base/geom.rkt" "../rally/private/tree/drag.rkt" "../rally/private/tree/clipboard.rkt" (only-in "../rally/private/mechanisms/edit-menu.rkt" edit-menu) "../rally/private/theme/default.rkt"
         (only-in "../rally/private/entry/test-kit.rkt" wait-until))

;; A described view in a headless window. say!: the author's next description. events: what it was told since the last time.
(define (show description #:kept-keys [kept '()] #:keys [keys (hash)])
  (define told '())
  (define s (signal description #:equal? eq?))
  (define v (description-view s #:kept-keys kept #:keys keys #:on-event (lambda (e) (set! told (cons e told)))))
  (define hl (make-headless (column v) #:width 500 #:height 300 #:theme light-theme))
  (headless-frame! hl)
  (values hl (lambda (d) (signal-set! s d) (headless-frame! hl)) (lambda () (signal-view-child v))
          (lambda () (begin0 (reverse told) (set! told '()))) s))
(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl c)))
(define (focus! hl el) (root-focus! (headless-root hl) el))
(define (text-of el) (rope->string (editor-state-text (text-view-document el))))
(define (selection-main-head el) (let-values ([(from to) (text-view-selection el)]) to))
(define (cell el r c) (grid-source-cell (property el 'source) r c))
;; Runs thunk; -> how many errors callbacks raised.
(define (reports thunk)
  (define n 0)
  (parameterize ([current-invoker (lambda (thunk default _i) (with-handlers ([exn:fail? (lambda (e) (set! n (add1 n)) default)]) (thunk)))]) (thunk))
  n)

;; ---- the editor ----------------------------------------------------------------------------------------

(define (editor t #:styles [styles '()]) (editor/data (shared-text-string t) #:key 'e #:version (shared-text-version t) #:edit (shared-text-held t)
                                                      #:styles styles #:on-change 'typed #:lines 4))
(define (edits-in events) (for/list ([e (in-list events)] #:when (eq? (view-event-id e) 'typed)) (view-event-value e)))

(test-case "typing shows at once and comes back as numbered edits, not as the whole text"
  (define-values (hl say! el events s) (show (editor (shared-text "ab"))))
  (focus! hl (el)) (headless-key! hl 'end) (type! hl "cd")
  (check-equal? (text-of (el)) "abcd")
  (check-equal? (edits-in (events)) (list (text-edited 0 1 '((2 2 "c"))) (text-edited 0 2 '((3 3 "d"))))))

(test-case "no key is lost when the answers are late, passed over, out of order or never come"
  (define start (shared-text "x"))
  (define-values (hl say! el events s) (show (editor start)))
  (define view (el))
  (focus! hl view) (headless-key! hl 'end)
  (type! hl "abc")
  (define edits (edits-in (events)))
  (define answers (let loop ([t start] [es edits]) (if (null? es) '() (let ([t (shared-text-take t (car es))]) (cons t (loop t (cdr es)))))))
  (say! (editor (first answers)))
  (check-equal? (text-of (el)) "xabc" "late")
  (say! (editor (third answers)))
  (check-equal? (text-of (el)) "xabc" "the second was passed over")
  (say! (editor (second answers)))
  (check-equal? (text-of (el)) "xabc" "an older one that comes last")
  (type! hl "d")
  (check-equal? (text-of (el)) "xabcd" "and never")
  (check-eq? (el) view)
  (check-equal? (selection-main-head view) 5 "the caret stayed"))

(test-case "what the author changes meanwhile is in the text too, and is no step of the person's Undo"
  (define start (shared-text "one two"))
  (define-values (hl say! el events s) (show (editor start)))
  (focus! hl (el)) (headless-key! hl 'end) (type! hl "!")
  (define theirs (shared-text-change start "one or two"))        ; before the author has heard of the "!"
  (say! (editor theirs))
  (check-equal? (text-of (el)) "one or two!")
  (define both (for/fold ([t theirs]) ([e (in-list (edits-in (events)))]) (shared-text-take t e)))
  (check-equal? (shared-text-string both) "one or two!")
  (say! (editor both))
  (text-view-run! (el) 'undo)
  (headless-frame! hl)
  (check-equal? (text-of (el)) "one or two"))

(test-case "an author that has stopped gets a bounded number of edits, and all the rest as one when it is back"
  (define start (shared-text ""))
  (define-values (hl say! el events s) (show (editor start)))
  (focus! hl (el))
  (type! hl (make-string 130 #\a))
  (define sent (edits-in (events)))
  (check-equal? (length sent) 100)
  (check-equal? (string-length (text-of (el))) 130)
  (define t (for/fold ([t start]) ([e (in-list sent)]) (shared-text-take t e)))
  (say! (editor t))
  (define last (edits-in (events)))
  (check-equal? (map text-edited-number last) '(101))
  (check-equal? (shared-text-string (shared-text-take t (car last))) (text-of (el))))

(test-case "styles are for the author's text, and stay with their characters while the person is ahead"
  (define start (shared-text "ab"))
  (define-values (hl say! el events s) (show (editor start)))
  (focus! hl (el)) (headless-key! hl 'home) (type! hl ">")
  (say! (editor start #:styles '((0 2 strong))))
  (define marks (decoration-set->list (last (property (el) 'decorations))))
  (check-equal? (map (lambda (d) (list (decoration-from d) (decoration-to d))) marks) '((1 3)))
  ;; another text under the version it had is not taken, and its styles do not reach past the one on show
  (say! (editor/data "much longer" #:key 'e #:version 0 #:styles '((0 1 strong) (5 11 strong)) #:on-change 'typed))
  (check-equal? (text-of (el)) ">ab")
  (check-equal? (decoration-set-count (last (property (el) 'decorations))) 1))

(test-case "the selection is told with the text it is in; an editor with no #:on-change is not typed in"
  (define-values (hl say! el events s) (show (editor/data "abc" #:on-select 'chosen)))
  (focus! hl (el)) (type! hl "z")
  (check-equal? (text-of (el)) "abc")
  (events)
  (text-view-select! (el) 1 3)
  (headless-frame! hl)
  (check-match (events) (list _ ... (view-event 'chosen _ (text-selected 0 0 1 3)))))

;; ---- a text with properties, and Undo left to the author (rally #434) ----------------------------------------

(define (rich t #:undo? [undo? #f] #:can [can '(#t #f)])
  (define more (if undo? (list 'did-undo (first can) (second can)) (list #f #t #t)))
  (editor/data (shared-text-string t) #:key 'e #:properties (shared-text-properties t) #:version (shared-text-version t) #:edit (shared-text-held t)
               #:styled? #t #:on-change 'typed #:lines 6 #:on-undo (first more) #:can-undo? (second more) #:can-redo? (third more)))
(define (properties-of el) (property-set->list (editor-state-properties (text-view-document el))))
(define (taken t events) (for/fold ([t t]) ([e (in-list (edits-in events))]) (shared-text-take t e)))
;; two rows of two cells, with a line before and after
(define table-text "before
a
b

c
d


after")
(define table-properties
  (list '(0 6 bold #t) '(6 7 align center) '(8 9 ends cell) '(10 11 ends cell) '(11 12 ends row) '(13 14 ends cell) '(15 16 ends cell) '(16 17 ends row) '(17 18 ends table)))

(test-case "properties cross both ways: the person styles words, and the author has them"
  (define start (shared-text "one two" #:properties '((0 3 link "https://example.com"))))
  (define-values (hl say! el events s) (show (rich start)))
  (check-equal? (properties-of (el)) '((0 3 link "https://example.com")))
  (focus! hl (el)) (text-view-select! (el) 4 7) (text-view-run! (el) 'bold)
  (define told (events))
  (check-equal? (edits-in told) (list (rich-text-edited 0 1 '() '((4 7 bold #t)))))
  (define t (taken start told))
  (say! (rich t))
  (check-equal? (properties-of (el)) (shared-text-properties t))
  (say! (rich (shared-text-change t "one two" #:properties '((4 7 bold #t) (4 7 italic #t)))))
  (check-equal? (properties-of (el)) '((4 7 bold #t) (4 7 italic #t)))
  (headless-key! hl 'end) (type! hl "s")
  (check-match (edits-in (events)) (list (rich-text-edited 2 2 '((7 7 "s")) (list _ ...))))
  (check-equal? (text-of (el)) "one twos"))

(test-case "paragraphs and tables cross, and a table is edited as one"
  (define start (shared-text table-text #:properties table-properties))
  (define-values (hl say! el events s) (show (rich start)))
  (define (table) (text-table-at (state-rich-text (text-view-document (el))) 7))
  (check-equal? (length (text-table-rows (table))) 2)
  (focus! hl (el)) (text-view-select! (el) 15 15)
  (headless-key! hl 'tab)                                              ; from the last cell: one more row
  (check-equal? (length (text-table-rows (table))) 3)
  (type! hl "new")
  (define t (taken start (events)))
  (check-equal? (shared-text-string t) (text-of (el)))
  (check-equal? (shared-text-properties t) (properties-of (el)))
  (say! (rich t))
  (check-equal? (length (text-table-rows (table))) 3)
  (check-equal? (events) '() "an answer that says the same tells nothing"))

(test-case "Undo and Redo are events when the author keeps the history, after all that was typed"
  (define start (shared-text "a"))
  (define-values (hl say! el events s) (show (rich start #:undo? #t)))
  (focus! hl (el)) (headless-key! hl 'end) (type! hl "b")
  (text-view-run! (el) 'undo)
  (check-match (events) (list _ ... (view-event 'typed _ _) (view-event 'did-undo 'e 'undo)))
  (check-equal? (text-of (el)) "ab" "it is the author who undoes")
  (text-view-run! (el) 'redo)
  (check-equal? (events) '() "there is nothing to redo, as the author says")
  (check-equal? (hash-ref (root-edits (headless-root hl)) 'undo) #t)
  (check-equal? (hash-ref (root-edits (headless-root hl)) 'redo) #f)
  (say! (rich start #:undo? #t #:can '(#f #t)))
  (check-equal? (hash-ref (root-edits (headless-root hl)) 'redo) #t)
  ;; with more out than may be, what is typed last still comes before Undo
  (say! (rich start #:undo? #t))
  (type! hl (make-string 130 #\c))
  (events)
  (text-view-run! (el) 'undo)
  (check-match (events) (list (view-event 'typed _ _) (view-event 'did-undo _ 'undo))))

(test-case "a plain text and a rich one under one key are two editors"
  (define-values (hl say! el events s) (show (editor (shared-text "x"))))
  (define was (el))
  (say! (rich (shared-text "x" #:properties '((0 1 bold #t)))))
  (check-not-eq? (el) was)
  (check-equal? (properties-of (el)) '((0 1 bold #t))))

(test-case "an author may give the breaks of tables in any order: it is drawn, and can be typed in"
  (define kinds '(cell-paragraph cell row table))
  (for ([seed (in-range 40)])
    (random-seed seed)
    (define text (apply string-append (for/list ([_ (in-range 12)]) (if (zero? (random 3)) "word\n" "\n"))))
    (define ranges
      (append* (for/list ([ch (in-string text)] [i (in-naturals)] #:when (char=? ch #\newline))
                 (append (if (zero? (random 4)) '() (list (list i (add1 i) 'ends (list-ref kinds (random 4)))))
                         (if (zero? (random 3)) (list (list i (add1 i) 'column-span (add1 (random 10000)))) '())
                         (if (zero? (random 3)) (list (list i (add1 i) 'row-span (add1 (random 10000)))) '())))))
    (define start (shared-text text #:properties ranges))
    (check-equal? 0 (reports (lambda ()
                               (define-values (hl say! el events s) (show (rich start)))
                               (focus! hl (el)) (text-view-select! (el) (random (string-length text)) (random (string-length text)))
                               (type! hl "z") (headless-key! hl 'backspace) (headless-key! hl 'enter)
                               (define t (taken start (events)))
                               (check-equal? (shared-text-properties t) (properties-of (el)) (format "seed ~a" seed))))
                  (format "seed ~a" seed))))

;; ---- the grid ------------------------------------------------------------------------------------------

(define (sheet blocks #:version [version 0] #:edit [edit 0] #:rows [rows 100000])
  (grid/data blocks #:key 'g #:rows rows #:columns 3 #:column-names '("A" "B" "C") #:version version #:edit edit
             #:height 200 #:on-need 'need #:on-edit 'filled))
(define (block top left bottom right)
  (list top left (for/list ([r (in-range top (add1 bottom))]) (for/list ([c (in-range left (add1 right))]) (format "~a.~a" r c)))))
(define (needs events) (for/list ([e (in-list events)] #:when (eq? (view-event-id e) 'need)) (view-event-value e)))
(define (fills events) (for/list ([e (in-list events)] #:when (eq? (view-event-id e) 'filled)) (view-event-value e)))

(test-case "a grid asks for the cells in view, once, and again where it is scrolled to; what came stays"
  (define-values (hl say! el events s) (show (sheet '())))
  (match-define (list (list top left bottom right)) (needs (events)))
  (check-equal? (list top left right) '(0 0 2))
  (check-true (< 10 bottom 1000))
  (define source (property (el) 'source))
  (check-true (grid-source-loading? source 0 0))
  (check-false (grid-source-editable? source 0 0))
  (headless-frame! hl)
  (check-equal? (needs (events)) '())
  (say! (sheet (list (block top left bottom right))))
  (check-equal? (cell (el) 3 1) "3.1")
  (check-false (grid-source-loading? source 3 1))
  (grid-view-scroll-to! (el) 99999 0)
  (headless-frame! hl)
  (match-define (list (list top2 _ bottom2 _)) (needs (events)))
  (check-equal? bottom2 99999)
  (say! (sheet (list (block top2 0 bottom2 2))))
  (check-equal? (list (cell (el) 99999 2) (cell (el) 3 1)) '("99999.2" "3.1"))
  (say! (sheet '() #:version 1))
  (check-equal? (cell (el) 99999 2) "" "a new version forgets them")
  (check-equal? (length (needs (events))) 1))

(test-case "an edit of a cell shows at once and stays until the author holds it; then the author's own text counts"
  (define-values (hl say! el events s) (show (sheet (list (block 0 0 60 2)))))
  (focus! hl (el)) (grid-view-select! (el) '(cell 1 1))
  (type! hl "7") (headless-key! hl 'enter)
  (check-equal? (cell (el) 1 1) "7")
  (check-equal? (fills (events)) (list (cells-edited 0 1 '(((1 1 1 1) "7")))))
  (say! (sheet (list (block 0 0 60 2))))
  (check-equal? (cell (el) 1 1) "7" "a description from before the author had it")
  (say! (sheet '() #:edit 1))
  (check-equal? (cell (el) 1 1) "7" "held, and not sent again")
  (say! (sheet (list (list 1 1 '(("7.00")))) #:edit 1))
  (check-equal? (cell (el) 1 1) "7.00"))

(test-case "a cell's look crosses as data"
  (define bold (cell-data "x" #:align 'end #:style (cell-style #:text (text-style #:weight 'bold) #:fill 'match #:border (cell-border #:bottom (cell-line #:width 2)))
                          #:editable? #f #:overflow? #t))
  (check-true (plain-data? bold))
  (define-values (hl say! el events s) (show (sheet (list (list 0 0 (list (list bold)))))))
  (define source (property (el) 'source))
  (check-equal? (cell-style-fill (grid-source-cell-style source 0 0)) 'match)
  (check-equal? (text-style-weight (cell-style-text (grid-source-cell-style source 0 0))) 'bold)
  (check-equal? (cell-style-border (grid-source-cell-style source 0 0)) (cell-border #:bottom (cell-line #:width 2)))
  (check-equal? (list (grid-source-overflow? source 0 0) (grid-source-overflow? source 0 1)) '(#t #f))
  (check-equal? (list (grid-source-align source 0 0) (grid-source-editable? source 0 0)) '(end #f)))

;; ---- merged cells, new rows, moved columns, drag and drop (rally #434) ------------------------------------------

;; four columns; rest: more of grid/data's keywords, as a list of pairs
(define (small rows #:version [version 0] #:edit [edit 0] #:cells [cells (list (block 0 0 (sub1 rows) 3))] . rest)
  (keyword-apply grid/data (map car rest) (map cdr rest) (list cells) #:key 'g #:rows rows #:columns 4 #:version version #:edit edit
                 #:height 260 #:on-need 'need #:on-edit 'filled))
(define (sel el) (let ([s (grid-view-selection el)]) (and s (list (grid-selection-row s) (grid-selection-column s) (grid-selection-end-row s) (grid-selection-end-column s)))))
(define (of-id id events) (for/list ([e (in-list events)] #:when (eq? (view-event-id e) id)) (view-event-value e)))
(define (x-of el c) (+ (rect-x (grid-view-cell-rect el 0 c)) 20))
(define (y-of el r) (+ (rect-y (grid-view-cell-rect el r 0)) 10))
(define (drag! hl x y x2 y2) (headless-down! hl x y) (headless-move! hl (+ x 8) y) (headless-move! hl x2 y2) (headless-up! hl x2 y2))

(test-case "merged cells are one cell, and an edit of a range leaves what they hide alone"
  (define-values (hl say! el events s) (show (small 5 '(#:merges . ((1 0 2 1))))))
  (check-equal? (grid-source-merged-at (property (el) 'source) 2 1) (grid-range 1 0 2 1))
  (focus! hl (el)) (grid-view-select! (el) '(cell 0 0))
  (headless-key! hl 'down) (headless-key! hl 'down)
  (check-equal? (car (sel (el))) 3 "past the merged cell in one step")
  (select! (el) (grid-selection 0 0 2 1))
  (type! hl "x") (grid-view-commit! (el) #:all? #t)
  (define edits (of-id 'filled (events)))
  (check-equal? (cells-edited-edits (car edits)) '(((0 0 2 1) "x")))
  (say! (small 5 #:cells '() #:edit 1))                                 ; no merges any more: the hidden cells have what they had
  (check-equal? (list (cell (el) 0 0) (cell (el) 0 1) (cell (el) 1 0) (cell (el) 1 1) (cell (el) 2 0)) '("x" "x" "x" "1.1" "2.0")))

(test-case "a row that is added shows at once, takes more text, and is the author's when it says so"
  (define (with-new rows #:edit [edit 0] #:cells [cells (list (block 0 0 1 3))] #:version [version 0]) (small rows #:edit edit #:cells cells #:version version '(#:new-rows? . #t)))
  (define-values (hl say! el events s) (show (with-new 2)))
  (define (rows) (grid-source-rows (property (el) 'source)))
  (focus! hl (el)) (grid-view-select! (el) '(cell 2 0))
  (type! hl "tea") (headless-key! hl 'enter) (headless-frame! hl)
  (check-equal? (list (rows) (cell (el) 2 0) (cell (el) 2 1)) '(3 "tea" ""))
  (check-equal? (sel (el)) '(3 0 3 0) "on in the next new row")
  (type! hl "milk") (headless-key! hl 'enter) (headless-frame! hl)
  (grid-view-select! (el) '(cell 2 1)) (type! hl "5") (headless-key! hl 'enter)
  (define told (of-id 'filled (events)))
  (check-equal? (map cells-edited-edits told) '((((2 0 2 0) "tea")) (((3 0 3 0) "milk")) (((2 1 2 1) "5"))))
  (say! (with-new 2))
  (check-equal? (rows) 4 "a description from before the author had them")
  (say! (with-new 3 #:edit 1 #:cells '()))
  (check-equal? (list (rows) (cell (el) 2 0) (cell (el) 2 1) (cell (el) 3 0)) '(4 "tea" "5" "milk") "the first is held")
  (say! (with-new 4 #:edit 3 #:cells '()))
  (check-equal? (list (rows) (cell (el) 2 0) (cell (el) 2 1) (cell (el) 3 0)) '(4 "tea" "5" "milk"))
  (grid-view-select! (el) '(cell 4 0)) (type! hl "coffee") (headless-key! hl 'enter) (headless-frame! hl)
  (check-equal? (rows) 5)
  (say! (with-new 4 #:edit 4 #:cells '()))
  (check-equal? (rows) 4 "an author that has the edit and no more rows did not want it")
  ;; the rows are others while one is typed: it says of which version its place is
  (events)
  (grid-view-select! (el) '(cell 4 0)) (type! hl "late")
  (say! (with-new 7 #:edit 4 #:version 1 #:cells (list (block 0 0 6 3))))
  (headless-key! hl 'enter)
  (check-equal? (of-id 'filled (events)) (list (cells-edited 0 5 '(((4 0 4 0) "late")))))
  (check-equal? (cell (el) 4 0) "4.0"))

(test-case "columns that are dragged are the author's to move, and the selection goes with them"
  (define (movable #:edit [edit 0] #:version [version 0]) (small 3 #:edit edit #:version version '(#:on-column-move . moved)))
  (define-values (hl say! el events s) (show (movable)))
  (define (drag-first!) (headless-click! hl (x-of (el) 0) 10) (events) (drag! hl (x-of (el) 0) 10 (+ (x-of (el) 1) 70) 10))
  (drag-first!)
  (check-equal? (of-id 'moved (events)) (list (columns-moved 0 1 0 0 2)))
  (check-equal? (sel (el)) '(0 0 2 0))
  (say! (movable))
  (check-equal? (sel (el)) '(0 0 2 0) "nothing has moved yet")
  (say! (movable #:edit 1 #:version 1))
  (headless-frame! hl)
  (check-equal? (sel (el)) '(0 1 2 1))
  (drag-first!)
  (check-equal? (of-id 'moved (events)) (list (columns-moved 1 2 0 0 2)))
  (say! (movable #:edit 2 #:version 1))
  (headless-frame! hl)
  (check-equal? (sel (el)) '(0 0 2 0) "refused: held, and no new version"))

(test-case "cells are dragged with their places and text, and dropped where the description says"
  (define (sheet-with . places)
    (small 6 (cons '#:drag-cells (row-drag-description 'cells #:on-end 'ended))
           (cons '#:drop-cells (drop-description 'dropped '((value cells) text) #:places places))))
  (define-values (hl say! el events s) (show (sheet-with 'on)))
  (select! (el) (grid-selection 1 0 2 1))
  (define r (grid-view-cell-rect (el) 1 0))
  (events)
  (define (drag-edge!) (drag! hl (+ (rect-x r) 30) (+ (rect-y r) 1) (x-of (el) 2) (y-of (el) 4)))
  (drag-edge!)
  (define told (events))
  (check-equal? (of-id 'dropped told) (list (cells-dropped 0 0 'value '(cells 0 cells (1 0 2 1)) 'move '(cell 4 2))))
  (check-equal? (of-id 'ended told) '(move))
  (say! (sheet-with 'before))
  (drag-edge!)
  (check-match (of-id 'dropped (events)) (list (cells-dropped 0 0 'value _ 'move (list 'before-row (or 4 5)))))
  (define d ((property (el) 'drag-cells) 'cells (grid-range 1 0 2 1)))
  (check-equal? (drag-data-text (drag-dragged d)) "1.0\t1.1\n2.0\t2.1"))

(test-case "Copy takes cells that are there, and asks for those that are not"
  (define-values (hl say! el events s) (show (sheet (list (block 0 0 200 2)))))
  (focus! hl (el))
  (parameterize ([current-clipboard (memory-clipboard "before")])
    (define (copied) (define got #f) (request-clipboard '(text) (lambda (_form v) (set! got v))) got)
    (select! (el) (grid-selection 0 0 1 1))
    (root-perform! (headless-root hl) (car (edit-menu #:commands '(copy))))
    (check-equal? (copied) "0.0\t0.1\n1.0\t1.1")
    (events)
    (select! (el) (grid-selection 0 0 300 0))
    (root-perform! (headless-root hl) (car (edit-menu #:commands '(copy))))
    (check-equal? (copied) "0.0\t0.1\n1.0\t1.1" "not with holes in it")
    (check-not-false (member '(0 0 300 0) (needs (events))))
    (say! (sheet (list (block 201 0 300 2))))
    (root-perform! (headless-root hl) (car (edit-menu #:commands '(copy))))
    (check-equal? (length (regexp-split #rx"\n" (copied))) 301)))

;; ---- authors that are trusted with nothing -----------------------------------------------------------------

(test-case "what is malformed or too much is refused whole, and the last good view stays"
  (define-values (hl say! el events s) (show (column/data (editor (shared-text "good")) (sheet (list (block 0 0 60 2))))))
  (define (parts) (element-children (el)))
  (define before (parts))
  (define (raw kind . props) (forged kind #f (apply hasheq props) '()))
  (define wide (make-list 3 "x"))
  (define bad
    (list (raw 'editor 'text 7)
          (raw 'editor 'text "a" 'on-change 'typed)                            ; no version
          (raw 'editor 'text "a" 'on-change void 'version 1)
          (raw 'editor 'text "abc" 'styles '((0 4 strong)))
          (raw 'editor 'text "abc" 'styles '((2 1 strong)))
          (raw 'editor 'text "abc" 'styles '((0 1 "strong")))
          (raw 'editor 'text "abc" 'styles '(0 . 1))
          (raw 'editor 'text "a" 'completions void)
          (raw 'editor 'text "a" 'styled? #t)
          (raw 'editor 'text "a" 'properties '((0 2 bold #t)))
          (raw 'editor 'text "a" 'properties '((0 1 bold 7)))
          (raw 'editor 'text "a" 'properties '((0 1 bold)))
          (raw 'editor 'text "a" 'properties '((0 1 "bold" #t)))
          (raw 'editor 'text "a" 'properties '((0 1 mine) . 2))
          (raw 'editor 'text "a\n" 'properties '((1 2 indent-start 1e300)))
          (raw 'editor 'text "a\n" 'properties '((1 2 ends chapter)))
          (raw 'editor 'text "a\n" 'properties '((1 2 row-span 100000000)))
          (raw 'editor 'text "a\n" 'properties '((1 2 column-widths (0))))
          (raw 'editor 'text "a\n" 'properties '((1 2 fill "no colour")))
          (raw 'editor 'text "a" 'properties (list (list 0 1 'mine (make-string 1000000 #\a))))
          (raw 'editor 'text (make-string 20001 #\a) 'properties (for/list ([i 20001]) (list i (add1 i) 'mine i)))
          (raw 'editor 'text "a" 'version -1)
          (raw 'editor 'text (make-string (add1 (hash-ref description-limits 'characters)) #\a))
          (raw 'grid 'rows +inf.0 'columns 1)
          (raw 'grid 'rows (expt 10 12) 'columns 1)
          (raw 'grid 'rows 1 'columns 1 'cells '((0 0 (("a" "b")))))            ; past the last column
          (raw 'grid 'rows 1 'columns 1 'cells '((1 0 (("a")))))
          (raw 'grid 'rows 1 'columns 1 'cells '((0 0 ((7)))))
          (raw 'grid 'rows 1 'columns 1 'cells '((0 0 "a")))
          (raw 'grid 'rows 1 'columns 1 'column-widths (hash 0 +inf.0))
          (raw 'grid 'rows 1 'columns 1 'column-widths (hash 0 +nan.0))
          (raw 'grid 'rows 1 'columns 1 'column-width 0)
          (raw 'grid 'rows 1 'columns 1 'row-height 0.001)
          (raw 'grid 'rows 1 'columns 1 'source void)
          (raw 'grid 'rows 3 'columns 3 'merges '((0 0 3 1)))
          (raw 'grid 'rows 3 'columns 3 'merges '((0 0 1)))
          (raw 'grid 'rows 3 'columns 3 'merges '((1 1 0 0)))
          (raw 'grid 'rows 3 'columns 3 'merges '((0 0 2 0) (1 1 1 2) (2 0 2 1)))        ; the first and the last overlap
          (raw 'grid 'rows 3000 'columns 3 'merges (for/list ([r 2001]) (list r 0 r 1)))
          (raw 'grid 'rows 3 'columns 3 'new-rows? #t)
          (raw 'grid 'rows 3 'columns 3 'drag-cells void)
          (raw 'grid 'rows 3 'columns 3 'drop-cells '(on))
          (raw 'grid 'rows 1 'columns 1 'earlier '())                          ; view-queue.rkt's own
          (raw 'grid 'rows 1 'columns 1 'lost #t)
          (raw 'grid 'rows 1 'columns 1 'cells (list (list 0 0 (list (list (forged-cell "a" 'plain 'start (hasheq 'color "no such colour") #t #f))))))
          (raw 'grid 'rows 1 'columns 1 'cells (list (list 0 0 (list (list (forged-cell "a" 'plain 'start (hasheq 'size +nan.0) #t #f))))))
          (raw 'grid 'rows 1 'columns 1 'cells (list (list 0 0 (list (list (forged-cell 7 'plain 'start #f #t #f))))))
          (raw 'grid 'rows 1000000 'columns 3 'cells (list (list 0 0 (make-list 40000 wide))))    ; more cells than there may be
          (raw 'grid 'rows 1000 'columns 1 'cells (make-list 1001 '(0 0 ())))))
  (for ([b (in-list bad)] [i (in-naturals)])
    (define n (reports (lambda () (say! (column/data (text/data "new") b)))))
    (check-equal? n 1 (format "number ~a is reported" i))
    (check-equal? (parts) before (format "number ~a changes nothing" i)))
  (check-equal? (text-of (first (parts))) "good")
  (check-equal? (cell (second (parts)) 3 1) "3.1"))

(test-case "the limits are for a whole description, not for each of its parts"
  (define half (make-string 600000 #\a))
  (check-not-exn (lambda () (check-view (column/data (editor/data half)))))
  (check-exn #rx"at most 1000000 characters" (lambda () (check-view (column/data (editor/data half) (editor/data half))))))

(test-case "what comes faster than it is drawn is joined: every cell that was sent is there, in what waits is a bounded number"
  (define q (for/fold ([q empty-queue]) ([r (in-range 200)]) (queue-add q (weigh-view (sheet (list (block r 0 r 2)))))))
  (check-true (<= (length (queue-list q)) most))
  (define-values (hl say! el events s) (show (sheet '())))
  (for ([r (in-range 200)]) (signal-set! s (sheet (list (block r 0 r 2)))))       ; with no frame between them
  (headless-frame! hl)
  (for ([r (in-list '(0 19 20 100 199))]) (check-equal? (cell (el) r 1) (format "~a.1" r)))
  ;; of two for one place the later counts, and a version before the last one says nothing
  (define (last-of . ds) (checked-view (for/fold ([a (weigh-view (car ds))]) ([d (in-list (cdr ds))]) (joined a (weigh-view d)))))
  (define twice (last-of (sheet '((0 0 (("old"))))) (sheet '((0 0 (("new")))))))
  (check-false (hash-has-key? (description-properties twice) 'earlier))
  (check-equal? (hash-ref (description-properties (last-of (sheet '() #:version 2) (sheet '() #:version 1))) 'version) 2))

(test-case "more cells than may wait: the oldest go, and the grid asks for those it needs"
  (define rows 33000)
  (define (part i) (sheet (list (list (* i rows) 0 (make-list rows '("a" "b" "c")))) #:rows 1000000))
  (define all (for/fold ([a (weigh-view (part 0))]) ([i (in-range 1 5)]) (joined a (weigh-view (part i)))))
  (define props (description-properties (checked-view all)))
  (check-true (hash-ref props 'lost))
  (check-true (<= (for*/sum ([p (in-list (cons (cons 0 (hash-ref props 'cells)) (hash-ref props 'earlier '())))] [b (in-list (cdr p))]) (* 3 (length (third b))))
                  (hash-ref description-limits 'cells))))

(test-case "a place that never pauses does not stop the window, and what it sends last is drawn"
  (define-values (ours theirs) (place-channel))
  (define v (place-view ours))
  (define hl (make-headless (column v) #:width 400 #:height 300 #:theme light-theme))
  (for ([i (in-range 3000)]) (place-channel-put theirs (column/data (sheet (list (block (modulo i 50) 0 (modulo i 50) 2))) (text/data (number->string i)))))
  (define (kids) (element-children (signal-view-child v)))
  (wait-until hl (lambda () (and (= (length (kids)) 2) (equal? (property (second (kids)) 'text) "2999"))))
  (for ([r (in-list '(0 25 49))]) (check-equal? (cell (first (kids)) r 0) (format "~a.0" r)))
  ;; Also keeps the author's end until here: Racket may drop what is still unread on a channel whose other end is gone.
  (place-channel-put theirs (column/data (text/data "after")))
  (wait-until hl (lambda () (and (= (length (kids)) 1) (equal? (property (first (kids)) 'text) "after")))))

;; ---- keys the program keeps ----------------------------------------------------------------------------------

(test-case "a kept key is the program's, whatever the description binds; the others are the view's"
  (define pressed 0)
  (define-values (hl say! el events s)
    (show (editor/data "" #:key 'e #:version 0 #:on-change 'typed #:keys (hash 'f9 'mine 'f8 'theirs))
          #:kept-keys '(f9 (control #\w)) #:keys (hash 'f9 (lambda () (set! pressed (add1 pressed))))))
  (focus! hl (el))
  (headless-key! hl 'f9) (headless-key! hl 'f8)
  (check-equal? pressed 1)
  (check-equal? (map view-event-id (events)) '(theirs))
  (type! hl "w")
  (check-equal? (text-of (el)) "w"))

(test-case "of a table that is too large to keep, the cells far from the view go, and are asked for again (#497)"
  (define (part i) (list (list (* i 30000) 0 (make-list 30000 '("a" "b" "c")))))      ; 90,000 cells of the 200,000 that are kept
  (define-values (hl say! el events s) (show (sheet (part 0))))
  (say! (sheet (part 1)))
  (check-equal? (list (cell (el) 20000 0) (cell (el) 40000 0)) '("a" "a") "two are kept whole")
  (say! (sheet (part 2)))
  (check-equal? (cell (el) 0 0) "a" "in view")
  (check-equal? (cell (el) 70000 0) "a" "just sent")
  (check-equal? (list (cell (el) 20000 0) (cell (el) 40000 0)) '("" ""))
  (events)
  (grid-view-scroll-to! (el) 40000 0) (headless-frame! hl)
  (match-define (list (list top _ bottom _)) (needs (events)))
  (check-true (<= top 40000 bottom)))

(test-case "the frozen rows of a described grid are asked for wherever the view is (#497)"
  (define (frozen blocks #:version [version 0])
    (grid/data blocks #:key 'g #:rows 100000 #:columns 3 #:version version #:height 200 #:frozen-rows 2 #:on-need 'need))
  (define-values (hl say! el events s) (show (frozen '())))
  (events)
  (grid-view-scroll-to! (el) 50000 0) (headless-frame! hl)
  (events)
  (say! (frozen '() #:version 1))
  (define asked (needs (events)))
  (check-not-false (member '(0 0 1 2) asked) (format "~s" asked))
  (check-not-false (for/or ([a (in-list asked)]) (<= (first a) 50000 (third a)))))

(test-case "and the frozen columns, with those of the frozen rows (#478)"
  (define (frozen blocks #:version [version 0])
    (grid/data blocks #:key 'g #:rows 1000 #:columns 500 #:version version #:height 200 #:frozen-rows 1 #:frozen-columns 2 #:on-need 'need))
  (define-values (hl say! el events s) (show (frozen '())))
  (events)
  (grid-view-scroll-to! (el) 500 300) (headless-frame! hl)
  (events)
  (say! (frozen '() #:version 1))
  (define asked (needs (events)))
  (define (asked-for? r c) (for/or ([a (in-list asked)]) (and (<= (first a) r (third a)) (<= (second a) c (fourth a)))))
  (check-true (and (asked-for? 0 0) (asked-for? 0 300) (asked-for? 500 1) (asked-for? 500 300)) (format "~s" asked))
  (check-false (asked-for? 500 150)))
