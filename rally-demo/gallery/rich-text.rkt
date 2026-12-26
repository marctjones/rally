#lang racket/base
;; The gallery's page of rich text (rally #363): a letter with a table in it, to type in and to change with the buttons.
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/draw.rkt" "../../rally/element.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key! shortcut-mod))
(provide (contract-out [rich-text-pages (listof page?)]))

(define before-table "An offer\nThank you for asking. These are our prices:\n")
(define after-table "They hold until the end of March.\n")
(define goods '(("Item" "For" "Price") ("Tea" "The office, each month" "30") ("Coffee" "The office, each month" "45") ("Together" "" "75")))

;; A property of the program's own: who wrote a word in review. It is shown in a colour, and typed text goes on with it.
(define (reviewed s)
  (decoration-set (for/list ([r (in-list (property-set->list (editor-state-properties s)))] #:when (eq? (third r) 'reviewer))
                    (style-range (first r) (second r) (text-style #:color 'accent)))))
;; d after what a command of rich text gives, which Undo does not take back: this is how the letter starts.
(define (written d change)
  (define tr (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f))))
  (if tr (apply-transaction d tr) d))
(define reason "This letter is saved as Markdown, which has no merged cells.")
(define (new-letter merged-cells?)
  (define d0 (text-document (string-append before-table after-table) #:extensions (list (rich-text-extension #:no-merged-cells (if merged-cells? #f reason)) (decoration-provider 'reviewer reviewed))))
  (define (step d command . args) (define-values (change _selection) (apply command (state-rich-text d) args)) (written d change))
  (define d1 (written d0 (set-paragraph-attributes (state-rich-text d0) 0 0 (hash 'align 'center 'space-after 8))))
  (define at (string-length before-table))
  (define d1* (written d1 (rich-text-change (changes-empty (editor-state-length d1)) (list (property-step (- at 8) (- at 2) 'reviewer "Ann")))))
  (define d2 (step d1* insert-table at (table-text goods #:column-widths '(120 #f 90))))
  (define (cell d row column) (text-table-cell-ref (text-table-at (state-rich-text d) at) row column))
  ;; "Together" goes over two columns, and the first row has a ground of its own
  (define d3 (if merged-cells? (step d2 merge-table-cells (text-table-cell-from (cell d2 3 0)) (text-table-cell-from (cell d2 3 1))) d2))
  (written d3
           (rich-text-change (changes-empty (editor-state-length d3))
                             (for/list ([column (in-range 3)])
                               (define end (text-table-cell-break (cell d3 0 column)))
                               (property-step end (add1 end) 'fill 'control)))))

(define (rich-text-view)
  (define document (signal (new-letter #t) #:equal? eq?))
  (define refusal (signal-map (lambda (d) (and (string? (state-merged-cells d)) (state-merged-cells d))) document))
  (define view
    (text-view document #:key 'view #:name "Offer" #:grow 1 #:styled? #t #:typed-properties '(reviewer) #:on-change (lambda (d tr) (signal-set! document d))))
  ;; command: a rich text and the first and the last place selected -> a change and a selection
  (define (run! command)
    (define ranges (selection-ranges (text-view-state-selection (text-view-state-of view))))
    (define d (text-view-document view))
    (define-values (change selection)
      (command (state-rich-text d) (apply min (map sel-range-from ranges)) (apply max (map sel-range-from ranges))))
    (define tr (rich-text-transaction d change selection #:annotations (list (cons source-annotation 'person))))
    (when tr (text-view-dispatch! view tr)))
  (define ((at-caret command . args) d from _to) (apply command d from args))
  (define (tool key label command) (button label #:key key #:action (lambda () (run! command))))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (tool 'row "Row below" (lambda (d from _to) (insert-table-row d from)))
               (tool 'column "Column after" (lambda (d from _to) (insert-table-column d from)))
               (tool 'no-row "Delete row" (at-caret delete-table-row))
               (tool 'no-column "Delete column" (at-caret delete-table-column))
               (button "Merge cells" #:key 'merge #:enabled? (signal-map not refusal) #:action (lambda () (text-view-run! view 'merge-cells)))
               (button "Split cell" #:key 'split #:action (lambda () (text-view-run! view 'split-cell)))
               (checkbox "Merged cells" #:key 'merged-cells #:checked? (signal-map not refusal)
                         #:on-change (lambda (on?) (signal-set! document (new-letter on?))))
               (text (signal-map (lambda (why) (or why "")) refusal) #:key 'why #:style-class 'secondary))
          (row #:gap 8 #:align 'center
               (button "Underline" #:key 'underline #:action (lambda () (text-view-run! view 'underline)))
               (button "Strike" #:key 'strike #:action (lambda () (text-view-run! view 'strike)))
               (button "Code" #:key 'code #:action (lambda () (text-view-run! view 'code)))
               (button "Link" #:key 'link #:action (lambda () (text-view-run! view 'link)))
               (button "Heading" #:key 'heading #:action (lambda () (text-view-run! view 'heading-2)))
               (button "Paragraph above" #:key 'above #:action (lambda () (text-view-run! view 'paragraph-above-table)))
               (button "Undo" #:key 'undo #:enabled? (signal-map (lambda (d) (history-can-undo? (state-history d))) document)
                       #:action (lambda () (text-view-run! view 'undo)))
               (button "Redo" #:key 'redo #:enabled? (signal-map (lambda (d) (history-can-redo? (state-history d))) document)
                       #:action (lambda () (text-view-run! view 'redo)))
               (text "Tab goes to the next cell, and from the last one into a new row. Drag over cells to select them whole, and copy and paste them, also from a spreadsheet."
                     #:style-class 'secondary))
          view))

;; ---- what the checks do -----------------------------------------------------------------------------

(define (letter el) (state-rich-text (text-view-document (part el 'view))))
(define (table-of el) (text-table-at (letter el) (caar (regexp-match-positions #rx"Item" (string-of el)))))
(define (string-of el) (editor-state-string (text-view-document (part el 'view))))
(define (cell-of el row column) (text-table-cell-ref (table-of el) row column))
(define (cell-text el row column)
  (define c (cell-of el row column))
  (substring (string-of el) (text-table-cell-from c) (text-table-cell-to c)))
(define (rows-of el) (length (text-table-rows (table-of el))))
(define (select-cells! hl el from to)
  (define v (part el 'view))
  (focus-on! hl v)
  (text-view-select! v (text-table-cell-from (apply cell-of el from)) (text-table-cell-to (apply cell-of el to)))
  (headless-frame! hl))

(define rich-text-page
  (page 'rich-text "Rich text" #:icon 'document
        #:about "A letter with a table in it. A word in the accent color was written in review, and so is what is typed after it. Type in the cells, add and take out rows and columns, merge cells and split them again. Select words and set underline, strike, code, a link or a heading."
        #:view rich-text-view
        #:checks
        (list
         (check "what is typed in a cell stays in it"
                (lambda (hl el)
                  (select-cells! hl el '(1 0) '(1 0)) (type! hl "Green tea")
                  (expect "the cell" (cell-text el 1 0) "Green tea")
                  (expect "the next" (cell-text el 1 1) "The office, each month")
                  (expect "rows" (rows-of el) 4)))
         (check "Tab goes through the cells, and adds a row after the last"
                (lambda (hl el)
                  (select-cells! hl el '(1 0) '(1 0))
                  (headless-key! hl 'tab) (type! hl "Us")
                  (expect "the next cell" (cell-text el 1 1) "Us")
                  (headless-key! hl 'tab #:mods '(shift)) (type! hl "Tea")
                  (expect "back" (cell-text el 1 0) "Tea")
                  (select-cells! hl el '(3 2) '(3 2))
                  (headless-key! hl 'tab) (type! hl "Milk")
                  (expect "rows" (rows-of el) 5)
                  (expect "the new row" (cell-text el 4 0) "Milk")))
         (check "whole cells are merged and split, and Undo takes back each"
                (lambda (hl el)
                  (select-cells! hl el '(1 0) '(2 0))
                  (click! hl (part el 'merge))
                  (expect "merged" (text-table-cell-row-span (cell-of el 1 0)) 2)
                  (click! hl (part el 'split))
                  (expect "split" (text-table-cell-row-span (cell-of el 1 0)) 1)
                  (click! hl (part el 'undo)) (click! hl (part el 'undo))
                  (expect "as it was" (map (lambda (r) (cell-text el r 0)) '(0 1 2 3)) (map car goods))))
         (check "typing over whole cells empties them and goes into the first"
                (lambda (hl el)
                  (select-cells! hl el '(1 0) '(2 1)) (type! hl "x")
                  (expect "the cells" (for*/list ([r '(1 2)] [c '(0 1)]) (cell-text el r c)) '("x" "" "" ""))
                  (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "Undo" (cell-text el 2 1) "The office, each month")))
         (check "whole cells are copied and pasted over others, cell by cell"
                (lambda (hl el)
                  (select-cells! hl el '(1 0) '(2 1)) (headless-key! hl #\c #:mods (list (shortcut-mod)))
                  (select-cells! hl el '(2 0) '(3 0)) (headless-key! hl #\v #:mods (list (shortcut-mod)))
                  (expect "the cells" (for*/list ([r '(1 2 3)] [c '(0 1)]) (cell-text el r c))
                          '("Tea" "The office, each month" "Tea" "The office, each month" "Coffee" "The office, each month"))
                  (expect "the rest" (cell-text el 3 2) "75")
                  (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "Undo" (cell-text el 2 0) "Coffee")))
         (check "typed text goes on with the program's own property"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define at (sub1 (cdr (first (regexp-match-positions #rx"prices:" (string-of el))))))
                  (focus-on! hl v) (text-view-select! v at at) (type! hl "x")
                  (expect "who wrote it" (hash-ref (property-set-at (editor-state-properties (text-view-document v)) at) 'reviewer #f) "Ann")))
         (check "a letter that cannot have merged cells says why"
                (lambda (hl el)
                  (click! hl (part el 'merged-cells))
                  (expect "no merged cell" (text-table-cell-column-span (cell-of el 3 0)) 1)
                  (select-cells! hl el '(1 0) '(2 0)) (click! hl (part el 'merge))
                  (expect "not merged" (text-table-cell-row-span (cell-of el 1 0)) 1)
                  (expect "why" (state-merged-cells (text-view-document (part el 'view))) reason)))
         (check "underline, a heading and a link are set on what is selected"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define at (caar (regexp-match-positions #rx"An offer" (string-of el))))
                  (focus-on! hl v) (text-view-select! v at (+ at 8)) (headless-frame! hl)
                  (click! hl (part el 'underline))
                  (expect "underlined" (hash-ref (property-set-at (editor-state-properties (text-view-document v)) at) 'underline #f) #t)
                  (click! hl (part el 'heading))
                  (expect "a heading" (hash-ref (property-set-at (editor-state-properties (text-view-document v)) at) 'heading #f) 2)
                  (click! hl (part el 'link))
                  (expect "a link" (hash-ref (property-set-at (editor-state-properties (text-view-document v)) at) 'link #f) "An offer")))
         (check "a paragraph goes above the table"
                (lambda (hl el)
                  (select-cells! hl el '(0 0) '(0 0))
                  (click! hl (part el 'above)) (focus-on! hl (part el 'view)) (type! hl "New")
                  (expect "the text" (and (regexp-match? #rx"prices:\nNew\nItem" (string-of el)) #t) #t))))
        #:gaps '()))

(define rich-text-pages (list rich-text-page))
