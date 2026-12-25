#lang racket/base
;; Rich text (rally #363): paragraph attributes and tables on line breaks, read whatever the breaks say, kept whole by
;; every edit, changed by the commands, and undone by source in any order.
(require rackunit racket/list racket/string "../main.rkt" "../rich-text.rkt" "gen.rkt")

(define (doc string . ranges)
  (rich-text (string->rope string) (for/fold ([ps empty-property-set]) ([r (in-list ranges)]) (apply property-set-put ps r))))
(define (string-of d) (rope->string (rich-text-rope d)))
(define (props-at d pos) (property-set-at (rich-text-properties d) pos))
;; a rich text after a change, or itself when there is none
(define (changed d c) (if c (let-values ([(d* _back) (change-apply c d)]) d*) d))
(define-syntax-rule (do d command arg ...) (let-values ([(c _sel) (command d arg ...)]) (changed d c)))
(define (edit d from to string [steps '()] #:merged-cells? [merged? #t])
  (define-values (c _moved)
    (keep-tables-whole d (rich-text-change (changes-single (rope-length (rich-text-rope d)) from to string) steps) #:merged-cells? merged?))
  (changed d c))

(define (cell-string d c) (substring (string-of d) (text-table-cell-from c) (text-table-cell-to c)))
;; the rows of the table at pos: for each cell that is seen its text, or (list text rows columns) when it is merged
(define (look d [pos 2])
  (define t (text-table-at d pos))
  (and t
       (for/list ([r (in-list (text-table-rows t))])
         (for/list ([c (in-list (text-table-row-cells r))])
           (define spans (list (text-table-cell-row-span c) (text-table-cell-column-span c)))
           (if (equal? spans '(1 1)) (cell-string d c) (cons (cell-string d c) spans))))))
;; what each character is and says, to compare two rich texts
(define (whole d) (list (string-of d) (for/list ([i (in-range (string-length (string-of d)))]) (props-at d i))))
(define (place d row column [pos 2]) (text-table-cell-from (text-table-cell-ref (text-table-at d pos) row column)))

;; "x", a table of two rows and two columns from 2 to 13, and "y"
(define small (do (doc "x\ny") insert-table 2 (table-text '(("a" "b") ("c" "d")))))
;; the same place, with three rows and three columns
(define three (do (doc "x\ny") insert-table 2 (table-text '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i")))))

;; ---- what a view asks -----------------------------------------------------------------------------------

(test-case "the cells between two corners, in either order, and widened by a merged one"
  (define (between d a b)
    (define t (text-table-at d 2))
    (map (lambda (c) (cell-string d c)) (text-table-cells-between t (apply text-table-cell-ref t a) (apply text-table-cell-ref t b))))
  (check-equal? (between three '(0 0) '(1 1)) '("a" "b" "d" "e"))
  (check-equal? (between three '(1 1) '(0 0)) '("a" "b" "d" "e"))
  (check-equal? (between three '(0 2) '(1 1)) '("b" "c" "e" "f"))
  (check-equal? (between three '(2 2) '(2 2)) '("i"))
  (define merged (do three merge-table-cells (place three 1 1) (place three 1 2)))
  (check-equal? (length (between merged '(0 1) '(1 1))) 3 "the merged cell brings the third column with it"))

(test-case "a paragraph above a table, also at the start of a text"
  (define first (do (doc "") insert-table 0 (table-text '(("a" "b")))))
  (define-values (c sel) (insert-paragraph-above-table first 1))
  (define d (changed first c))
  (check-equal? (string-of d) (string-append "\n" (string-of first)))
  (check-equal? (props-at d 0) (hash))
  (check-false (text-table-at d 0))
  (check-equal? (look d 1) '(("a" "b")))
  (check-equal? (sel-range-head (selection-main sel)) 0)
  (check-equal? (call-with-values (lambda () (insert-paragraph-above-table (doc "x") 0)) list) '(#f #f)))

;; ---- paragraphs -----------------------------------------------------------------------------------------

(test-case "attributes are on the break, and a key that is not known stays"
  (define d (changed (doc "one\ntwo\nthree") (set-paragraph-attributes (doc "one\ntwo\nthree") 5 5 (hash 'align 'center 'paragraph-name "p2"))))
  (check-equal? (props-at d 7) (hash 'align 'center 'paragraph-name "p2"))
  (define ps (text-paragraphs d 0 13))
  (check-equal? (map text-paragraph-from ps) '(0 4 8))
  (check-equal? (map text-paragraph-to ps) '(3 7 13))
  (check-equal? (map text-paragraph-break ps) '(3 7 #f))
  (check-equal? (text-paragraph-attributes (second ps)) (hash 'align 'center))
  (check-equal? (text-paragraph-properties (second ps)) (hash 'align 'center 'paragraph-name "p2"))
  (check-equal? (length (text-paragraphs d 0 4)) 1 "one that only starts at the end is not among them")
  (check-equal? (length (text-paragraphs d 4 4)) 1)
  (define off (changed d (set-paragraph-attributes d 4 7 (hash 'align #f))))
  (check-equal? (props-at off 7) (hash 'paragraph-name "p2"))
  (check-false (set-paragraph-attributes d 4 7 (hash 'align 'center)) "nothing to do"))

(test-case "a value that an attribute cannot have"
  (for ([wrong (in-list '((align left) (indent-start -1) (space-before "1") (list-level 0) (ends cell) (row-span 2)))])
    (check-exn exn:fail:contract? (lambda () (set-paragraph-attributes (doc "a\n") 0 0 (hash (first wrong) (second wrong))))))
  (check-true (paragraph-attribute? 'indent-first -12.5))
  (define odd (doc "a\n" '(1 2 align left) '(1 2 list-level 2)))
  (check-equal? (text-paragraph-attributes (car (text-paragraphs odd 0 0))) (hash 'list-level 2) "read past"))

(test-case "the last paragraph gets a break when it gets an attribute"
  (define d (doc "one\ntwo"))
  (check-equal? (string-of (changed d (set-paragraph-attributes d 0 7 (hash 'align 'end)))) "one\ntwo\n")
  (check-equal? (props-at (changed d (set-paragraph-attributes d 0 7 (hash 'align 'end))) 7) (hash 'align 'end))
  (check-false (set-paragraph-attributes d 5 5 (hash 'align #f)))
  (check-equal? (whole (changed (doc "") (set-paragraph-attributes (doc "") 0 0 (hash 'list-level 1)))) (whole (doc "\n" '(0 1 list-level 1)))))

(test-case "Enter copies what the paragraph's break says; joining keeps the break that is left"
  (define d (doc "abcd\nef\n" '(4 5 align center) '(4 5 mine 7) '(2 5 bold #t) '(7 8 align end)))
  (define two (edit d 2 2 "\n"))
  (check-equal? (string-of two) "ab\ncd\nef\n")
  (check-equal? (props-at two 2) (hash 'align 'center 'mine 7))
  (check-equal? (props-at two 5) (hash 'align 'center 'mine 7 'bold #t))
  (check-equal? (whole (edit two 2 3 "")) (whole d) "joined again")
  (define joined (edit d 4 5 ""))
  (check-equal? (string-of joined) "abcdef\n")
  (check-equal? (props-at joined 6) (hash 'align 'end))
  ;; what the change says itself is stronger
  (check-equal? (props-at (edit d 2 2 "\n" (list (property-step 2 3 'align 'justify))) 2) (hash 'align 'justify 'mine 7)))

(test-case "text typed between the breaks of two empty paragraphs is not given what they say"
  (define d (doc "\n\n" '(0 2 align center)))
  (check-equal? (whole (edit d 1 1 "a")) (whole (doc "\na\n" '(0 1 align center) '(2 3 align center)))))

;; ---- tables, read ---------------------------------------------------------------------------------------

(test-case "a table and the places in it"
  (check-equal? (string-of small) "x\na\nb\n\nc\nd\n\n\ny")
  (define t (text-table-at small 2))
  (check-equal? (list (text-table-from t) (text-table-to t) (text-table-break t) (text-table-column-count t)) '(2 13 12 2))
  (check-equal? (look small) '(("a" "b") ("c" "d")))
  (check-equal? (map text-table-row-break (text-table-rows t)) '(6 11))
  (for ([pos (in-list '(2 3 4 5 7 8 9 10))] [want (in-list '((0 0) (0 0) (0 1) (0 1) (1 0) (1 0) (1 1) (1 1)))])
    (define c (text-table-cell-at t pos))
    (check-equal? (list (text-table-cell-row c) (text-table-cell-column c)) want (format "at ~a" pos)))
  (for ([pos (in-list '(0 1 6 11 12 13))]) (check-false (text-table-cell-at t pos) (format "at ~a" pos)))
  (for ([pos (in-list '(0 1 13 14))]) (check-false (text-table-at small pos) (format "at ~a" pos)))
  (check-equal? (text-table-from (text-table-at small 12)) 2)
  (check-equal? (text-table-column-widths t) '(#f #f)))

(test-case "two tables one after the other are two"
  (define d (do small insert-table 13 (table-text '(("e")))))
  (check-equal? (look d 2) '(("a" "b") ("c" "d")))
  (check-equal? (look d 13) '(("e"))))

(test-case "uneven rows, spans that do not fit and missing breaks read as some table"
  (check-equal? (look (doc "a\n\nb\nc\n\n\n" '(1 2 ends cell) '(2 3 ends row) '(4 5 ends cell) '(6 7 ends cell) '(7 8 ends row) '(8 9 ends table)) 0)
                '(("a" "") ("b" "c")))
  (check-equal? (look (doc "\n" '(0 1 ends table)) 0) '(("")) "no rows")
  (check-equal? (look (doc "a\nb\nplain\n" '(1 2 ends cell) '(3 4 ends cell)) 0) '(("a" "b")) "no row's break, and no table's")
  (check-equal? (look (doc "a\nb\n" '(1 2 ends cell) '(3 4 ends row)) 0) '(("a" "b")) "text that only the row's break ends")
  (check-equal? (look (doc "a\nb\n" '(1 2 ends cell-paragraph) '(3 4 ends table)) 0) '(("a\nb")))
  (check-false (look (doc "a\n" '(1 2 ends page)) 0) "a break that ends something else")
  ;; a span is cut where the table ends, and before a cell with text
  (define (spans . steps) (look (changed small (rich-text-change (changes-empty 14) (for/list ([s (in-list steps)]) (apply property-step s))))))
  (check-equal? (spans '(3 4 row-span 9)) '(("a" "b") ("c" "d")))
  (check-equal? (spans '(10 11 column-span 5) '(10 11 row-span 5)) '(("a" "b") ("c" "d")))
  (check-equal? (spans '(3 4 column-span zero)) '(("a" "b") ("c" "d")))
  (check-equal? (look (edit (changed small (rich-text-change (changes-empty 14) (list (property-step 3 4 'row-span 9)))) 7 8 "")) '((("a" 2 1) "b") ("d"))))

;; Whether t has a cell for each place, none in two, and all of its text in a cell that is seen.
(define (check-table d t)
  (define columns (text-table-column-count t))
  (define cells (append-map text-table-row-cells (text-table-rows t)))
  (check-equal? (for/sum ([c (in-list cells)]) (* (text-table-cell-row-span c) (text-table-cell-column-span c))) (* columns (length (text-table-rows t))))
  (for* ([r (in-range (length (text-table-rows t)))] [c (in-range columns)])
    (check-not-false (memq (text-table-cell-ref t r c) cells)))
  (define seen (apply + (for/list ([c (in-list cells)]) (count-text (cell-string d c)))))
  (check-equal? seen (count-text (substring (string-of d) (text-table-from t) (text-table-to t))))
  (check-equal? (length (text-table-column-widths t)) columns))
(define (count-text s) (for/sum ([ch (in-string s)]) (if (memv ch '(#\newline #\return)) 0 1)))

(test-case "any properties on any breaks are read"
  (run-property "garbage" #:runs 400 #:seed 11
    (lambda (rng run)
      (define s (string-append* (for/list ([_ (in-range (random 30 rng))]) (list-ref '("a" "\n" "\n" "\n" "\r\n") (random 5 rng)))))
      (define n (string-length s))
      (define d
        (rich-text (string->rope s)
                   (for/fold ([ps empty-property-set]) ([_ (in-range (random 40 rng))])
                     (define from (random (add1 n) rng))
                     (define to (min n (+ from (random 4 rng))))
                     (define key (list-ref '(ends ends ends row-span column-span column-widths) (random 6 rng)))
                     (property-set-put ps from to key
                                       (case key
                                         [(ends) (list-ref '(cell cell row table cell-paragraph other) (random 6 rng))]
                                         [(column-widths) (list-ref '((1 2 3) () 5 (a 2)) (random 4 rng))]
                                         [else (list-ref '(0 1 2 3 1000 x) (random 6 rng))])))))
      (for ([pos (in-range (add1 n))])
        (define t (text-table-at d pos))
        (when t (check-table d t) (check-true (<= (text-table-from t) pos (sub1 (text-table-to t))))
          (text-table-cell-at t pos))))))

;; ---- kept whole -------------------------------------------------------------------------------------------

(test-case "a deletion of some of a table empties cells, one of all of it takes it out"
  (check-equal? (look (edit small 4 8 "")) '(("a" "") ("" "d")))
  (check-equal? (look (edit small 4 8 "z")) '(("a" "z") ("" "d")))
  (check-equal? (whole (edit small 2 13 "")) (whole (doc "x\ny")))
  (check-equal? (string-of (edit small 0 14 "")) "")
  (check-equal? (look (edit small 5 6 "")) '(("a" "b") ("c" "d")) "a cell's break alone")
  (check-equal? (whole (edit small 12 13 "")) (whole small) "the table's break alone")
  (check-equal? (look (edit small 9 14 "")) '(("a" "b") ("c" "")) "from a cell to after the table")
  (check-equal? (string-of (edit small 9 14 "")) "x\na\nb\n\nc\n\n\n\n"))

(test-case "the paragraph before a table does not run into it"
  (check-equal? (whole (edit small 1 2 "")) (whole small) "Backspace at the start of the first cell")
  (check-equal? (string-of (edit small 1 3 "")) "x\n\nb\n\nc\nd\n\n\ny")
  (define gone (edit small 0 3 ""))
  (check-equal? (string-of gone) "\nb\n\nc\nd\n\n\ny" "a paragraph that goes as a whole")
  (check-equal? (look gone 0) '(("" "b") ("c" "d")))
  (check-equal? (string-of (edit small 0 3 "z")) "z\n\nb\n\nc\nd\n\n\ny")
  (define empty-before (do (doc "\ny") insert-table 1 (table-text '(("a")))))
  (check-equal? (look (edit empty-before 0 1 "") 0) '(("a"))))

(test-case "a line break put into a cell ends a paragraph of it"
  (check-equal? (look (edit small 2 2 "one\ntwo\n")) '(("one\ntwo\na" "b") ("c" "d")))
  (check-equal? (map text-paragraph-ends (text-paragraphs (edit small 3 3 "\n") 2 5)) '(cell-paragraph cell))
  (define blank (do (doc "x\ny") insert-table 2 (table-text '(("" "" "")))))
  (check-equal? (look (edit blank 3 3 "\n")) '(("" "\n" "")) "between breaks that say the same")
  (define typed (edit blank 3 3 "a"))
  (check-equal? (props-at typed 3) (hash) "a letter there ends nothing")
  (define table (table-text '(("p" "q"))))
  (define pasted (edit small 3 3 (styled-text-string table) (for/list ([r (in-list (styled-text-properties table))]) (property-step (+ 3 (first r)) (+ 3 (second r)) (third r) (fourth r)))))
  (check-equal? (look pasted) '(("ap\nq\n\n\n" "b") ("c" "d")) "a table pasted into a cell"))

(test-case "a program's data on a cell's break is not copied by Enter, the paragraph's attributes are"
  (define d (changed small (rich-text-change (changes-empty 14) (list (property-step 3 4 'mine 1) (property-step 3 4 'align 'end)))))
  (define two (edit d 2 2 "\n"))
  (check-equal? (props-at two 2) (hash 'ends 'cell-paragraph 'align 'end))
  (check-equal? (props-at two 4) (hash 'ends 'cell 'mine 1 'align 'end)))

(test-case "random edits leave the table's rows and columns, or take it out"
  (run-property "kept whole" #:runs 500 #:seed 12
    (lambda (rng run)
      (for/fold ([d three]) ([step (in-range 12)])
        (define n (rope-length (rich-text-rope d)))
        (define from (random (add1 n) rng))
        (define to (if (zero? (random 3 rng)) (+ from (random (add1 (- n from)) rng)) (min n (+ from (random 4 rng)))))
        (define ins (list-ref '("" "" "z" "\n" "q\nr" "s\n") (random 6 rng)))
        (define next (edit d from to ins))
        (define at (for/first ([i (in-range (rope-length (rich-text-rope next)))] #:when (hash-ref (props-at next i) 'ends #f)) i))
        (when at
          (define t (text-table-at next at))
          (define says (format "run ~a step ~a: ~s ~s ~s" run step from to ins))
          (check-not-false (text-table-break t) says)
          ;; text put on the empty line of a row's or the table's break is one more cell or row, and nothing goes
          (check-equal? (length (filter text-table-row-break (text-table-rows t))) 3 says)
          (check-true (>= (text-table-column-count t) 3) says)
          (check-table next t)
          (check-false (for/or ([i (in-range (text-table-to t) (rope-length (rich-text-rope next)))]) (hash-ref (props-at next i) 'ends #f)) says))
        next))))

;; ---- the commands -------------------------------------------------------------------------------------------

(test-case "a table is put between the parts of a paragraph, and not into a table"
  (define d (doc "abcd\n" '(4 5 align center)))
  (define-values (c sel) (insert-table d 2 (table-text '(("" "")) #:column-widths '(30 40))))
  (define d* (changed d c))
  (check-equal? (string-of d*) "ab\n\n\n\n\ncd\n")
  (check-equal? (list (props-at d* 2) (props-at d* 9)) (list (hash 'align 'center) (hash 'align 'center)))
  (check-equal? (selection-ranges sel) (list (caret 3)))
  (check-equal? (text-table-column-widths (text-table-at d* 3)) '(30 40))
  (define-values (none _sel) (insert-table small 3 (table-text '(("a")))))
  (check-false none)
  (check-exn exn:fail:contract? (lambda () (insert-table d 0 (styled-text "a\n" '())))))

(test-case "rows and columns are put in and taken out"
  (check-equal? (look (do small insert-table-row 2)) '(("a" "b") ("" "") ("c" "d")))
  (check-equal? (look (do small insert-table-row 2 #:where 'before)) '(("" "") ("a" "b") ("c" "d")))
  (check-equal? (look (do small insert-table-row 7)) '(("a" "b") ("c" "d") ("" "")))
  (check-equal? (look (do small insert-table-column 2)) '(("a" "" "b") ("c" "" "d")))
  (check-equal? (look (do small insert-table-column 2 #:where 'before)) '(("" "a" "b") ("" "c" "d")))
  (check-equal? (look (do small insert-table-column 4)) '(("a" "b" "") ("c" "d" "")))
  (check-equal? (look (do small delete-table-row 2)) '(("c" "d")))
  (check-equal? (look (do small delete-table-row 7)) '(("a" "b")))
  (check-equal? (look (do small delete-table-column 2)) '(("b") ("d")))
  (check-equal? (look (do small delete-table-column 4)) '(("a") ("c")))
  (check-equal? (whole (do small delete-table 9)) (whole (doc "x\ny")))
  (check-equal? (whole (do (do small delete-table-row 2) delete-table-row 2)) (whole (doc "x\ny")) "the last row takes the table")
  (check-equal? (whole (do (do small delete-table-column 2) delete-table-column 2)) (whole (doc "x\ny")))
  (define-values (none sel) (delete-table-row small 0))
  (check-equal? (list none sel) '(#f #f)))

(test-case "the caret goes to the new row or column, and to a cell that is left"
  (define (goes-to command d . args)
    (define-values (c sel) (apply command d args))
    (define cell (text-table-cell-at (text-table-at (changed d c) 2) (sel-range-head (selection-main sel))))
    (list (text-table-cell-row cell) (text-table-cell-column cell)))
  (check-equal? (goes-to insert-table-row small 4) '(1 1))
  (check-equal? (goes-to insert-table-column small 9) '(1 2))
  (check-equal? (goes-to delete-table-row small 9) '(0 1))
  (check-equal? (goes-to delete-table-column small 9) '(1 0))
  (check-equal? (goes-to merge-table-cells small 9 2) '(0 0)))

(test-case "column widths follow the columns"
  (define d (do (doc "x\ny") insert-table 2 (table-text '(("a" "b")) #:column-widths '(10 20))))
  (define (widths d) (text-table-column-widths (text-table-at d 2)))
  (check-equal? (widths (do d insert-table-column 4)) '(10 20 20))
  (check-equal? (widths (do d insert-table-column 2 #:where 'before)) '(10 10 20))
  (check-equal? (widths (do d delete-table-column 2)) '(20)))

(test-case "cells are merged with the text of each, and split"
  (define merged (do small merge-table-cells 2 9))
  (check-equal? (look merged) '((("a\nb\nc\nd" 2 2)) ()))
  (check-equal? (look (do merged split-table-cell 2)) '(("a\nb\nc\nd" "") ("" "")))
  (check-equal? (look (do small merge-table-cells 4 9)) '(("a" ("b\nd" 2 1)) ("c")))
  (check-equal? (look (do small merge-table-cells 9 7)) '(("a" "b") (("c\nd" 1 2))))
  (define-values (one _sel) (merge-table-cells small 2 3))
  (check-false one "one cell")
  (define-values (outside _sel2) (merge-table-cells small 2 0))
  (check-false outside)
  (define-values (apart _sel3) (split-table-cell small 2))
  (check-false apart "not merged")
  ;; what a merged cell among them reaches is taken in
  (define wide (do three merge-table-cells (place three 1 0) (place three 1 1)))
  (check-equal? (look (do wide merge-table-cells (place wide 0 1) (place wide 1 1))) '((("a\nb\nd\ne" 2 2) "c") ("f") ("g" "h" "i"))))

(test-case "the attributes of a paragraph go with it into a merged cell, and an empty cell adds nothing"
  (define d (changed small (rich-text-change (changes-empty 14) (list (property-step 3 4 'align 'center) (property-step 3 4 'mine 1) (property-step 5 6 'align 'end)
                                                                      (property-step 5 6 'mine 2) (property-step 4 5 'bold #t)))))
  (define merged (do d merge-table-cells 2 4))
  (check-equal? (look merged) '((("a\nb" 1 2)) ("c" "d")))
  (check-equal? (props-at merged 3) (hash 'ends 'cell-paragraph 'align 'center))
  (check-equal? (props-at merged 4) (hash 'bold #t))
  (check-equal? (props-at merged 5) (hash 'ends 'cell 'align 'end 'mine 1 'column-span 2))
  (check-equal? (hash-ref (props-at merged 6) 'mine) 2 "a cell's data stays on its break")
  (define blank (edit small 2 3 ""))
  (check-equal? (look (do blank merge-table-cells 2 3)) '((("b" 1 2)) ("c" "d"))))

(test-case "a row or a column that goes through a merged cell changes its size"
  (define tall (do three merge-table-cells (place three 0 0) (place three 1 0)))     ; rows 0 and 1 of column 0
  (check-equal? (look tall) '((("a\nd" 2 1) "b" "c") ("e" "f") ("g" "h" "i")))
  (check-equal? (look (do tall insert-table-row (place tall 0 1))) '((("a\nd" 3 1) "b" "c") ("" "") ("e" "f") ("g" "h" "i")))
  (check-equal? (look (do tall insert-table-row (place tall 0 0))) '((("a\nd" 2 1) "b" "c") ("e" "f") ("" "" "") ("g" "h" "i")) "after all of its rows")
  (check-equal? (look (do tall delete-table-row (place tall 1 1))) '(("a\nd" "b" "c") ("g" "h" "i")))
  (check-equal? (look (do tall delete-table-row (place tall 0 1))) '(("a\nd" "e" "f") ("g" "h" "i")) "its first row: it goes on in the next")
  (check-equal? (look (do tall delete-table-row (place tall 0 0))) '(("g" "h" "i")) "all of its rows")
  (define wide (do three merge-table-cells (place three 0 0) (place three 0 1)))
  (check-equal? (look (do wide insert-table-column (place wide 1 0))) '((("a\nb" 1 3) "c") ("d" "" "e" "f") ("g" "" "h" "i")))
  (check-equal? (look (do wide delete-table-column (place wide 1 1))) '(("a\nb" "c") ("d" "f") ("g" "i")))
  (check-equal? (look (do wide delete-table-column (place wide 1 0))) '(("a\nb" "c") ("e" "f") ("h" "i")))
  (define all (do three merge-table-cells (place three 0 0) (place three 1 1)))
  (check-equal? (look (do all delete-table-column (place all 2 0))) '((("a\nb\nd\ne" 2 1) "c") ("f") ("h" "i")))
  (check-equal? (look (do all delete-table-row (place all 1 2))) '((("a\nb\nd\ne" 1 2) "c") ("g" "h" "i"))))

(test-case "a cell that goes on in the next row takes what is on its break with it"
  (define tall (do three merge-table-cells (place three 0 0) (place three 1 0)))
  (define at (text-table-cell-break (text-table-cell-ref (text-table-at tall 2) 0 0)))
  (define d (changed tall (rich-text-change (changes-empty (rope-length (rich-text-rope tall)))
                                            (list (property-step at (add1 at) 'fill "red") (property-step at (add1 at) 'mine 5)))))
  (define moved (do d delete-table-row (place d 0 1)))
  (check-equal? (text-table-cell-properties (text-table-cell-ref (text-table-at moved 2) 0 0)) (hash 'ends 'cell 'fill "red" 'mine 5)))

(test-case "a program's data stays on the break it is on, and is on no new one"
  (define n 14)
  (define d (changed small (rich-text-change (changes-empty n) (for/list ([at (in-list '(3 5 6 8 10 11 12))]) (property-step at (add1 at) 'mine at)))))
  (define (data d) (for*/list ([i (in-range (rope-length (rich-text-rope d)))] [v (in-value (hash-ref (props-at d i) 'mine #f))] #:when v) v))
  (define (row-data d) (map (lambda (r) (hash-ref (text-table-row-properties r) 'mine #f)) (text-table-rows (text-table-at d 2))))
  (check-equal? (data (do d insert-table-row 7)) '(3 5 6 8 10 11 12))
  (check-equal? (row-data (do d insert-table-row 7)) '(6 11 #f))
  (check-equal? (data (do d insert-table-column 4)) '(3 5 6 8 10 11 12))
  (check-equal? (row-data (do d insert-table-column 4)) '(6 11))
  (check-equal? (data (do d delete-table-row 7)) '(3 5 6 12))
  (check-equal? (data (do d delete-table-column 4)) '(3 6 8 11 12))
  (check-equal? (row-data (do d delete-table-column 4)) '(6 11))
  ;; the same value on neighbours, whose ranges are then one
  (define same (changed (do (doc "x\ny") insert-table 2 (table-text '(("" "") ("" ""))))
                        (rich-text-change (changes-empty 10) (list (property-step 2 9 'mine 0)))))
  (check-equal? (length (data (do same insert-table-column 2))) 7)
  (check-equal? (length (data (do same insert-table-row 2))) 7))

(test-case "without merged cells none come in, and nothing of the text is lost"
  (define merged (do small merge-table-cells 2 9))
  (define-values (none _sel) (merge-table-cells small 2 9 #:merged-cells? #f))
  (check-false none)
  (define t (text-table-at merged 2))
  (define slice (property-set-slice (rich-text-properties merged) (text-table-from t) (text-table-to t)))
  (define copy (styled-text (substring (string-of merged) (text-table-from t) (text-table-to t)) slice))
  (check-equal? (look (do (doc "x\ny") insert-table 2 copy)) (look merged))
  (check-equal? (look (do (doc "x\ny") insert-table 2 copy #:merged-cells? #f)) '(("a\nb\nc\nd" "") ("" "")))
  (define steps (for/list ([r (in-list slice)]) (property-step (+ 2 (first r)) (+ 2 (second r)) (third r) (fourth r))))
  (check-equal? (look (edit (doc "x\ny") 2 2 (styled-text-string copy) steps)) (look merged))
  (check-equal? (look (edit (doc "x\ny") 2 2 (styled-text-string copy) steps #:merged-cells? #f)) '(("a\nb\nc\nd" "") ("" ""))))

(test-case "a command makes an uneven table even"
  (define uneven (doc "a\n\nb\nc\n\n\n" '(1 2 ends cell) '(1 2 row-span 7) '(2 3 ends row) '(4 5 ends cell) '(6 7 ends cell) '(7 8 ends row) '(8 9 ends table)))
  (define d (do uneven insert-table-row 3))
  (check-equal? (look d 0) '(("a" "") ("b" "c") ("" "")))
  (check-equal? (string-of d) "a\n\n\nb\nc\n\n\n\n\n\n")
  (define open (doc "a\nb\nplain" '(1 2 ends cell) '(3 4 ends cell)))
  (check-equal? (look (do open insert-table-column 0) 0) '(("a" "" "b")))
  (check-equal? (string-of (do open insert-table-column 0)) "a\n\nb\n\n\nplain"))

;; ---- an editor state, and undo ----------------------------------------------------------------------------

(define sources '(ann bob program))
(define queues (for/list ([source (in-list sources)]) (undo-queue source (lambda (s) (eq? s source)))))
(define (state-with d) (make-editor-state (rich-text-rope d) #:properties (rich-text-properties d)
                                          #:extensions (list (rich-text-extension) (history-extension #:queues queues))))
(define (by source) (list (cons source-annotation source)))
(define (now s) (whole (state-rich-text s)))
(define (state-dispatch* s tr) (if tr (state-dispatch s tr) s))

(test-case "the filter keeps tables whole, the caret stays where the typing went, and undo gives back what was"
  (define s (state-with small))
  (define typed (state-dispatch s (make-transaction s #:changes '((4 8 "zz")) #:selection (selection-cursor 6) #:annotations (by 'ann))))
  (check-equal? (look (state-rich-text typed)) '(("a" "zz") ("" "d")))
  (check-equal? (selection-ranges (editor-state-selection typed)) (list (caret 6)))
  (check-equal? (now (state-dispatch typed (undo-transaction typed #:queue (first queues)))) (now s))
  ;; the undo of a new row takes out breaks of a table, and passes the filter
  (define-values (c sel) (insert-table-row (state-rich-text s) 2))
  (define more (state-dispatch s (rich-text-transaction s c sel #:annotations (by 'ann))))
  (check-equal? (look (state-rich-text more)) '(("a" "b") ("" "") ("c" "d")))
  (check-equal? (now (state-dispatch more (undo-transaction more #:queue (first queues)))) (now s))
  (check-false (rich-text-transaction s #f)))

;; Typing in bold text sets the style on each character. Joined into one step of undo, those are one range of each property:
;; else each key would work through all the keys before it.
(test-case "a long run of styled typing is one step that sets each property once (#406)"
  (define s (make-editor-state "ab" #:extensions (list history-field)))
  (define (typed s i)
    (define at (add1 i))
    (state-dispatch s (make-transaction s #:changes (list (list at at "x")) #:selection (selection-cursor (add1 at))
                                        #:effects (list (effect set-property-effect (list at (add1 at) 'bold #t))
                                                        (effect set-property-effect (list at (add1 at) 'reviewer "Ann")))
                                        #:annotations (list (cons user-event-annotation 'typing) (cons time-annotation (* 50 i))))))
  (define all (for/fold ([s s]) ([i 100]) (typed s i)))
  (define undone (state-dispatch all (undo-transaction all)))
  (check-equal? (now undone) (now s))
  (define redo (redo-transaction undone))
  (define (sets tr) (for/list ([e (in-list (transaction-effects tr))] #:when (effect-of? e set-property-effect)) (effect-value e)))
  (check-equal? (sort (sets redo) symbol<? #:key third) '((1 101 bold #t) (1 101 reviewer "Ann")))
  (check-equal? (now (state-dispatch undone redo)) (now all)))

(test-case "Redo of a joined step gives typed text the styles it had, also at an edge that the step had moved (#425)"
  (define (edited s ch . effects) (state-dispatch s (make-transaction s #:changes ch #:effects effects #:annotations (cons (cons group-annotation 'run) (by 'ann)))))
  (define start (state-with (doc "abcdef" '(1 4 bold #t))))
  (define all (edited (edited start '() (effect remove-property-effect '(1 3 bold))) '((3 3 "x"))))
  (check-equal? (props-at (state-rich-text all) 3) (hash))
  (define undone (state-dispatch all (undo-transaction all #:queue (first queues))))
  (check-equal? (now undone) (now start))
  (check-equal? (now (state-dispatch undone (redo-transaction undone #:queue (first queues)))) (now all)))

(test-case "random edits joined into one step: undone and done again they are what they were (#425)"
  (run-property "grouped edits" #:runs 600 #:seed 16
    (lambda (rng run)
      (define (one-of . l) (list-ref l (random (length l) rng)))
      ;; text put in, taken out or put in place of other, and a style set or taken off, of what went in, what is beside it, or both
      (define (edited s source)
        (define n (editor-state-length s))
        (define a (random (add1 n) rng))
        (define b (min n (+ a (one-of 0 0 0 1 3))))
        (define str (one-of "" "x" "yz"))
        (define new (+ (- n (- b a)) (string-length str)))
        (define from (max 0 (- a (random 3 rng))))
        (define to (min new (+ a (string-length str) (random 3 rng))))
        (define key (one-of 'bold 'reviewer))
        (state-dispatch s (make-transaction s #:changes (list (list a b str))
                                            #:effects (cond [(or (>= from to) (= 0 (random 3 rng))) '()]
                                                            [(= 0 (random 2 rng)) (list (effect remove-property-effect (list from to key)))]
                                                            [else (list (effect set-property-effect (list from to key (one-of "Ann" "Bob"))))])
                                            #:annotations (cons (cons group-annotation source) (by source)))))
      (define (several s source) (for/fold ([s s]) ([_ (in-range (add1 (random 6 rng)))]) (edited s source)))
      (define (undo s q) (state-dispatch* s (undo-transaction s #:queue q)))
      (define (redo s q) (state-dispatch* s (redo-transaction s #:queue q)))
      (define ann (first queues))
      (define start (state-with (doc "abcdefghi" '(1 4 bold "Ann") '(2 6 reviewer "Bob") '(6 9 bold "Bob"))))
      (define mine (several start 'ann))
      (define back (undo mine ann))
      (check-equal? (now back) (now start) "undone")
      (check-equal? (now (redo back ann)) (now mine) "done again")
      ;; and once more, as the step was not recorded anew
      (check-equal? (now (redo (undo (redo back ann) ann) ann)) (now mine) "and again"))))

(test-case "a rich text beside other data in one history is done again as it was too (#425)"
  (define (step h v text-change)
    (define c (parts-change text-change #f))
    (define-values (after _back) (change-apply c v))
    (values (history-record h c v #:group 'run) after))
  (define v0 (vector-immutable (doc "abcdef" '(1 4 bold #t)) 'other))
  (define-values (h1 v1) (step empty-history v0 (rich-text-change (changes-empty 6) (list (property-step 1 3 'bold #f #f)))))
  (define-values (h2 v2) (step h1 v1 (rich-text-change (changes-single 6 3 3 "x"))))
  (define-values (h3 undo _s) (history-undo h2 v2))
  (define-values (v3 _b) (change-apply undo v2))
  (check-equal? (whole (vector-ref v3 0)) (whole (vector-ref v0 0)))
  (define-values (_h4 redo _s2) (history-redo h3 v3))
  (define-values (v4 _b2) (change-apply redo v3))
  (check-equal? (whole (vector-ref v4 0)) (whole (vector-ref v2 0))))

(test-case "typing in many places and styles, as one step, is undone and done again, also past another's"
  (run-property "styled typing" #:runs 300 #:seed 15
    (lambda (rng run)
      (define (one-of . l) (list-ref l (random (length l) rng)))
      ;; as typing in styled text does: what goes in has a value of each property, or none
      (define (edited s source)
        (define at (random (add1 (editor-state-length s)) rng))
        (define str (one-of "x" "yz"))
        (define to (+ at (string-length str)))
        (define (style key) (if (= 0 (random 4 rng)) (effect remove-property-effect (list at to key)) (effect set-property-effect (list at to key (one-of "Ann" "Bob")))))
        (state-dispatch s (make-transaction s #:changes (list (list at at str)) #:effects (list (style 'bold) (style 'reviewer))
                                            #:annotations (cons (cons group-annotation source) (by source)))))
      (define start (state-with (doc "abcdef" '(1 4 bold "Ann") '(2 6 reviewer "Bob"))))
      (define (several s source) (for/fold ([s s]) ([_ (in-range (add1 (random 6 rng)))]) (edited s source)))
      (define mine (several start 'ann))
      (define back (state-dispatch* mine (undo-transaction mine #:queue (first queues))))
      (check-equal? (now back) (now start))
      (check-equal? (now (state-dispatch* back (redo-transaction back #:queue (first queues)))) (now mine))
      (define both (several mine 'bob))
      (define without (state-dispatch* both (undo-transaction both #:queue (first queues))))
      (check-equal? (now (state-dispatch* without (redo-transaction without #:queue (first queues)))) (now both))
      (check-equal? (now (state-dispatch* without (undo-transaction without #:queue (second queues)))) (now start)))))
(test-case "a last column of each of two sources is taken back in either order"
  (define (add s source)
    (define d (state-rich-text s))
    (define-values (c sel) (insert-table-column d (place d 0 (sub1 (text-table-column-count (text-table-at d 2))))))
    (state-dispatch s (rich-text-transaction s c sel #:annotations (by source))))
  (define s (state-with small))
  (define both (add (add s 'ann) 'bob))
  (for ([order (in-list (list (take queues 2) (reverse (take queues 2))))])
    (define one (state-dispatch both (undo-transaction both #:queue (first order))))
    (check-equal? (look (state-rich-text one)) '(("a" "b" "") ("c" "d" "")))
    (check-equal? (now (state-dispatch one (undo-transaction one #:queue (second order)))) (now s))))

;; A random edit of the state by a source: a command on a random cell, typing, a deletion, or an attribute.
(define (random-step s rng)
  (define d (state-rich-text s))
  (define n (rope-length (rich-text-rope d)))
  (define pos (random (add1 n) rng))
  (define pos2 (random (add1 n) rng))
  (define source (list-ref sources (random 3 rng)))
  (define where (if (zero? (random 2 rng)) 'before 'after))
  (define-values (c sel)
    (case (random 14 rng)
      [(0 1) (insert-table-row d pos #:where where)]
      [(2 3) (insert-table-column d pos #:where where)]
      [(4) (delete-table-row d pos)]
      [(5) (delete-table-column d pos)]
      [(6 7) (merge-table-cells d pos pos2)]
      [(8) (split-table-cell d pos)]
      [(9) (if (zero? (random 4 rng)) (delete-table d pos) (values #f #f))]
      [(10) (insert-table d pos (table-text '(("u" "") ("" "v"))))]
      [(11) (values (set-paragraph-attributes d pos pos (hash 'align (list-ref '(center end) (random 2 rng)) 'mine (random 3 rng))) (editor-state-selection s))]
      [else (values #f #f)]))
  (state-dispatch s
                  (if c
                      (rich-text-transaction s c sel #:annotations (by source))
                      (make-transaction s #:changes (list (list (min pos pos2) (min n (max (min pos pos2) (if (zero? (random 4 rng)) (max pos pos2) (+ 2 (min pos pos2)))))
                                                                (list-ref '("" "w" "\n" "k\nl") (random 4 rng))))
                                        #:annotations (by source)))))
(define (check-tables s)
  (define d (state-rich-text s))
  (let loop ([pos 0])
    (when (< pos (rope-length (rich-text-rope d)))
      (define t (text-table-at d pos))
      (when t (check-table d t))
      (loop (if t (text-table-to t) (add1 pos))))))

(test-case "random commands and edits by three sources, undone in any order, give back the start, and are tables all the way"
  (run-property "tables, undone in any order" #:runs 300 #:seed 13
    (lambda (rng run)
      (define start (state-with three))
      (define edited (for/fold ([s start]) ([_ (in-range (+ 2 (random 9 rng)))]) (define s2 (random-step s rng)) (check-tables s2) s2))
      (let loop ([s edited] [left queues])
        (cond
          [(null? left) (check-equal? (now s) (now start) (format "run ~a" run))]
          [else
           (define q (list-ref left (random (length left) rng)))
           (define tr (undo-transaction s #:queue q))
           (define s2 (and tr (state-dispatch s tr)))
           (when s2 (check-tables s2))
           ;; what one source can no longer undo may be there again when another has undone something
           (loop (or s2 s) (if s2 queues (remq q left)))])))))

(test-case "undone and done again, one source at a time, it is what it was"
  (run-property "tables, redone" #:runs 200 #:seed 14
    (lambda (rng run)
      (define edited (for/fold ([s (state-with three)]) ([_ (in-range (+ 2 (random 6 rng)))]) (random-step s rng)))
      (define q (list-ref queues (random 3 rng)))
      (define undo (undo-transaction edited #:queue q))
      (when undo
        (define undone (state-dispatch edited undo))
        (define redo (redo-transaction undone #:queue q))
        (check-not-false redo)
        (check-equal? (now (state-dispatch undone redo)) (now edited))))))

(test-case "one place set by two sources: the later value stands until it is undone too"
  ;; the size of a merged cell is one number, so when the earlier of two columns goes, the later one's number stays
  (define wide (do three merge-table-cells (place three 0 0) (place three 0 1)))
  (define (add s source)
    (define-values (c sel) (insert-table-column (state-rich-text s) (place (state-rich-text s) 1 0)))
    (state-dispatch s (rich-text-transaction s c sel #:annotations (by source))))
  (define s (state-with wide))
  (define both (add (add s 'ann) 'bob))
  (check-equal? (first (look (state-rich-text both))) '(("a\nb" 1 4) "c"))
  (define one (state-dispatch both (undo-transaction both #:queue (first queues))))
  (check-equal? (first (look (state-rich-text one))) '(("a\nb" 1 3) "c") "cut before the cell with text")
  (check-equal? (now (state-dispatch one (undo-transaction one #:queue (second queues)))) (now s)))

;; ---- pages (rally #436) -------------------------------------------------------------------------------------

;; the paragraphs that start a page
(define (page-starts d)
  (for/list ([p (in-list (text-paragraphs d 0 (rope-length (rich-text-rope d))))]
             #:when (hash-ref (text-paragraph-attributes p) 'page-break-before #f))
    (substring (string-of d) (text-paragraph-from p) (text-paragraph-to p))))
(define two-pages (doc "one\ntwo two\nthree\n" '(11 12 page-break-before #t)))

(test-case "a page break stays where the paragraph starts that it was said of"
  (check-equal? (page-starts two-pages) '("two two"))
  (check-equal? (page-starts (edit two-pages 7 7 "\n")) '("two") "divided")
  (check-equal? (page-starts (edit two-pages 7 7 "\n\n")) '("two") "divided twice")
  (check-equal? (page-starts (edit two-pages 4 4 "\n")) '("") "Enter at its start puts an empty paragraph first")
  (check-equal? (page-starts (edit two-pages 11 11 "\nnew")) '("two two") "Enter at its end")
  (check-equal? (page-starts (edit two-pages 5 6 "WW")) '("tWWo two") "typing")
  (check-equal? (page-starts (edit two-pages 3 4 "")) '() "joined to the one before, which starts none")
  (check-equal? (page-starts (edit two-pages 11 12 "")) '("two twothree") "the next one joined to it")
  (check-equal? (page-starts (edit two-pages 0 4 "")) '("two two") "the one before goes")
  (check-equal? (page-starts (edit two-pages 4 12 "")) '() "it goes as a whole")
  (check-equal? (page-starts (edit two-pages 5 14 "")) '("tree") "it is joined to what is left of the next")
  (check-equal? (page-starts (edit two-pages 7 7 "\n" (list (property-step 8 9 'page-break-before #t))))
                '("two") "what is said of another place holds beside it"))

(test-case "two edits in one change leave one page break of a paragraph that both divide"
  (define-values (c _moved) (keep-tables-whole two-pages (rich-text-change (changes 18 '((5 5 "\n") (7 7 "\n"))))))
  (check-equal? (string-of (changed two-pages c)) "one\nt\nwo\n two\nthree\n")
  (check-equal? (page-starts (changed two-pages c)) '("t")))

(test-case "a page break is put in, and undone"
  (define plain (doc "one two\nthree" '(7 8 align center)))
  (define-values (c sel) (insert-page-break plain 4 4))
  (define after (changed plain c))
  (check-equal? (string-of after) "one \ntwo\nthree")
  (check-equal? (page-starts after) '("two"))
  (check-equal? (map (lambda (p) (hash-ref (props-at after p) 'align #f)) '(4 8)) '(center center))
  (check-equal? (sel-range-head (selection-main sel)) 5)
  (define-values (_d back) (change-apply c plain))
  (check-equal? (whole (changed after back)) (whole plain))
  (check-equal? (page-starts (do plain insert-page-break 4 6)) '("o") "in place of a selection")
  (check-equal? (string-of (do plain insert-page-break 4 6)) "one \no\nthree")
  (define at-start (do plain insert-page-break 8 8))
  (check-equal? (list (string-of at-start) (page-starts at-start)) '("one two\nthree\n" ("three")) "the last paragraph gets a break to say it on")
  (define told (do (doc "one\ntwo\n") insert-page-break 4 4))
  (check-equal? (list (string-of told) (page-starts told)) '("one\ntwo\n" ("two")) "a paragraph that starts there is only told so")
  (check-equal? (page-starts (do told insert-page-break 4 4)) '() "and the second time not to")
  (define at-end (do (doc "one") insert-page-break 3 3))
  (check-equal? (list (string-of at-end) (page-starts at-end)) '("one\n\n" (""))))

(test-case "a table has no page break, and one put into a paragraph that starts a page leaves that with the first part"
  (define small (table-text '(("a" "b"))))
  (define with-table (do two-pages insert-table 7 small))
  (check-equal? (page-starts with-table) '("two"))
  (define in-table (do (doc "x\n") insert-table 0 small))
  (check-equal? (call-with-values (lambda () (insert-page-break in-table 1 1)) list) '(#f #f)))
