#lang racket/base
;; Tables and paragraphs copied, pasted and converted (rally #363): HTML and RTF with tables, plain text with tabs, cells put over
;; cells, and what other programs write, also when it is broken or made to do harm.
(require rackunit racket/list racket/string "../main.rkt" "../rich-text.rkt")

(define (doc-of st) (rich-text (string->rope (styled-text-string st)) (property-set-paste empty-property-set 0 (styled-text-properties st))))
(define (string-of d) (rope->string (rich-text-rope d)))
(define (props d) (for/list ([i (in-range (string-length (string-of d)))]) (property-set-at (rich-text-properties d) i)))
(define (whole st) (define d (doc-of st)) (list (string-of d) (props d)))
(define (cell-string d c) (substring (string-of d) (text-table-cell-from c) (text-table-cell-to c)))
;; the rows of the table at pos: for each cell that is seen its text, or (list text rows columns) when it is merged
(define (look d [pos 0])
  (define t (text-table-at d pos))
  (and t
       (for/list ([r (in-list (text-table-rows t))])
         (for/list ([c (in-list (text-table-row-cells r))])
           (define spans (list (text-table-cell-row-span c) (text-table-cell-column-span c)))
           (if (equal? spans '(1 1)) (cell-string d c) (cons (cell-string d c) spans))))))
(define (html s) (html->styled-text s #:rich? #t))
(define (rtf s) (rtf->styled-text s #:rich? #t))
(define (html-look s) (look (doc-of (html s))))
(define (widths-of st) (text-table-column-widths (text-table-at (doc-of st) 0)))
(define (changed d command . args)
  (define-values (change _selection) (apply command d args))
  (if change (let-values ([(d* _back) (change-apply change d)]) d*) d))
(define (place d row column [pos 0]) (text-table-cell-from (text-table-cell-ref (text-table-at d pos) row column)))
(define (all d) (rich-text-slice d 0 (string-length (string-of d))))

(define three (doc-of (table-text '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i")))))
(define merged (changed three merge-table-cells (place three 0 1) (place three 1 2)))

;; ---- written and read again -------------------------------------------------------------------------------

(define examples
  (list (table-text '(("a" "b") ("c" "d")))
        (table-text '(("" "") ("" "x")) #:column-widths '(120 45))
        (table-text (list (list "two\nparagraphs" (styled-text "bold" '((0 4 bold #t))))))
        (all merged)
        (styled-text "one\ntwo\n" '((3 4 align center) (3 4 space-after 8) (7 8 indent-start 24) (7 8 indent-first -12)))
        (styled-text-join (list (styled-text "before\n" '()) (table-text '(("a" "b"))) (styled-text "after" '())))
        (styled-text-join (list (table-text '(("a" "b"))) (styled-text "\n" '()) (table-text '(("c" "d")))))))

(test-case "what is written is read again"
  (for ([e (in-list examples)])
    (check-equal? (whole (html (styled-text->html e))) (whole e)))
  ;; RTF says how wide every column is
  (for ([e (in-list examples)])
    (define got (rtf (styled-text->rtf e)))
    (define (without-widths st) (styled-text (styled-text-string st) (filter (lambda (r) (not (eq? (third r) 'column-widths))) (styled-text-properties st))))
    (check-equal? (whole (without-widths got)) (whole (without-widths e))))
  (check-equal? (widths-of (rtf (styled-text->rtf (second examples)))) '(120 45))
  (define filled (table-text '(("a"))))
  (define with-fill (styled-text (styled-text-string filled) (cons '(1 2 fill "#ffee00") (styled-text-properties filled))))
  (check-equal? (whole (html (styled-text->html with-fill))) (whole with-fill))
  (check-equal? (hash-ref (property-set-at (rich-text-properties (doc-of (rtf (styled-text->rtf with-fill)))) 1) 'fill #f) "#ffee00")
  ;; a level of a list is kept in HTML
  (define level (styled-text "x\ny" '((1 2 list-level 2))))
  (check-equal? (whole (html (styled-text->html level))) (whole level)))

(test-case "without rich?, tables are lines as they were"
  (check-equal? (styled-text-string (html->styled-text (styled-text->html (first examples)))) "a\tb\nc\td")
  (check-equal? (styled-text-properties (html->styled-text (styled-text->html (fifth examples)))) '())
  (check-equal? (styled-text-string (rtf->styled-text (styled-text->rtf (first examples)))) "a\tb\nc\td\n"))

(test-case "plain text: a row is a line with tabs, whatever its cells have in them"
  (check-equal? (styled-text->string (table-text '(("a" "b") ("two\nlines" "a\ttab")))) "a\tb\ntwo lines\ta tab")
  (check-equal? (styled-text->string (all merged)) "a\tb c e f\t\nd\t\t\ng\th\ti")
  (check-equal? (styled-text->string (styled-text "a\nb\n" '())) "a\nb\n"))

;; ---- HTML as programs write it -----------------------------------------------------------------------------

(test-case "HTML's merged cells, placed as a browser places them"
  (check-equal? (html-look "<table><tr><td rowspan=2>a<td colspan=2>b<tr><td>c<td>d</table>") '((("a" 2 1) ("b" 1 2)) ("c" "d")))
  (check-equal? (html-look "<table><tr><td rowspan=0>a<td>b<tr><td>c<tr><td>d</table>") '((("a" 3 1) "b") ("c") ("d")))
  (check-equal? (html-look "<table><tr><td>a<tr><td>b<td>c</table>") '(("a" "") ("b" "c"))))

(test-case "a spreadsheet's table: widths, fills and what is not in a cell"
  (define st (html (string-append "<table><caption>Prices</caption><colgroup><col width=80><col style='width:30pt' span=2></colgroup>"
                                  "<tr><td bgcolor=yellow>a</td><td style='background:#0F0'>b</td><td style='background-color:rgb(1, 2,3)'>c</td></tr></table>x")))
  (define d (doc-of st))
  (check-equal? (string-of d) "Prices\na\nb\nc\n\n\nx")
  (check-equal? (look d 7) '(("a" "b" "c")))
  (check-equal? (text-table-column-widths (text-table-at d 7)) '(80 40 40))
  (check-equal? (for/list ([c 3]) (hash-ref (text-table-cell-properties (text-table-cell-ref (text-table-at d 7) 0 c)) 'fill #f)) '("#ffff00" "#00ff00" "#010203")))

(test-case "a table in a cell is lines in it, and a table that is not closed ends with the text"
  (check-equal? (html-look "<table><tr><td><table><tr><td>a<td>b</table><td>c</table>") '(("a\tb" "c")))
  (check-equal? (html-look "<table><tr><td>a<td>b") '(("a" "b")))
  (check-equal? (html-look "<table><td>a</td></tr></td><td>b") '(("a" "b")))
  (check-equal? (look (doc-of (html "<table></table>"))) #f)
  (check-equal? (html-look "<table><tr><td>a<td style='display:none'>b<td>c</table>") '(("a" "c"))))

(test-case "attributes of paragraphs from CSS"
  (define (attributes s) (first (reverse (cons (hash) (filter (lambda (h) (positive? (hash-count h))) (props (doc-of (html s))))))))
  (check-equal? (attributes "<p style='text-align:center;margin:0 0 6pt 1in'>a</p><p>b</p>") (hash 'align 'center 'space-after 8 'indent-start 96))
  (check-equal? (attributes "<div align=right><p>a</p></div>b") (hash 'align 'end))
  (check-equal? (attributes "<p style='margin-left:-20px;text-indent:-20px;margin-right:10%'>a</p>b") (hash 'indent-first -20))
  (check-equal? (attributes "<p style='margin-left:999999px'>a</p>b") (hash 'indent-start 2000)))

;; ---- RTF as programs write it -------------------------------------------------------------------------------

(test-case "RTF's merged cells: by flags, and by a cell that is as wide as two"
  (define (row . parts) (string-append "\\trowd" (string-append* parts)))
  (check-equal? (look (doc-of (rtf (string-append "{\\rtf1 " (row "\\clvmgf\\cellx1000\\cellx2000") "\\pard\\intbl a\\cell b\\cell\\row"
                                                  (row "\\clvmrg\\cellx1000\\cellx2000") "\\pard\\intbl\\cell c\\cell\\row\\pard after}"))))
                '((("a" 2 1) "b") ("c")))
  (check-equal? (look (doc-of (rtf (string-append "{\\rtf1 " (row "\\cellx2010") "\\intbl a\\cell\\row" (row "\\cellx1000\\cellx2000") "\\intbl b\\cell c\\cell\\row}"))))
                '((("a" 1 2)) ("b" "c")))
  (check-equal? (look (doc-of (rtf (string-append "{\\rtf1 " (row "\\clmgf\\cellx1000\\clmrg\\cellx2000\\cellx3000") "\\intbl a\\cell\\cell b\\cell\\row"
                                                  (row "\\cellx1000\\cellx2000\\cellx3000") "\\intbl c\\cell d\\cell e\\cell\\row}"))))
                '((("a" 1 2) "b") ("c" "d" "e")))
  ;; a cell that goes on and has text all the same keeps it
  (check-equal? (look (doc-of (rtf (string-append "{\\rtf1 " (row "\\cellx1000") "\\intbl a\\cell\\row" (row "\\clvmrg\\cellx1000") "\\intbl b\\cell\\row}")))) '(("a") ("b"))))

(test-case "an RTF table without a row's end, or without edges"
  (check-equal? (look (doc-of (rtf "{\\rtf1 \\intbl a\\cell b\\cell}"))) '(("a" "b")))
  (check-equal? (string-of (doc-of (rtf "{\\rtf1 x\\par \\intbl a\\cell\\row\\pard y}"))) "x\na\n\n\ny"))

;; ---- input made to do harm -----------------------------------------------------------------------------------

(test-case "sizes are bounded, and what is too large is read as lines"
  (check-equal? (html-look "<table><tr><td rowspan=999999 colspan=999999>a</table>") '(("a")))
  (check-equal? (html-look "<table><tr><td rowspan=99999999999 colspan=-3>a<td>b</table>") '(("a" "b")))
  (define many (string-append "<table>" (string-append* (for/list ([_ 200]) (string-append "<tr>" (string-append* (for/list ([_ 60]) "<td>x"))))) "</table>"))
  (define st (html many))
  (check-false (text-table-at (doc-of st) 0))
  (check-equal? (length (styled-text-split st)) 200)
  (check-false (text-table-at (doc-of (html (string-append "<table>" (string-append* (for/list ([_ 20000]) "<col span=1000>")) "<tr><td>a</table>"))) 0))
  (define wide (string-append "<table><tr>" (string-append* (for/list ([_ 600]) "<td colspan=999>x")) "</table>"))
  (check-true (styled-text? (html wide)))
  (check-true (styled-text? (rtf (string-append "{\\rtf1 " (string-append* (for/list ([i 2000]) (format "\\cellx~a" i))) "\\intbl a\\cell\\row}"))))
  (check-true (styled-text? (rtf (string-append "{\\rtf1 \\trowd" (string-append* (for/list ([i 900]) (format "\\cellx~a" i))) "\\intbl a\\cell" (string-append* (for/list ([_ 5000]) "\\row")) "}")))))

(test-case "any run of a table's tags gives some text, and its tables hold together"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 363))
  (define tags '("<table>" "</table>" "<tr>" "</tr>" "<td>" "<td rowspan=2>" "<td colspan=3>" "</td>" "<p>" "</p>" "<ul><li>" "</ul>" "<br>" "a" "b" " " "<col width=9>" "&nbsp;"
                 "<div style='text-align:right'>" "</div>" "<caption>"))
  (define words '("\\trowd" "\\cellx500" "\\cellx900" "\\clvmgf" "\\clvmrg" "\\clmrg" "\\intbl " "\\pard " "\\cell " "\\row " "\\par " "\\itap2 " "\\nestcell " "\\nestrow " "a" "b" "{" "}" "\\v " "\\qc "))
  (define (some l) (string-append* (for/list ([_ (in-range (random 1 40 rng))]) (list-ref l (random (length l) rng)))))
  (for ([_ 500])
    (for ([source (in-list (list (some tags) (string-append "{\\rtf1 " (some words) "}")))] [read (in-list (list html rtf))])
      (define st (read source))
      (check-true (styled-text? st) source)
      (define d (doc-of st))
      ;; written, it is read as what it was seen as
      (check-true (styled-text? (html (styled-text->html st))) source)
      (check-true (styled-text? (rtf (styled-text->rtf st))) source)
      (check-true (string? (styled-text->string st)) source)
      (for ([i (in-range (add1 (string-length (string-of d))))]) (text-table-at d i)))))

;; ---- cells over cells ------------------------------------------------------------------------------------------

(define (table-of rows) (table-text rows))
(define (pasted d row column table #:merged-cells? [merged-cells? #t])
  (define-values (change _selection) (paste-table-cells d (place d row column) table #:merged-cells? merged-cells?))
  (if change (let-values ([(d* _back) (change-apply change d)]) d*) d))

(test-case "a table over the cells from one on"
  (check-equal? (look (pasted three 1 1 (table-of '(("1" "2") ("3" "4"))))) '(("a" "b" "c") ("d" "1" "2") ("g" "3" "4")))
  (check-equal? (look (pasted three 2 2 (table-of '(("1" "2") ("3" "4\n5"))))) '(("a" "b" "c" "") ("d" "e" "f" "") ("g" "h" "1" "2") ("" "" "3" "4\n5"))
                "rows and columns are added")
  (check-equal? (look (pasted merged 1 0 (table-of '(("1" "2"))))) '(("a" "b\nc\ne\nf" "") ("1" "2" "") ("g" "h" "i")) "a merged cell in part among them comes apart")
  (check-equal? (look (pasted three 0 0 (all merged))) (look merged))
  (check-equal? (look (pasted three 0 0 (all merged) #:merged-cells? #f)) '(("a" "b\nc\ne\nf" "") ("d" "" "") ("g" "h" "i")))
  (check-exn exn:fail:contract? (lambda () (paste-table-cells three 0 (styled-text "x" '())))))

(test-case "a table over cells is one change that is taken back whole"
  (define-values (change _selection) (paste-table-cells merged (place merged 1 0) (table-of '(("1" "2" "3" "4") ("5" "6" "7" "8") ("9" "" "" "")))))
  (define-values (d back) (change-apply change merged))
  (define-values (again _forth) (change-apply back d))
  (check-equal? (list (string-of again) (props again)) (list (string-of merged) (props merged))))

(test-case "what is a table when it is pasted"
  (define (seen text rows) (define st (text->table text rows)) (and st (look (doc-of st))))
  (check-equal? (seen "a\tb\nc" 1) '(("a" "b") ("c" "")))
  (check-equal? (seen "a\nb\n" 2) '(("a") ("b")))
  (check-false (seen "a\nb" 1))
  (check-false (seen "a" 1))
  (check-equal? (seen (table-of '(("a" "b"))) 1) '(("a" "b")))
  (check-false (seen (table-of '(("a"))) 1) "one cell is text")
  (check-false (seen (styled-text-join (list (table-of '(("a" "b"))) (styled-text "x" '()))) 1)))

(test-case "a part of a text, and a text fitted to its place"
  (check-equal? (styled-text-properties (rich-text-slice (doc-of (table-of '(("a\nb" "c")))) 0 3)) '() "in one cell it comes without the cell")
  (check-equal? (look (doc-of (table-cells-text three (place three 0 1) (place three 1 2)))) '(("b" "c") ("e" "f")))
  (check-false (table-cells-text (doc-of (styled-text "x" '())) 0 1))
  (check-equal? (styled-text-string (fit-styled-text three 0 (table-of '(("1" "2") ("3" "4"))))) "1\n2\n3\n4")
  (check-equal? (styled-text-string (fit-styled-text (doc-of (styled-text "word" '())) 2 (table-of '(("1"))))) "\n1\n\n\n")
  (check-equal? (styled-text-string (fit-styled-text (doc-of (styled-text "word" '())) 0 (table-of '(("1"))))) "1\n\n\n"))

(test-case "a table put in keeps its breaks as they are, in a paragraph with attributes too"
  (define d (doc-of (styled-text "x\n" '((1 2 align center) (1 2 mine 5)))))
  (define st (table-of '(("a" "b"))))
  (define n (string-length (styled-text-string st)))
  (define-values (c _moved)
    (keep-tables-whole d (rich-text-change (changes-single 2 0 0 (styled-text-string st))
                                           (for/list ([r (in-list (styled-text-properties st))]) (property-step (first r) (second r) (third r) (fourth r))))))
  (define-values (d* _back) (change-apply c d))
  (check-equal? (look d*) '(("a" "b")))
  (check-equal? (remove-duplicates (append-map hash-keys (take (props d*) n))) '(ends)))
