#lang racket/base
;; Tables and paragraphs copied, pasted and converted (rally #363): HTML and RTF with tables, plain text with tabs, cells put over
;; cells, and what other programs write, also when it is broken or made to do harm.
(require rackunit racket/list racket/string "../main.rkt" "../rich-text.rkt")
(require (only-in "../table-look.rkt" text-table-line text-table-heading-rows))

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

;; ---- lines, margins and heading rows (#532, #521) ------------------------------------------------------------

(define (the-table d [pos 0]) (text-table-at d pos))
(define (says d row column) (for/hash ([(k v) (in-hash (text-table-cell-properties (text-table-cell-ref (the-table d) row column)))] #:unless (eq? k 'ends)) (values k v)))
(define (table-says d) (hash-remove (text-table-properties (the-table d)) 'ends))
(define (with-steps d . steps) (let-values ([(d* _back) (change-apply (rich-text-change (changes-empty (string-length (string-of d))) steps) d)]) d*))
(define (at-cell d row column key value)
  (define at (text-table-cell-break (text-table-cell-ref (the-table d) row column)))
  (property-step at (add1 at) key value))

(define looks
  (list (table-text '(("a" "b") ("c" "d")) #:lines '(none none))
        (table-text '(("a" "b") ("c" "d")) #:lines '((2 "#ff0000") 1) #:margins '(0 7 0 7))
        (table-text '(("a" "b") ("c" "d") ("e" "f")) #:lines '(2 (1 "#00ff00")) #:heading-rows 1)
        (table-text '(("a" "b") ("c" "d") ("e" "f")) #:margins '(5 5 5 5) #:heading-rows 2)
        ;; what one cell says, beside others that say nothing
        (let ([d (doc-of (table-text '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i")) #:lines '(none none)))])
          (all (with-steps d (at-cell d 1 1 'cell-bottom 3) (at-cell d 1 1 'fill "#0000ff"))))))
;; the line at each side of each place, as a view draws it
(define (lines-of d)
  (define t (the-table d))
  (for*/list ([r (length (text-table-rows t))] [c (text-table-column-count t)] [side '(top end bottom start)]) (text-table-line t r c side)))
(test-case "a table's lines, margins and heading rows are written and read again, as HTML and as RTF"
  (for* ([st looks] [there+back (list (cons styled-text->html html) (cons styled-text->rtf rtf))])
    (define d (doc-of st))
    (define back (doc-of ((cdr there+back) ((car there+back) st))))
    (check-equal? (look back) (look d))
    (check-equal? (lines-of back) (lines-of d))
    (check-equal? (hash-ref (table-says back) 'cell-margins #f) (hash-ref (table-says d) 'cell-margins #f))
    (check-equal? (text-table-heading-rows (the-table back)) (text-table-heading-rows (the-table d)))))
(test-case "so are those around a merged cell"
  (define d (doc-of (table-text '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i")) #:lines '(none 1))))
  (define one (changed (with-steps d (at-cell d 0 1 'cell-end 3) (at-cell d 1 1 'cell-bottom 'none) (at-cell d 1 0 'cell-top 4))
                       merge-table-cells (place d 0 0) (place d 1 1)))
  (for ([there+back (list (cons styled-text->html html) (cons styled-text->rtf rtf))])
    (define back (doc-of ((cdr there+back) ((car there+back) (all one)))))
    (check-equal? (look back) (look one))
    (check-equal? (lines-of back) (lines-of one))))

(test-case "of the line between two cells the wider holds, and what a cell says goes before the table"
  (define d (doc-of (table-text '(("a" "b") ("c" "d")) #:lines '(1 (2 "red")))))
  (define said (with-steps d (at-cell d 0 0 'cell-end 'none) (at-cell d 1 0 'cell-end 'none) (at-cell d 1 1 'cell-start 5) (at-cell d 0 1 'cell-bottom "wrong")))
  (define t (the-table said))
  (check-equal? (text-table-line t 0 0 'end) 'none) (check-equal? (text-table-line t 0 1 'start) 'none)
  (check-equal? (text-table-line t 1 0 'end) '(5 #f solid))
  (check-equal? (text-table-line t 0 1 'bottom) '(2 "red" solid) "what makes no sense is passed over")
  (check-equal? (text-table-line t 0 0 'top) '(1 #f solid)))

(test-case "the lines of other programs' tables"
  ;; Word: a table without lines, and margins of its cells
  (define word (doc-of (html "<table style='border-collapse:collapse;border:none'><tr><td style='padding:0in 5.4pt 0in 5.4pt;border:none'>a</td><td style='padding:0in 5.4pt 0in 5.4pt;border:none'>b</td></tr></table>")))
  (check-equal? (table-says word) (hash 'table-lines '(none none) 'cell-margins '(0 7.2 0 7.2)))
  (check-equal? (says word 0 0) (hash))
  ;; one that leaves out the lines that the cell before it has already
  (define once (doc-of (html (string-append "<table><tr><td style='border:solid windowtext 1.5pt'>a</td><td style='border:solid windowtext 1.5pt;border-left:none'>b</td></tr>"
                                            "<tr><td style='border:solid windowtext 1.5pt;border-top:none'>c</td><td style='border-top:none;border-left:none;border-bottom:solid windowtext 1.5pt;border-right:solid windowtext 1.5pt'>d</td></tr></table>"))))
  (check-equal? (table-says once) (hash 'table-lines '(2 2)))
  (check-equal? (for*/list ([r 2] [c 2]) (says once r c)) (make-list 4 (hash)))
  ;; a page that says nothing of lines leaves them to the view, and so does one with the usual ones
  (check-equal? (table-says (doc-of (html "<table><tr><td>a</td><td>b</td></tr></table>"))) (hash))
  (check-equal? (table-says (doc-of (html "<table><tr><td style='border:1px solid'>a</td><td style='border:1px solid #000'>b</td></tr></table>"))) (hash))
  ;; the first column is at the right
  (define hebrew (doc-of (html "<table dir=rtl><tr><td style='border:none;border-right:3px solid;padding:1px 2px 3px 4px'>\u05d0</td><td style='border:none'>\u05d1</td></tr></table>")))
  (check-equal? (text-table-line (the-table hebrew) 0 0 'start) '(3 #f solid))
  (check-equal? (hash-ref (table-says hebrew) 'cell-margins) '(1 4 3 2))
  (define rtf-word (doc-of (rtf (string-append "{\\rtf1{\\colortbl;\\red255\\green0\\blue0;}\\trowd\\trhdr\\trgaph108\\trpaddl108\\trpaddr108\\trpaddfl3\\trpaddfr3\\clbrdrt\\brdrs\\brdrw30\\brdrcf1\\clbrdrl\\brdrtbl\\clbrdrb\\brdrnone\\clbrdrr\\brdrtbl\\cellx1000"
                                               "\\clbrdrt\\brdrs\\brdrw30\\brdrcf1\\cellx2000\\pard\\intbl a\\cell b\\cell\\row\\trowd\\cellx1000\\cellx2000\\pard\\intbl c\\cell d\\cell\\row\\pard after}"))))
  (check-equal? (text-table-line (the-table rtf-word) 0 0 'top) '(2 "#ff0000" solid))
  (check-equal? (text-table-line (the-table rtf-word) 1 0 'bottom) 'none)
  (check-equal? (hash-ref (table-says rtf-word) 'cell-margins) '(0 7.2 0 7.2))
  (check-equal? (text-table-heading-rows (the-table rtf-word)) 1))

;; ---- kinds of lines, heights, places and margins of a cell (#628) ---------------------------------------------------

(define (at-row d row key value)
  (define at (text-table-row-break (list-ref (text-table-rows (the-table d)) row)))
  (property-step at (add1 at) key value))
(define (row-says d row) (hash-remove (text-table-row-properties (list-ref (text-table-rows (the-table d)) row)) 'ends))

(test-case "of two lines as wide the one of the stronger kind holds, and a wider one before any"
  (define d (doc-of (table-text '(("a" "b" "c")) #:lines '(none none))))
  (define (between mine theirs) (text-table-line (the-table (with-steps d (at-cell d 0 0 'cell-end mine) (at-cell d 0 1 'cell-start theirs))) 0 0 'end))
  (check-equal? (between 3 '(3 #f double)) '(3 #f double))
  (check-equal? (between '(3 #f dotted) '(3 "red" dashed)) '(3 "red" dashed))
  (check-equal? (between '(4 #f dotted) '(3 #f double)) '(4 #f dotted))
  (check-equal? (between '(4 #f wavy) '(3 #f double)) '(3 #f double) "a kind that there is none of is passed over")
  (check-equal? (between '(4 #f) 1) '(1 #f solid)))

(define rich
  (let* ([d (doc-of (table-text '(("a" "b") ("c" "d") ("e" "f")) #:lines '((3 "#ff0000" double) (1 #f dashed)) #:margins '(2 8 2 8)
                                #:row-heights '(40 (exactly 24)) #:indent 30 #:column-widths '(80 90)))])
    (with-steps d (at-cell d 0 0 'vertical-align 'center) (at-cell d 0 1 'vertical-align 'bottom) (at-cell d 1 1 'cell-margins '(1 2 3 4))
      (at-cell d 2 0 'cell-bottom '(2 #f dotted)))))
(test-case "how a table's rows, cells and lines look is written and read again, as HTML and as RTF"
  (for ([there+back (list (cons styled-text->html html) (cons styled-text->rtf rtf))])
    (define (again d) (doc-of ((cdr there+back) ((car there+back) (all d)))))
    (define back (again rich))
    (check-equal? (look back) (look rich))
    (check-equal? (lines-of back) (lines-of rich))
    (check-equal? (table-says back) (table-says rich))
    (for ([r 3]) (check-equal? (row-says back r) (row-says rich r)))
    (check-equal? (hash-ref (says back 0 0) 'vertical-align) 'center)
    (check-equal? (hash-ref (says back 0 1) 'vertical-align) 'bottom)
    (check-equal? (hash-ref (says back 1 1) 'cell-margins) '(1 2 3 4))
    (for* ([align (quote (center end))] [words '("a" "\u05d0")])
      (check-equal? (table-says (again (doc-of (table-text (list (list words "b")) #:align align #:column-widths '(50 60))))) (hash 'table-align align 'column-widths '(50 60))))))

(test-case "the heights, places and lines of other programs' tables"
  (define word (doc-of (html (string-append "<div align=center><table style='border-collapse:collapse'><tr style='height:36.0pt'>"
                                            "<td valign=bottom style='border:double windowtext 2.25pt;height:36.0pt;mso-height-rule:exactly'>a</td><td style='vertical-align:middle;border:dotted 1px'>b</td></tr></table></div>"))))
  (check-equal? (table-says word) (hash 'table-align 'center 'table-lines (hash-ref (table-says word) 'table-lines)))
  (check-equal? (row-says word 0) (hash 'row-height '(exactly 48)))
  (check-equal? (hash-ref (says word 0 0) 'vertical-align) 'bottom)
  (check-equal? (hash-ref (says word 0 1) 'vertical-align) 'center)
  (check-equal? (text-table-line (the-table word) 0 0 'top) '(3 #f double))
  (check-equal? (text-table-line (the-table word) 0 1 'top) '(1 #f dotted))
  (check-equal? (table-says (doc-of (html "<table style='margin-left:20pt'><tr><td>a</td></tr></table>"))) (hash 'table-indent 26.67))
  (check-equal? (table-says (doc-of (html "<table style='margin:0 auto'><tr><td>a</td></tr></table>"))) (hash 'table-align 'center))
  (define (row words) (rtf (string-append "{\\rtf1\\trowd" words "\\pard\\intbl a\\cell b\\cell\\row\\pard after}")))
  (check-equal? (table-says (doc-of (row "\\trgaph108\\trleft-108\\cellx892\\cellx1892"))) (hash 'column-widths '(66.67 66.67))
                "where word processors put any table")
  (define rtf-word (doc-of (row "\\trgaph108\\trleft300\\trrh-600\\clvertalc\\clbrdrt\\brdrdb\\brdrw15\\clpadt150\\clpadft3\\clpadl30\\clpadfl3\\cellx1800\\cellx3300")))
  (check-equal? (hash-ref (table-says rtf-word) 'table-indent) 20)
  (check-equal? (hash-ref (table-says rtf-word) 'column-widths) '(100 100))
  (check-equal? (row-says rtf-word 0) (hash 'row-height '(exactly 40)))
  (check-equal? (text-table-line (the-table rtf-word) 0 0 'top) '(3 #f double) "each of its two is 1 wide")
  (check-equal? (hash-ref (table-says rtf-word) 'cell-margins) '(2 7.2 0 10) "Word means the left by the letter t"))

(test-case "copied cells keep their rows' heights, and a cell takes its place and its margins along"
  (define copied (doc-of (table-cells-text rich (place rich 0 0) (place rich 1 1))))
  (check-equal? (row-says copied 1) (hash 'row-height '(exactly 24)))
  (check-equal? (hash-ref (says copied 1 1) 'cell-margins) '(1 2 3 4))
  (define plain (doc-of (table-text '(("x" "y") ("z" "w")))))
  (check-equal? (hash-ref (says (changed plain paste-table-cells (place plain 0 0) (all copied)) 0 1) 'vertical-align) 'bottom)
  (check-exn #rx"row-height" (lambda () (table-text '(("a")) #:row-heights '(0))))
  (check-exn #rx"table-align" (lambda () (table-text '(("a")) #:align 'left))))

(test-case "a row that heads a table is a row of its head, and one that is all head heads nothing"
  (define d (doc-of (html "<table><thead><tr><th>a</th></tr></thead><tbody><tr><td>b</td></tr><tr><td>c</td></tr></tbody></table>")))
  (check-equal? (text-table-heading-rows (the-table d)) 1)
  (check-equal? (text-table-heading-rows (the-table (doc-of (html "<table><thead><tr><th>a</th></tr></thead></table>")))) 0)
  (check-equal? (text-table-heading-rows (the-table (changed d insert-table-row (place d 0 0)))) 1 "a row put in after it does not"))

(test-case "a cell's lines go where the cell goes"
  (define d (doc-of (table-text '(("a" "b") ("c" "d")))))
  (define said (with-steps d (at-cell d 0 0 'cell-top 3) (at-cell d 0 0 'cell-end 'none)))
  (check-equal? (says (changed said insert-table-column (place said 0 0)) 0 0) (hash 'cell-top 3 'cell-end 'none))
  (check-equal? (says (changed said insert-table-column (place said 0 0)) 0 1) (hash))
  (define copied (doc-of (table-cells-text said (place said 0 0) (place said 0 1))))
  (check-equal? (says copied 0 0) (hash 'cell-top 3 'cell-end 'none))
  (check-equal? (says (changed d paste-table-cells (place d 1 0) (all copied)) 1 0) (hash 'cell-top 3 'cell-end 'none))
  (define lined (doc-of (table-text '(("a" "b") ("c" "d")) #:lines '(2 none) #:margins '(1 1 1 1) #:heading-rows 1)))
  (check-equal? (table-says (doc-of (table-cells-text lined (place lined 0 0) (place lined 1 0)))) (hash 'table-lines '(2 none) 'cell-margins '(1 1 1 1))))

;; ---- LibreOffice, as it was copied from Writer 24.2 (#433) -------------------------------------------------------
(test-case "LibreOffice's empty paragraph is one line, and its heading no item of a list"
  (define page "<html><head><meta name=\"generator\" content=\"LibreOffice 24.2.7.2 (Linux)\"/></head><body><p>one</p>\n<p><br/>\n<br/>\n\n</p>\n<p>two</p></body></html>")
  (check-equal? (styled-text-string (html page)) "one\n\ntwo")
  (check-equal? (styled-text-string (html (string-replace page "LibreOffice" "Another"))) "one\n\n\ntwo" "two breaks are two lines elsewhere")
  (define heading (string-append "{\\rtf1\\ansi{\\*\\listtable{\\list{\\listlevel\\levelnfc255\\leveljc0\\levelstartat1\\levelfollow2{\\leveltext \\'00;}{\\levelnumbers;}\\fi0\\li0}\\listid1}}"
                                 "{\\listoverridetable{\\listoverride\\listid1\\listoverridecount0\\ls1}}\\pard\\ls1\\ilvl0\\outlinelevel0{A title}\\par\\pard text\\par}"))
  (define got (styled-text-properties (rtf heading)))
  (check-not-false (member '(0 7 heading 1) got))
  (check-false (for/or ([p (in-list got)]) (eq? (third p) 'list-level))))
(test-case "a heading in RTF has the style that word processors know one by"
  (check-regexp-match #rx"{\\\\stylesheet.*{\\\\s2[^{}]* heading 2;}.*\\\\pard\\\\s2\\\\outlinelevel1" (styled-text->rtf (styled-text "Title\ntext" '((0 5 heading 2))))))
