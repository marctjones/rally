#lang racket/base
;; Lists of a rich text (lists.rkt, number-words.rkt; rally #435), and the attributes of paragraphs (#477): how items are numbered, what an edit does
;; to that, and both in HTML and RTF, as they are written here and as other programs write them.
(require rackunit racket/list racket/string "../main.rkt" "../rich-text.rkt" (except-in "../lists.rkt" text-list-marker) "../number-words.rkt")

;; Each paragraph a string, or (list string key value ...) with what is said of it.
(define (lines . paragraphs)
  (define-values (strings steps)
    (for/fold ([strings '()] [steps '()] [at 0] #:result (values (reverse strings) (reverse steps))) ([p paragraphs])
      (define s (if (pair? p) (car p) p))
      (define end (+ at (string-length s)))
      (values (cons (string-append s "\n") strings)
              (let loop ([l (if (pair? p) (cdr p) '())] [steps steps])
                (cond [(null? l) steps]
                      [else (loop (cddr l) (cons (if (eq? (car l) 'heading) (list at end 'heading (cadr l)) (list end (add1 end) (car l) (cadr l))) steps))]))
              (add1 end))))
  (styled-text (string-append* strings) steps))
(define (doc-of st) (rich-text (string->rope (styled-text-string st)) (property-set-paste empty-property-set 0 (styled-text-properties st))))
(define (string-of d) (rope->string (rich-text-rope d)))
(define (size d) (string-length (string-of d)))
;; What each paragraph shows before it, #f for nothing.
(define (markers d) (for/list ([p (text-paragraphs d 0 (size d))] #:when (< (text-paragraph-from p) (size d))) (text-list-marker d (text-paragraph-from p))))
(define (shown . paragraphs) (markers (doc-of (apply lines paragraphs))))
(define (said st)     ; (text . attributes) of each paragraph
  (define d (doc-of st))
  (for/list ([p (text-paragraphs d 0 (size d))] #:when (< (text-paragraph-from p) (size d)))
    (cons (substring (string-of d) (text-paragraph-from p) (text-paragraph-to p)) (text-paragraph-attributes p))))
(define (changed d change) (if change (let-values ([(d* _back) (change-apply change d)]) d*) d))
(define (edited d from to s)
  (define-values (change _moved) (keep-tables-whole d (rich-text-change (changes (size d) (list (list from to s))) '())))
  (changed d change))
(define (n s . more) (list* s 'list-level 1 'list-marker 'decimal more))
(define (sub s . more) (list* s 'list-level 2 'list-marker 'lower-letter more))

(test-case "numbers as words, both ways"
  (check-equal? (for/list ([i '(1 26 27 52 53 703)]) (number->marker i 'lower-letter)) '("a" "z" "aa" "az" "ba" "aaa"))
  (check-equal? (for/list ([i '(1 4 9 1994 3999 4000 0)]) (number->marker i 'upper-roman)) '("I" "IV" "IX" "MCMXCIV" "MMMCMXCIX" "4000" "0"))
  (for* ([marker counting-markers] [i (in-range 1 1200 7)]) (check-equal? (marker->number (number->marker i marker) marker) i))
  (check-equal? (for/list ([s '("iiii" "vx" "" "1a" "-1")]) (marker->number s 'lower-roman)) '(#f #f #f #f #f)))

(test-case "items count by where they are"
  (check-equal? (shown (n "a") (n "b") (sub "c") (sub "d") (n "e") (sub "f")) '("1." "2." "a." "b." "3." "a."))
  (check-equal? (shown (n "a") "text" (n "b")) '("1." #f "1.") "other text ends a list")
  (check-equal? (shown (n "a") "text" (n "b" 'list-start 'continue) (n "c")) '("1." #f "2." "3."))
  (check-equal? (shown (n "a") (list "more" 'list-level 1 'list-marker 'none) (n "b")) '("1." #f "2.") "one more paragraph of an item isn't counted")
  (check-equal? (shown (n "a" 'list-start 7) (n "b") (n "c" 'list-start 0)) '("7." "8." "0."))
  (check-equal? (shown (list "a" 'list-level 1) (n "b")) '("\u2022" "1."))
  (check-equal? (shown (n "a") (list "b" 'list-level 1) (n "c")) '("1." "\u2022" "1.") "a bullet ends the counting of its level")
  (check-equal? (shown (n "a") (list "b" 'list-level 1 'list-marker 'upper-roman)) '("1." "II.") "another way to count goes on"))

(test-case "a format has the numbers of the levels around it"
  (define (deep s) (list s 'list-level 2 'list-marker 'decimal 'list-format "%1.%2"))
  (check-equal? (shown (n "a") (n "b") (deep "c") (deep "d")) '("1." "2." "2.1" "2.2"))
  (check-equal? (shown (deep "c")) '("1.1") "a level that nothing was counted on")
  (check-equal? (shown (n "a" 'list-format "\u00A7%1 %4")) '("\u00A71 ") "a level further in says nothing")
  (check-equal? (shown (list "a" 'list-level 1 'list-format "\u2013")) '("\u2013")))

(test-case "wrong values are read past"
  (check-equal? (shown (n "a" 'list-start -1) (n "b" 'list-format "") (list "c" 'list-level 0) (list "d" 'list-level 1 'list-marker 'numbers)) '("1." "2." #f "\u2022")))

(test-case "the cells of a table are lists of their own"
  (define t (doc-of (table-text (list (list (lines (n "a") (n "b")) "x")))))
  (define cells (text-table-row-cells (first (text-table-rows (text-table-at t 0)))))
  (check-equal? (text-list-marker t (text-table-cell-from (first cells))) "1.")
  (define after (doc-of (styled-text-join (list (lines (n "a")) (table-text '(("x"))) (lines (n "b"))))))
  (check-equal? (list (first (markers after)) (last (markers after))) '("1." "1.")))

(test-case "a paragraph that is divided keeps its number's start in the first part"
  (define d (doc-of (lines (n "abcd" 'list-start 5) (n "e"))))
  (check-equal? (markers (edited d 2 2 "\n")) '("5." "6." "7."))
  (check-equal? (markers (edited d 4 5 "")) '("5.") "and joined with the next, it has its own"))

(test-case "the numbers that an edit changes elsewhere are told, against counting afresh"
  (random-seed 435)
  (define (some) (list-ref (list (n "a") (n "b") (sub "c") "text" (list "x" 'list-level 1) (n "s" 'list-start 9) (n "g" 'list-start 'continue)) (random 7)))
  (for ([_ 300])
    (define d (doc-of (apply lines (for/list ([_ (add1 (random 12))]) (some)))))
    (define from (random (size d)))
    (define c (changes (size d) (list (list from (min (size d) (+ from (random 4))) (list-ref '("" "\n" "q") (random 3))))))
    (define new (rich-text (changes-apply c (rich-text-rope d)) (property-set-map (rich-text-properties d) c)))
    (define told (map car (list-item-differences (list-items d) (list-items new) c)))
    (define (label items at) (let ([i (hash-ref items at #f)]) (and i (list-item-label i))))
    (for ([(at item) (list-items d)])
      (define now (changes-map-pos c at #:side 'after))
      (define then (and (< now (size new)) (label (list-items new) now)))
      (when (and then (not (equal? then (list-item-label item)))) (check-not-false (memv now told))))))

;; ---- HTML and RTF ---------------------------------------------------------------------------------------------

(define (html s) (html->styled-text s #:rich? #t))
(define (rtf s) (rtf->styled-text s #:rich? #t))

(define written
  (lines (list "Title" 'heading 2 'border-bottom 2)
         (n "one") (n "two" 'heading 3 'space-before 6) (sub "a" 'list-format "(%2)") (sub "b" 'list-format "(%2)") (n "three" 'indent-start 60)
         "between" (n "four" 'list-start 'continue) (n "nine" 'list-start 9)
         (list "bullet" 'list-level 1) (list "dash" 'list-level 2 'list-format "\u2013")
         (list "tabs\tand\tmore" 'tab-stops '((120 end dots) (200 decimal #f) (300 center line)) 'line-spacing 1.5)
         (list "box" 'border-top 1 'border-end 1 'border-bottom 1 'border-start '(4 "#c07000") 'background "#ffeedd" 'align 'center)
         (n "") "last"))
(test-case "lists and paragraphs are written and read again"
  (check-equal? (said (html (styled-text->html written))) (said written))
  (check-equal? (said (rtf (styled-text->rtf written))) (said written))
  (define more (lines (n "a") (list "more" 'list-level 1 'list-marker 'none) (n "b")))
  (check-equal? (said (html (styled-text->html more))) (said more))
  (check-equal? (markers (doc-of (rtf (styled-text->rtf more)))) '("1." #f "2.") "RTF has the paragraph without the item")
  (define in-cells (table-text (list (list (lines (n "a") (n "b")) (lines (n "c" 'list-start 3))))))
  (check-equal? (said (html (styled-text->html in-cells))) (said in-cells))
  (check-equal? (map cdr (take (said (rtf (styled-text->rtf in-cells))) 3)) (map cdr (take (said in-cells) 3))))

(test-case "a colour that is seen through is written as what it is on white, and a name of a theme not at all"
  (define (written-ground v) (hash-ref (cdr (first (said (html (styled-text->html (lines (list "a" 'background v) "b")))))) 'background #f))
  (check-equal? (written-ground "#80ff0000") "#ff7f7f")
  (check-equal? (written-ground 'match) #f)
  (check-equal? (hash-ref (cdr (first (said (rtf (styled-text->rtf (lines (list "a" 'background "#80ff0000"))))))) 'background #f) "#ff7f7f"))

(test-case "lists as browsers and word processors write them in HTML"
  (check-equal? (said (html "<ol><li>a<li>b<ul><li>c</ul><li><p>d</p><p>e</p></ol>f<ol start=4 type=i><li>g</ol>"))
                (said (lines (n "a") (n "b") (list "c" 'list-level 2) (n "d") (list "e" 'list-level 1 'list-marker 'none) "f"
                             (list "g" 'list-level 1 'list-marker 'lower-roman 'list-start 4))))
  (check-equal? (said (html "<ul style='list-style-type:none'><li>a</ul>")) (said (lines (list "a" 'list-level 1 'list-marker 'none))))
  (check-equal? (markers (doc-of (html "<ol><li value=3>a<li>b<li value=9>c</ol>x"))) '("3." "4." "9." #f))
  (define (item level label text)
    (format "<p class=MsoListParagraph style='margin-left:~ain;text-indent:-.25in;mso-list:l0 level~a lfo1'><![if !supportLists]><span style='mso-list:Ignore'>~a<span style='font:7.0pt \"Times New Roman\"'>&nbsp;&nbsp; </span></span><![endif]>~a</p>"
            (/ level 2.0) level label text))
  (define word (html (string-append (item 1 "1." "a") (item 2 "1.1." "b") (item 2 "1.2." "c") (item 1 "2." "d") (item 1 "o" "e"))))
  (check-equal? (map car (said word)) '("a" "b" "c" "d" "e") "the number is no text")
  (check-equal? (markers (doc-of word)) '("1." "1.1." "1.2." "2." "\u2022"))
  (check-equal? (markers (doc-of (html (string-append* (for/list ([l '("g)" "h)" "i)" "j)")]) (item 1 l "x")))))) '("g)" "h)" "i)" "j)") "an i after an h")
  (check-equal? (markers (doc-of (html (string-append* (for/list ([l '("i." "ii." "iii." "iv." "v.")]) (item 1 l "x")))))) '("i." "ii." "iii." "iv." "v."))
  (check-regexp-match #px"^1[.][\\s\u00A0]+a\nx$" (styled-text-string (html->styled-text (string-append (item 1 "1." "a") "x"))) "without rich? it is"))

(test-case "what CSS says of paragraphs"
  (define (attributes css) (cdr (first (said (html (format "<p style='~a'>a</p>b" css))))))
  (check-equal? (attributes "line-height:150%") (hash 'line-spacing 1.5))
  (check-equal? (attributes "line-height:1.38") (hash 'line-spacing 1.15))
  (for ([css '("line-height:normal" "line-height:100%" "line-height:14pt" "line-height:99999%" "border:none" "border:0 solid red" "border:1px" "background:white"
               "background:#1e1e1e" "tab-stops:left" "tab-stops:-4pt")])
    (check-equal? (attributes css) (hash) css))
  (check-equal? (attributes "border:solid windowtext 1.5pt") (for/hash ([side '(border-top border-end border-bottom border-start)]) (values side 2)))
  (check-equal? (attributes "border-left:3px double #00f;background:#ff0") (hash 'border-start '(3 "#0000ff") 'background "#ffff00"))
  (check-equal? (attributes "tab-stops:list .5in right dotted 3.0in 1in") (hash 'tab-stops '((48 start #f) (96 start #f) (288 end dots))))
  (check-equal? (cdr (first (said (html "<div style='border:solid windowtext 1.0pt'><p style='border:none'>a</p></div>b")))) (for/hash ([side '(border-top border-end border-bottom border-start)]) (values side 1.33))
                "Word's box around paragraphs")
  (check-equal? (cdr (first (said (html "<table><tr><td style='border:1px solid'>a</td></tr></table>")))) (hash) "a cell's border is the cell's"))

(define (rtf-lists levels [overrides "{\\listoverride\\listid7\\listoverridecount0\\ls1}"])
  (string-append "{\\rtf1\\ansi{\\*\\listtable{\\list\\listtemplateid1" levels "{\\listname ;}\\listid7}}{\\*\\listoverridetable" overrides "}"))
(define two-levels
  (string-append "{\\listlevel\\levelnfc0\\levelnfcn0\\levelstartat1{\\leveltext\\leveltemplateid4\\'02\\'00.;}{\\levelnumbers\\'01;}\\fi-360\\li720}"
                 "{\\listlevel\\levelnfc4\\levelnfcn4\\levelstartat3{\\leveltext\\'03(\\'01);}{\\levelnumbers\\'02;}}"))
(test-case "lists as word processors write them in RTF"
  (define (item ls level s) (format "{\\listtext\\pard\\plain x.\\tab}\\pard\\ls~a\\ilvl~a\\fi-360\\li720 ~a\\par\n" ls level s))
  (define st (rtf (string-append (rtf-lists two-levels) (item 1 0 "a") (item 1 1 "b") (item 1 1 "c") (item 1 0 "d\\line e") "\\pard f\\par" (item 1 0 "g") "}")))
  (check-equal? (map car (said st)) '("a" "b" "c" "d" "e" "f" "g"))
  (check-equal? (markers (doc-of st)) '("1." "(c)" "(d)" "2." #f #f "3."))
  ;; one list with a second use of it, which starts again where it says so
  (define again (rtf-lists two-levels "{\\listoverride\\listid7\\ls1}{\\listoverride\\listid7\\listoverridecount1{\\lfolevel\\listoverridestartat\\levelstartat1}\\ls2}"))
  (check-equal? (markers (doc-of (rtf (string-append again (item 1 0 "a") (item 1 0 "b") (item 2 0 "c") (item 2 0 "d") "}")))) '("1." "2." "1." "2."))
  (check-equal? (markers (doc-of (rtf (string-append "{\\rtf1 " (item 5 0 "a") "}")))) '("\u2022") "a list that the tables don't have")
  (check-equal? (said (rtf "{\\rtf1\\pard\\li720 a\\par}")) (list (cons "a" (hash 'indent-start 48))))
  (check-equal? (styled-text-string (rtf->styled-text (string-append (rtf-lists two-levels) (item 1 0 "a") "}"))) "x.\ta\n" "without rich? it is"))

(test-case "what RTF says of paragraphs"
  (define (attributes words) (cdr (first (said (rtf (format "{\\rtf1{\\colortbl;\\red255\\green0\\blue0;\\red255\\green255\\blue0;}\\pard~a a\\par}" words))))))
  (check-equal? (attributes "\\sl360\\slmult1") (hash 'line-spacing 1.5))
  (check-equal? (attributes "\\sl360\\slmult0") (hash))
  (check-equal? (attributes "\\tqr\\tldot\\tx3000\\tx1500\\jclisttab\\tx720") (hash 'tab-stops '((100 start #f) (200 end dots))))
  (check-equal? (attributes "\\brdrt\\brdrs\\brdrw30\\brdrcf1\\brsp20\\brdrb\\brdrdb") (hash 'border-top '(2 "#ff0000") 'border-bottom 1))
  (check-equal? (attributes "\\brdrt\\brdrs\\brdrw30\\trbrdrt\\brdrs\\brdrw150\\clbrdrl\\brdrs") (hash 'border-top 2) "a row's borders are the row's")
  (check-equal? (attributes "\\cbpat2") (hash 'background "#ffff00"))
  (check-equal? (attributes "\\cbpat9") (hash)))

(test-case "a table that is read from the right says so"
  (define t (table-text '(("\u05D7\u05D3\u05E8" "1"))))
  (check-true (string-contains? (styled-text->html t) "<table dir=\"rtl\""))
  (check-true (string-contains? (styled-text->rtf t) "\\rtlrow"))
  (check-false (string-contains? (styled-text->html (table-text '(("a" "\u05D7")))) "rtl")))

(test-case "what is broken or made to do harm is read past"
  (define many (string-append* (for/list ([i 6000]) (format "<li>~a" i))))
  (check-equal? (length (said (html (string-append "<ol>" many "</ol>")))) 6000)
  (check-true (styled-text? (html (string-append* (make-list 100 "<ol><li>a")))))
  (for ([s (list "{\\rtf1{\\*\\listtable{\\list{\\listlevel{\\leveltext\\'ff\\'00" "{\\rtf1{\\*\\listtable\\levelnfc0\\levelstartat-5\\listid1}\\ls1\\ilvl99 a\\par}"
                 "{\\rtf1{\\listtable{\\list{\\listlevel{\\leveltext ;}}\\listid1}}{\\listoverridetable\\ls1\\ls2}\\ls2\\ilvl-3 a\\par}"
                 "{\\rtf1\\tx-9\\tx0\\tqr\\slmult1\\brdrw10\\brdrcf1\\brdrt\\brdrw0 a\\par}")])
    (check-true (styled-text? (rtf s)) s)
    (check-true (styled-text? (rtf->styled-text s)) s))
  (for ([s '("<li value=99999999999>a" "<ol start=-4><li>a" "<p data-list-level=999 data-list-marker=x data-indent-start=-4>a</p>b" "<li data-list-format=''>a"
             "<p style='mso-list:l0 level9 lfo1'>a</p>" "<span style='mso-list:Ignore'>1.</span>a" "<p style='mso-list:Ignore'>1.")])
    (check-true (styled-text? (html s)) s)
    (check-true (list? (markers (doc-of (html s)))) s)))

(test-case "the items after an edit are those of before, moved, or counted again (rally #710, #728)"
  ;; as a text nobody has asked about, so that nothing is known of it
  (define (fresh d) (rich-text (string->rope (string-of d)) (rich-text-properties d)))
  (define (by-place items) (sort (hash->list items) < #:key car))
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (for ([seed 150])
      (random-seed seed)
      (define start
        (doc-of (apply lines (for/list ([i 12])
                               (define s (make-string (random 4) #\a))
                               (case (random 5) [(0) s] [(1) (sub s)] [(2) (n s 'list-start (if (zero? (random 2)) 'continue 5))] [else (n s)])))))
      (for/fold ([d start]) ([_ 25])
        (list-items d)
        (define len (size d))
        (define-values (from to) (let ([a (random (add1 len))] [b (random (add1 len))]) (if (zero? (random 3)) (values a (min len (+ a (random 4)))) (values a a))))
        (define one (list from to (vector-ref (vector "x" "xy" "" "\n" "a\nb") (random 5))))
        ;; now and then two edits at once
        (define c (changes len (if (and (< (+ to 2) len) (zero? (random 4))) (list one (list (+ to 2) (min len (+ to 2 (random 3))) "\n")) (list one))))
        (define-values (typed _back) (change-apply (rich-text-change c '()) d))
        ;; now and then a property changes with it, of lists or not
        (define new
          (let* ([len (size typed)] [at (random (max 1 len))])
            (if (zero? len) typed
                (case (random 6)
                  [(2) (rich-text (rich-text-rope typed) (property-set-put (rich-text-properties typed) at (add1 at) 'ends (vector-ref (vector 'cell 'row 'table) (random 3))))]
                  [(0) (rich-text (rich-text-rope typed) (property-set-put (rich-text-properties typed) at (add1 at) 'list-level (add1 (random 2))))]
                  [(1) (rich-text (rich-text-rope typed) (property-set-put (rich-text-properties typed) at (add1 at) 'bold #t))]
                  [else typed]))))
        (define moved? (list-items-moved? d new c))
        (define right (list-items (fresh new)))
        (check-equal? (by-place (list-items new)) (by-place right) (format "seed ~a" seed))
        (check-equal? (list-items-moved? d new c) moved? "asked again, it says the same")
        (when moved?
          (check-equal? (for/hasheqv ([(at item) (list-items d)]) (values (changes-map-pos c at #:side 'after) item)) right (format "seed ~a" seed)))
        new)))
  ;; a letter in an item, and a word made bold, leave all items as they were; another level does not, nor a new line that ends the list
  (define d (doc-of (lines (n "one") (n "two") "text")))
  (list-items d)
  (define (after from to s) (let ([c (changes (size d) (list (list from to s)))]) (define-values (new _back) (change-apply (rich-text-change c '()) d)) (list-items-moved? d new c)))
  (check-true (after 1 1 "x")) (check-true (after 3 3 "x") "at the end of an item") (check-true (after 0 3 "") "all of its text")
  (check-true (after 1 1 "\n") "the first item goes on as the first") (check-false (after 5 5 "\n") "but the second, after text that is no item, is the first") (check-false (after 2 5 ""))
  (define (with key value) (list-items-moved? d (rich-text (rich-text-rope d) (property-set-put (rich-text-properties d) 7 8 key value)) (changes-empty (size d))))
  (check-true (with 'bold #t)) (check-false (with 'list-level 2)))
