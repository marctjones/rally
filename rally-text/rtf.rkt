#lang racket/base
;; Styled text to RTF and back (rally #380), as word processors and TextEdit put it on the clipboard.
;;
;;   (styled-text->rtf st)   a document, all of it ASCII
;;   (rtf->styled-text rtf #:rich? [#f])  a styled-text, or #f for what is no RTF, is past the limits of text-runs.rkt, or has
;;                           text in an East Asian code page with no Unicode beside it: the plain text says that better
;;
;; RTF is groups in braces, control words that hold to the end of their group, and characters. A group may be a
;; "destination", such as a font table or a picture, whose characters are not the document's text. Only the font table is
;; read, for which fonts have characters of one width, a field's instruction, for where a link goes, and the colour table, for
;; what fills a cell. Pictures and embedded objects are passed over.
;;
;; With rich? it reads tables and the attributes of paragraphs, as rich-text.rkt has them (#363). RTF has no table, only rows, each
;; with the right edge of its cells: rows with no text between them are a table, and an edge that any of them has is one of its columns.
;; A table in a cell is lines, and so is everything when a table is larger than table-text.rkt lets one be. A paragraph's
;; list level is not written: RTF says that with a table of lists.
(require racket/list "styled-text.rkt" "text-runs.rkt" "table-text.rkt")
(provide styled-text->rtf rtf->styled-text)

;; ---- writing --------------------------------------------------------------------------------------------------------

(define heading-sizes #(40 32 28 26 24 24))   ; in half points, by level

(define (styled-text->rtf st)
  (define out (open-output-string))
  (define blocks (styled-text-blocks st))
  (define fills     ; a colour -> its number in the colour table
    (for*/fold ([fills (hash)]) ([block (in-list blocks)] #:when (table-block? block) [row (in-list (table-block-rows block))]
                                 [cell (in-list row)] #:when (cell-block? cell) [fill (in-value (fill-string (cell-block-fill cell)))]
                                 #:when (and fill (not (hash-has-key? fills fill))))
      (hash-set fills fill (add1 (hash-count fills)))))
  (write-string "{\\rtf1\\ansi\\ansicpg1252\\deff0{\\fonttbl{\\f0\\fswiss\\fcharset0 Arial;}{\\f1\\fmodern\\fcharset0 Courier New;}}" out)
  (unless (hash-empty? fills)
    (write-string "{\\colortbl;" out)
    (for ([fill (in-list (sort (hash-keys fills) < #:key (lambda (fill) (hash-ref fills fill))))])
      (define (part at) (string->number (substring fill at (+ at 2)) 16))
      (fprintf out "\\red~a\\green~a\\blue~a;" (part 1) (part 3) (part 5)))
    (write-string "}" out))
  (write-string "\\uc1\n" out)
  (for/fold ([after-paragraph? #f] #:result (void)) ([block (in-list blocks)])
    (when after-paragraph? (write-string "\\par\n" out))
    (if (table-block? block) (write-table block fills out) (write-paragraph block "" out))
    (paragraph-block? block))
  (write-string "}" out)
  (get-output-string out))
(define (fill-string fill) (and (string? fill) (regexp-match? #px"^#[0-9A-Fa-f]{6}$" fill) (string-downcase fill)))
(define twips 15)     ; in a logical pixel: 1440 to the inch
(define (in-twips x) (inexact->exact (round (* twips x))))

;; words: control words for the paragraph beside its own
(define (write-paragraph block words out)
  (define-values (line attributes) (values (paragraph-block-runs block) (paragraph-block-attributes block)))
  (define level (and (pair? line) (hash-ref (cdar line) 'heading #f)))
  (write-string "\\pard" out)
  (write-string words out)
  (case (hash-ref attributes 'align 'start) [(center) (write-string "\\qc" out)] [(end) (write-string "\\qr" out)] [(justify) (write-string "\\qj" out)] [else (void)])
  (for ([key+word (in-list '((indent-start . "\\li") (indent-end . "\\ri") (indent-first . "\\fi") (space-before . "\\sb") (space-after . "\\sa")))])
    (define value (hash-ref attributes (car key+word) #f))
    (when value (fprintf out "~a~a" (cdr key+word) (in-twips (length-value value)))))
  (if level
      (fprintf out "\\outlinelevel~a{\\b\\fs~a " (sub1 level) (vector-ref heading-sizes (sub1 level)))
      (write-string "{" out))
  (for ([run (in-list line)]) (write-run (car run) (cdr run) out))
  (write-string "}" out))

(define (write-table block fills out)
  (define widths (let ([even (/ 600 (length (table-block-widths block)))]) (for/list ([w (in-list (table-block-widths block))]) (max 1 (in-twips (or w even))))))
  (for ([row (in-list (table-block-rows block))])
    (write-string "\\trowd\\trgaph100" out)
    (for/fold ([left 0] #:result (void)) ([cell (in-list row)] [width (in-list widths)] [c (in-naturals)])
      ;; the cell on its right is covered in this row: a merged cell starts here, or goes on from above
      (define-values (below? right?) (if (covered-block? cell) (values (covered-block-below? cell) (covered-block-right? cell)) (values #f #f)))
      (define wide? (and (not right?) (< (add1 c) (length row)) (let ([next (list-ref row (add1 c))]) (and (covered-block? next) (covered-block-right? next)))))
      (cond [below? (write-string "\\clvmrg" out)]
            [(and (cell-block? cell) (> (cell-block-row-span cell) 1)) (write-string "\\clvmgf" out)])
      (cond [right? (write-string "\\clmrg" out)] [wide? (write-string "\\clmgf" out)])
      (for ([side (in-string "tlbr")]) (fprintf out "\\clbrdr~a\\brdrs\\brdrw10" side))
      (define fill (and (cell-block? cell) (fill-string (cell-block-fill cell))))
      (when fill (fprintf out "\\clcbpat~a" (hash-ref fills fill)))
      (fprintf out "\\cellx~a" (+ left width))
      (+ left width))
    (write-string "\n" out)
    (for ([cell (in-list row)])
      (if (cell-block? cell)
          (for ([paragraph (in-list (cell-block-paragraphs cell))] [i (in-naturals)])
            (unless (= i 0) (write-string "\\par\n" out))
            (write-paragraph paragraph "\\intbl" out))
          (write-string "\\pard\\intbl" out))
      (write-string "\\cell\n" out))
    (write-string "\\row\n" out)))

(define (write-run s style out)
  (define link (hash-ref style 'link #f))
  (when link
    (write-string "{\\field{\\*\\fldinst{HYPERLINK \"" out)
    ;; a quote or a backslash would end the address
    (for ([ch (in-string link)] #:unless (char-iso-control? ch))
      (case ch [(#\") (write-string "%22" out)] [(#\\) (write-string "%5C" out)] [else (write-rtf-char ch out)]))
    (write-string "\"}}{\\fldrslt " out))
  (write-string "{" out)
  (define words
    (for/list ([key+word (in-list '((bold . "\\b") (italic . "\\i") (underline . "\\ul") (strike . "\\strike") (code . "\\f1")))]
               #:when (hash-ref style (car key+word) #f))
      (cdr key+word)))
  (for ([word (in-list words)]) (write-string word out))
  (when (pair? words) (write-string " " out))   ; it ends the last word; with none it would be text
  (for ([ch (in-string s)]) (write-rtf-char ch out))
  (write-string "}" out)
  (when link (write-string "}}" out)))
(define (write-rtf-char ch out)
  (define code (char->integer ch))
  ;; a UTF-16 unit as the signed number RTF has it as, and what a reader without Unicode shows for it
  (define (unit n) (fprintf out "\\u~a?" (if (> n 32767) (- n 65536) n)))
  (cond [(memv ch '(#\\ #\{ #\})) (write-char #\\ out) (write-char ch out)]
        [(char=? ch #\tab) (write-string "\\tab " out)]
        [(char-iso-control? ch) (void)]
        [(< code 128) (write-char ch out)]
        [(< code 65536) (unit code)]
        [else (define above (- code 65536))
              (unit (+ #xD800 (quotient above 1024)))
              (unit (+ #xDC00 (remainder above 1024)))]))

;; ---- what holds in a group --------------------------------------------------------------------------------------------

;; into: where characters go: 'text, 'fonts (the font table), 'colors (the colour table), 'instruction (a field's) or 'nowhere.
;; attributes: the paragraph's. in-table?: it is in a table's cell.
;; fallback: how many characters follow a Unicode one for readers without Unicode. font: its number.
;; link: a box shared by the groups of one field, with where it goes or #f; result?: this is the field's text.
(struct group (into style hidden? fallback font link result? attributes in-table?))
(define document-group (group 'text plain-style #f 1 #f #f #f plain-style #f))

;; Destinations that are not the document's text and that older programs do not mark as ones to pass over.
(define skipped-words
  (for/hash ([word (in-list '("stylesheet" "info" "pict" "object" "nonshppict" "header" "headerl" "headerr" "headerf" "footer" "footerl"
                              "footerr" "footerf" "footnote" "ftnsep" "ftnsepc" "ftncn" "aftnsep" "aftnsepc" "aftncn" "listtable"
                              "listoverridetable" "rsidtbl" "generator" "themedata" "colorschememapping" "latentstyles" "datastore"
                              "xmlnstbl" "filetbl" "revtbl" "private" "tc" "tcn" "xe" "txe" "rxe" "do"))])
    (values word #t)))

(define word-characters
  (hash "emdash" #\u2014 "endash" #\u2013 "bullet" #\u2022 "lquote" #\u2018 "rquote" #\u2019 "ldblquote" #\u201C "rdblquote" #\u201D
        "emspace" #\u2003 "enspace" #\u2002 "qmspace" #\u2005 "zwj" #\u200D "zwnj" #\u200C "ltrmark" #\u200E "rtlmark" #\u200F))

;; ---- code pages -----------------------------------------------------------------------------------------------------

;; A code page as the characters of its bytes from 128 on, or #f for one of several bytes a character and one unknown.
(define (page-table name)
  (cond
    [(equal? name "CP1252") (for/vector ([b (in-range 128 256)]) (if (< b 160) (windows-1252 b) (integer->char b)))]
    [(member name '("CP932" "CP936" "CP949" "CP950" "CP1361" "CP65001")) #f]
    [(bytes-open-converter name "UTF-8")
     => (lambda (converter)
          (begin0 (for/vector ([b (in-range 128 256)])
                    (define-values (converted _used status) (bytes-convert converter (bytes b)))
                    (define s (bytes->string/utf-8 converted #\uFFFD))
                    (if (and (eq? status 'complete) (= (string-length s) 1)) (string-ref s 0) #\uFFFD))
                  (bytes-close-converter converter)))]
    [else #f]))
;; A font's \fcharset as a code page's name; #f: the document's own.
(define (charset-page charset)
  (case charset
    [(0 2) "CP1252"] [(77) "MACINTOSH"] [(128) "CP932"] [(129) "CP949"] [(130) "CP1361"] [(134) "CP936"] [(136) "CP950"]
    [(161) "CP1253"] [(162) "CP1254"] [(163) "CP1258"] [(177) "CP1255"] [(178) "CP1256"] [(186) "CP1257"] [(204) "CP1251"]
    [(222) "CP874"] [(238) "CP1250"]
    [else #f]))

;; ---- a table --------------------------------------------------------------------------------------------------------

;; What a row says of a cell. right: its right edge in twips. below?, beside?: the cell above, or before it, goes on here. fill: a
;; colour, or #f.
(struct edge (right below? beside? fill))
;; A row that was read. cells: their styled texts. edges: as many or more.
(struct row-text (cells edges))
(define near 30)    ; twips between two edges that are taken for one

;; Rows, first to last, as rows of cell-text, and the widths of the columns.
(define (rows->cells rows)
  ;; for each row its cells as (vector text right edge), a cell for each edge, and those that go on beside made one with the one before
  (define placed
    (for/list ([row (in-list rows)])
      (define n (max (length (row-text-cells row)) (length (row-text-edges row))))
      (define-values (cells _right)
        (for/fold ([cells '()] [right 0])
                  ([text (in-sequences (row-text-cells row) (in-cycle (list empty-cell)))] [e (in-sequences (row-text-edges row) (in-cycle '(#f)))]
                   [_ (in-range n)])
          (define to (if e (max (add1 right) (edge-right e)) (+ right 1500)))
          (values (if (and e (edge-beside? e) (pair? cells) (empty-cell? text))
                      (cons (vector (vector-ref (car cells) 0) to (vector-ref (car cells) 2)) (cdr cells))
                      (cons (vector text to e) cells))
                  to)))
      (reverse cells)))
  ;; the edges of all rows, near ones as one, each with its column
  (define all (remove-duplicates (sort (for*/list ([row (in-list placed)] [cell (in-list row)]) (vector-ref cell 1)) <)))
  (define stops
    (reverse (for/fold ([stops '()]) ([x (in-list all)]) (if (and (pair? stops) (< (- x (car stops)) near)) stops (cons x stops)))))
  (define column-of     ; an edge -> the column after it
    (for/fold ([table (hasheqv)] [rest stops] [k 0] #:result table) ([x (in-list all)])
      (define next? (and (pair? rest) (>= x (car rest))))
      (define k* (if next? (add1 k) k))
      (values (hash-set table x k*) (if next? (cdr rest) rest) k*)))
  ;; each row as (vector text column span edge). One with a cell of no width between two near edges has a column for each.
  (define spread
    (for/list ([row (in-list placed)])
      (define ends (for/list ([cell (in-list row)]) (hash-ref column-of (vector-ref cell 1))))
      (define apart? (for/and ([a (in-list (cons 0 ends))] [b (in-list ends)]) (< a b)))
      (for/list ([cell (in-list row)] [from (in-list (cons 0 ends))] [to (in-list ends)] [i (in-naturals)])
        (if apart?
            (vector (vector-ref cell 0) from (- to from) (vector-ref cell 2))
            (vector (vector-ref cell 0) i 1 (vector-ref cell 2))))))
  (define (place cell) (cons (vector-ref cell 1) (vector-ref cell 2)))
  (define (goes-on? cell) (and (vector-ref cell 3) (edge-below? (vector-ref cell 3)) (empty-cell? (vector-ref cell 0))))
  ;; from the last row up. under: how many cells that go on stand under each other from a place in the row below on
  (define upwards (reverse spread))
  (define-values (cells _under)
    (for/fold ([out '()] [under (hash)]) ([row (in-list upwards)] [above (in-list (append (cdr upwards) '(())))])
      (define places (for/hash ([cell (in-list above)]) (values (place cell) #t)))
      (define (below cell) (hash-ref under (place cell) 0))
      (values (cons (for/list ([cell (in-list row)] #:unless (and (goes-on? cell) (hash-ref places (place cell) #f)))
                      (define e (vector-ref cell 3))
                      (cell-text (vector-ref cell 0) (add1 (below cell)) (vector-ref cell 2) (and e (edge-fill e)) #f))
                    out)
              (for/hash ([cell (in-list row)] #:when (goes-on? cell)) (values (place cell) (add1 (below cell)))))))
  (values cells
          (if (ormap (lambda (row) (pair? (row-text-edges row))) rows)
              (for/list ([a (in-list (cons 0 stops))] [b (in-list stops)]) (length-value (/ (- b a) twips)))
              '())))
(define empty-cell (styled-text "\n" '()))
(define (empty-cell? st) (string=? (styled-text-string st) "\n"))

;; ---- reading --------------------------------------------------------------------------------------------------------

;; What the font table says of a font.
(struct font (fixed? charset))
(define no-font (font #f #f))

(define (rtf->styled-text s #:rich? [rich? #f])
  (unless (string? s) (raise-argument-error 'rtf->styled-text "string?" s))
  (define start (let skip ([i 0]) (if (and (< i (string-length s)) (char-whitespace? (string-ref s i))) (skip (add1 i)) i)))
  (define head "{\\rtf")
  (and (<= (string-length s) input-limit)
       (<= (+ start (string-length head)) (string-length s))
       (string=? (substring s start (+ start (string-length head))) head)
       (or (and rich? (let/ec stop (read-document s start (lambda () (stop #f)))))
           (read-document s start #f))))

;; too-large: #f to read tables as lines, else what to call when there is more in them than may be. It does not return.
(define (read-document s start too-large)
  (define n (string-length s))
  (define runs (make-runs))                    ; what is read goes here: the text between two tables, or a cell's
  (define line-open? #f)                       ; the text has something after its last line break
  (define pieces '())                          ; the styled texts before it, the last one first
  (define rows #f)                             ; those of the table that is read, the last one first, or #f
  (define row-cells '())                       ; those of the row that is read, the last one first
  (define table-size 0)                        ; how many cells the table has, those that only an edge tells of too
  (define edges '())                           ; of the row, the last one first
  (define below? #f)                           ; what is said of the edge that comes next
  (define beside? #f)
  (define fill #f)
  (define colors '())                          ; the colour table, the last one first
  (define color #f)                            ; the entry that is read: a list of red, green and blue, or #f
  (define (new-text!)
    (set! runs (make-runs))
    (set! line-open? #f))
  (define (piece! st) (set! pieces (cons (or st (too-large)) pieces)))
  (define (open-table! g)
    (unless rows
      (when line-open? (runs-char! runs #\newline (group-attributes g)))
      (piece! (runs-result runs))
      (new-text!)
      (set! rows '())
      (set! table-size 0)))
  (define (count-cells! n)
    (set! table-size (+ table-size n))
    (when (> table-size cell-limit) (too-large)))
  (define (close-cell! g)
    (runs-char! runs #\newline (group-attributes g))
    (set! row-cells (cons (or (runs-result runs) (too-large)) row-cells))
    (count-cells! 1)
    (new-text!))
  (define (close-row! g)
    (when (> (runs-length runs) 0) (close-cell! g))
    (when (or (pair? row-cells) (pair? edges))
      (count-cells! (max 0 (- (length edges) (length row-cells))))
      (set! rows (cons (row-text (reverse row-cells) (reverse edges)) rows)))
    (set! row-cells '()))
  (define (close-table! g)
    (when (or (pair? row-cells) (> (runs-length runs) 0)) (close-row! g))
    (when (pair? rows)
      (define-values (cells widths) (rows->cells (reverse rows)))
      (piece! (cells->table cells widths)))
    (set! rows #f)
    (new-text!))
  ;; Text comes in g: into a cell, or after the table that was read.
  (define (at-place! g)
    (when too-large
      (cond [(group-in-table? g) (open-table! g)]
            [rows (close-table! g)])))
  (define fonts (make-hash))
  (define font-name (open-output-string))      ; of the font whose entry is being read
  (define instruction (open-output-string))    ; of the field whose instruction is being read
  (define document-page "CP1252")
  (define tables (make-hash))                  ; a code page's name -> its table
  (define cells 0)                             ; cells ended since the last text: a tab each, unless the row ends
  (define high #f)                             ; the first half of a character written as two UTF-16 units
  (define fall 0)                              ; characters still to pass over after a Unicode one

  (define (font-of g) (hash-ref fonts (group-font g) no-font))
  (define (style-of g)
    (define style (group-style g))
    (define coded (if (font-fixed? (font-of g)) (hash-set style 'code #t) style))
    (define link (and (group-result? g) (group-link g) (unbox (group-link g))))
    (if link (hash-set coded 'link link) coded))
  ;; the style a group had last, made once: its characters come one at a time
  (define styled-group #f)
  (define styled-link #f)
  (define styled plain-style)
  (define (text-style g)
    (define link (and (group-link g) (unbox (group-link g))))
    (unless (and (eq? g styled-group) (eq? link styled-link))
      (set! styled-group g)
      (set! styled-link link)
      (set! styled (style-of g)))
    styled)

  (define (put-char! g ch)
    (case (group-into g)
      [(text)
       (unless (or (group-hidden? g) (and (char-iso-control? ch) (not (memv ch '(#\tab #\newline)))))
         (at-place! g)
         (set! line-open? (not (char=? ch #\newline)))
         (runs-string! runs (make-string cells #\tab) plain-style)
         (set! cells 0)
         (runs-char! runs ch (if (char=? ch #\newline) (if too-large (group-attributes g) plain-style) (text-style g))))]
      [(colors)
       (when (char=? ch #\;)
         (when (< (length colors) 1000) (set! colors (cons (and color (rgb->string color)) colors)))
         (set! color #f))]
      [(fonts)
       (cond [(char=? ch #\;)
              (define name (get-output-string font-name))
              (open-font-name!)
              (when (fixed-family? name) (update-font! g (lambda (f) (font #t (font-charset f)))))]
             [else (write-char ch font-name)])]
      [(instruction) (write-char ch instruction)]
      [else (void)]))
  (define (open-font-name!) (set! font-name (open-output-string)))
  (define (update-font! g f) (when (group-font g) (hash-set! fonts (group-font g) (f (font-of g)))))
  ;; A character that a reader without Unicode shows is passed over after the Unicode one that it stands for.
  (define (character! g ch)
    (cond [(> fall 0) (set! fall (sub1 fall))]
          [else (put-char! g ch)]))
  (define (unicode-unit! g unit)
    (define first-half high)
    (set! high #f)
    (cond [(<= #xD800 unit #xDBFF) (set! high unit)]
          [(<= #xDC00 unit #xDFFF)
           (when first-half (put-char! g (integer->char (+ 65536 (* 1024 (- first-half #xD800)) (- unit #xDC00)))))]
          [else (put-char! g (integer->char unit))])
    (set! fall (group-fallback g)))
  ;; Whether the byte could be read.
  (define (byte! g b)
    (cond
      [(> fall 0) (set! fall (sub1 fall)) #t]
      [(not (eq? (group-into g) 'text)) (when (< b 128) (put-char! g (integer->char b))) #t]
      [(< b 128) (put-char! g (integer->char b)) #t]
      [(and (= b #xB7) (eqv? (font-charset (font-of g)) 2)) (put-char! g #\u2022) #t]   ; the Symbol font's bullet
      [else
       (define name (or (charset-page (font-charset (font-of g))) document-page))
       (define table (hash-ref! tables name (lambda () (page-table name))))
       (and table (begin (put-char! g (vector-ref table (- b 128))) #t))]))
  (define (next-edge!)
    (set! below? #f)
    (set! beside? #f)
    (set! fill #f))
  (define (new-line! g) (unless (group-hidden? g) (put-char! g #\newline)))

  ;; g after the control word, with its number or #f. starred?: \* stood before it, so what is not known is passed over.
  (define (control g word num starred?)
    (define on? (not (eqv? num 0)))
    (define (with key value) (struct-copy group g [style (if value (hash-set (group-style g) key value) (hash-remove (group-style g) key))]))
    (define (paragraph key value) (struct-copy group g [attributes (if value (hash-set (group-attributes g) key value) (hash-remove (group-attributes g) key))]))
    (define (indent key [negative? #f])
      (define pixels (length-value (/ (or num 0) twips)))
      (paragraph key (and (not (zero? pixels)) (or negative? (> pixels 0)) pixels)))
    (case (group-into g)
      [(nowhere) g]
      [(colors)
       (define at (case word [("red") 0] [("green") 1] [("blue") 2] [else #f]))
       (when at (set! color (list-set (or color '(0 0 0)) at (max 0 (min 255 (or num 0))))))
       g]
      [(fonts)
       (case word
         [("f") (open-font-name!) (let ([in-font (struct-copy group g [font num])]) (update-font! in-font values) in-font)]
         [("fmodern") (update-font! g (lambda (f) (font #t (font-charset f)))) g]
         [("fprq") (when (eqv? num 1) (update-font! g (lambda (f) (font #t (font-charset f))))) g]
         [("fcharset") (update-font! g (lambda (f) (font (font-fixed? f) num))) g]
         [else (if starred? (struct-copy group g [into 'nowhere]) g)])]
      [else
       (case word
         [("par" "line" "sect" "page" "column") (new-line! g) g]
         [("tab") (put-char! g #\tab) g]
         [("cell" "nestcell")
          (cond [(and too-large (string=? word "cell"))
                 (set! cells 0)
                 (unless (group-hidden? g) (open-table! g) (close-cell! g))]
                [else (set! cells (add1 cells))])
          g]
         [("row" "nestrow")
          (set! cells 0)
          (if (and too-large (string=? word "row"))
              (when rows (close-row! g))
              (new-line! g))
          g]
         [("u") (when num (unicode-unit! g (bitwise-and num #xFFFF))) g]
         [("uc") (struct-copy group g [fallback (max 0 (min 100 (or num 1)))])]
         [("b") (with 'bold on?)]
         [("i") (with 'italic on?)]
         [("strike" "striked") (with 'strike on?)]
         [("ulnone") (with 'underline #f)]
         [("ul" "uld" "uldb" "ulw" "ulth" "uldash" "uldashd" "uldashdd" "ulwave") (with 'underline on?)]
         [("v" "deleted") (struct-copy group g [hidden? on?])]
         [("plain")
          (define level (hash-ref (group-style g) 'heading #f))
          (struct-copy group g [style (if level (hasheq 'heading level) plain-style)] [hidden? #f] [font #f])]
         [("f") (struct-copy group g [font num])]
         [("pard") (struct-copy group (with 'heading #f) [attributes plain-style] [in-table? #f])]
         [("intbl") (struct-copy group g [in-table? #t])]
         [("itap") (struct-copy group g [in-table? (and num (> num 0))])]
         [("ql") (paragraph 'align #f)]
         [("qr") (paragraph 'align 'end)]
         [("qc") (paragraph 'align 'center)]
         [("qj") (paragraph 'align 'justify)]
         [("li" "lin") (indent 'indent-start)]
         [("ri" "rin") (indent 'indent-end)]
         [("fi") (indent 'indent-first #t)]
         [("sb") (indent 'space-before)]
         [("sa") (indent 'space-after)]
         [("trowd") (set! edges '()) (next-edge!) g]
         [("clvmgf" "clmgf") g]
         [("clvmrg") (set! below? #t) g]
         [("clmrg") (set! beside? #t) g]
         [("clcbpat") (set! fill (and num (>= num 0) (< num (length colors)) (list-ref colors (- (length colors) num 1)))) g]
         [("cellx")
          (when too-large
            (when (>= (length edges) column-limit) (too-large))
            (set! edges (cons (edge (max -100000 (min 100000 (or num 0))) below? beside? fill) edges)))
          (next-edge!)
          g]
         [("colortbl") (struct-copy group g [into (if too-large 'colors 'nowhere)])]
         [("outlinelevel") (with 'heading (and num (<= 0 num 5) (add1 num)))]
         [("ansicpg") (when num (set! document-page (format "CP~a" num))) g]
         [("mac") (set! document-page "MACINTOSH") g]
         [("pc") (set! document-page "CP437") g]
         [("pca") (set! document-page "CP850") g]
         [("fonttbl") (struct-copy group g [into 'fonts])]
         [("field") (struct-copy group g [link (box #f)] [result? #f])]
         [("fldinst") (set! instruction (open-output-string)) (struct-copy group g [into 'instruction])]
         [("fldrslt") (struct-copy group g [result? #t])]
         [else
          (define ch (hash-ref word-characters word #f))
          (cond [ch (put-char! g ch) g]
                [(or starred? (hash-ref skipped-words word #f)) (struct-copy group g [into 'nowhere])]
                [else g])])]))
  ;; What is left when inner ends inside outer.
  (define (close! inner outer)
    (when (and (eq? (group-into inner) 'instruction) (not (eq? (group-into outer) 'instruction)) (group-link inner))
      (define m (regexp-match #rx"HYPERLINK +\"([^\"]*)\"" (get-output-string instruction)))
      (set-box! (group-link inner) (and m (allowed-link (cadr m))))))

  ;; at: the index in s. g: what holds there, in the groups `around`, the innermost first, depth of them
  (let loop ([at start] [g document-group] [around '()] [depth 0] [starred? #f])
    (define (finish)
      (when rows (close-table! g))
      (define last-piece (runs-result runs))
      (if (null? pieces) last-piece (and last-piece (pieces-result (reverse (cons last-piece pieces))))))
    (cond
      [(> depth depth-limit) #f]
      [(>= at n) (finish)]
      [else
       (define ch (string-ref s at))
       (define next (if (< (add1 at) n) (string-ref s (add1 at)) #\nul))
       (define (on [after (add1 at)] [g g]) (loop after g around depth #f))
       (case ch
         [(#\{) (set! fall 0) (loop (add1 at) g (cons g around) (add1 depth) #f)]
         [(#\})
          (set! fall 0)
          (cond [(null? around) (finish)]
                [else
                 (close! g (car around))
                 (if (null? (cdr around)) (finish) (loop (add1 at) (car around) (cdr around) (sub1 depth) #f))])]
         [(#\return #\newline #\nul) (loop (add1 at) g around depth starred?)]
         [(#\\)
          (cond
            [(letter? next)
             (define word-end (let scan ([i (add1 at)]) (if (and (< i n) (letter? (string-ref s i))) (scan (add1 i)) i)))
             (define-values (num num-end) (read-number s word-end n))
             (define after (if (and (< num-end n) (char=? (string-ref s num-end) #\space)) (add1 num-end) num-end))
             (define word (if (<= (- word-end at) 33) (substring s (add1 at) word-end) ""))
             (set! fall 0)
             (if (equal? word "bin")
                 (on (min n (+ after (max 0 (or num 0)))))   ; bytes that are no RTF
                 (on after (control g word num starred?)))]
            [else
             (define after (min n (+ at 2)))
             (case next
               [(#\')
                (define b (and (<= (+ at 4) n) (hex-digit (string-ref s (+ at 2))) (hex-digit (string-ref s (+ at 3)))
                               (+ (* 16 (hex-digit (string-ref s (+ at 2)))) (hex-digit (string-ref s (+ at 3))))))
                (cond [(not b) (on after)]
                      [(byte! g b) (on (+ at 4))]
                      [else #f])]
               [(#\*) (loop after g around depth #t)]
               [(#\\ #\{ #\}) (character! g next) (on after)]
               [(#\~) (character! g #\u00A0) (on after)]
               [(#\_) (character! g #\u2011) (on after)]
               [(#\newline #\return) (when (eq? (group-into g) 'text) (new-line! g)) (on after)]
               [else (on after)])])]
         [else (character! g ch) (on)])])))

(define (letter? ch) (or (char<=? #\a ch #\z) (char<=? #\A ch #\Z)))
(define (digit? ch) (char<=? #\0 ch #\9))
(define (hex-digit ch)
  (cond [(digit? ch) (- (char->integer ch) 48)]
        [(char<=? #\a (char-downcase ch) #\f) (- (char->integer (char-downcase ch)) 87)]
        [else #f]))
;; The number of a control word that starts at `at`, or #f, and the index after it. No word has more than ten digits.
(define (read-number s at n)
  (define minus? (and (< (add1 at) n) (char=? (string-ref s at) #\-) (digit? (string-ref s (add1 at)))))
  (define from (if minus? (add1 at) at))
  (define end (let scan ([i from]) (if (and (< i n) (< (- i from) 10) (digit? (string-ref s i))) (scan (add1 i)) i)))
  (if (= end from)
      (values #f at)
      (let ([num (string->number (substring s from end) 10)]) (values (if minus? (- num) num) end))))
