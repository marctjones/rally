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
;; A table in a cell is lines, and so is everything when a table is larger than table-text.rkt lets one be.
;;
;; RTF counts the items of lists itself (#435): a table of lists says how each level of one is numbered, and a paragraph which list and
;; which level it is in. Where rich text starts a number anew, or an item looks different from those before it, a new list begins here.
;; An item's further paragraphs, which have no marker, are written as indented text, for RTF has no word for them.
(require racket/list racket/string "styled-text.rkt" "text-runs.rkt" "table-text.rkt" "breaks.rkt" "lists.rkt")
(provide styled-text->rtf rtf->styled-text read-rtf)      ; read-rtf: for exchange.rkt

;; ---- writing --------------------------------------------------------------------------------------------------------

(define heading-sizes #(40 32 28 26 24 24))   ; in half points, by level

(define (styled-text->rtf st)
  (define out (open-output-string))
  (define blocks (styled-text-blocks st))
  (define cells (for*/list ([block (in-list blocks)] #:when (table-block? block) [row (in-list (table-block-rows block))] [cell (in-list row)] #:when (cell-block? cell)) cell))
  (define paragraphs (append-map (lambda (block) (if (table-block? block) (table-paragraphs block) (list block))) blocks))
  (define fills     ; a colour -> its number in the colour table
    (for/fold ([fills (hash)]) ([color (in-list (append (map cell-block-fill cells) (append-map paragraph-colors paragraphs)))])
      (define fill (solid-color color))
      (if (and fill (not (hash-has-key? fills fill))) (hash-set fills fill (add1 (hash-count fills))) fills)))
  (define-values (lists places) (lists-of paragraphs))
  (write-string "{\\rtf1\\ansi\\ansicpg1252\\deff0{\\fonttbl{\\f0\\fswiss\\fcharset0 Arial;}{\\f1\\fmodern\\fcharset0 Courier New;}}" out)
  (unless (hash-empty? fills)
    (write-string "{\\colortbl;" out)
    (for ([fill (in-list (sort (hash-keys fills) < #:key (lambda (fill) (hash-ref fills fill))))])
      (define (part at) (string->number (substring fill at (+ at 2)) 16))
      (fprintf out "\\red~a\\green~a\\blue~a;" (part 1) (part 3) (part 5)))
    (write-string "}" out))
  (write-string "\\uc1\n" out)
  (unless (null? lists) (write-lists lists out))
  (define (put-paragraph block words) (write-paragraph block words fills (hash-ref places block #f) out))
  (for/fold ([after-paragraph? #f] #:result (void)) ([block (in-list blocks)])
    (when after-paragraph? (write-string "\\par\n" out))
    (if (table-block? block) (write-table block fills put-paragraph out) (put-paragraph block ""))
    (paragraph-block? block))
  (write-string "}" out)
  (get-output-string out))
(define (table-paragraphs t)
  (for*/list ([row (in-list (table-block-rows t))] [cell (in-list row)] #:when (cell-block? cell) [p (in-list (cell-block-paragraphs cell))]) p))
(define border-words '((border-top . "\\brdrt") (border-end . "\\brdrr") (border-bottom . "\\brdrb") (border-start . "\\brdrl")))
(define (paragraph-colors block)
  (define attributes (paragraph-block-attributes block))
  (cons (hash-ref attributes 'background #f)
        (for*/list ([key (in-list (map car border-words))] [border (in-value (hash-ref attributes key #f))] #:when (pair? border)) (cadr border))))
(define twips 15)     ; in a logical pixel: 1440 to the inch
(define (in-twips x) (inexact->exact (round (* twips x))))
(define one-line 240)  ; \sl of a line that is as high as its letters need

;; A list as RTF has one: its number, and what is said of each level that an item of it is on, level -> (list marker format first-number).
(struct rtf-list (id levels))
(define most-levels 9)
;; The lists that the items among the paragraphs are in, and for each item (cons list-number level).
(define (lists-of paragraphs)
  (define-values (lists places _counted)
    (for/fold ([lists '()] [places (hasheq)] [counted (hasheqv)])     ; counted: level -> the number that comes next there, in the last list
              ([block (in-list paragraphs)] #:when (and (paragraph-block-item block) (not (eq? (list-item-marker (paragraph-block-item block)) 'none))))
      (define item (paragraph-block-item block))
      (define-values (level marker number) (values (min most-levels (list-item-level item)) (list-item-marker item) (or (list-item-number item) 1)))
      (define format (hash-ref (paragraph-block-attributes block) 'list-format #f))
      (define levels (if (null? lists) (hasheqv) (rtf-list-levels (car lists))))
      (define said (hash-ref levels level #f))
      (define same? (and said (eq? (car said) marker) (equal? (cadr said) format)))
      (define goes-on? (or (null? lists) (not said) (and same? (or (eq? marker 'bullet) (= number (hash-ref counted level (caddr said)))))))
      (define outer (for/hasheqv ([(l next) (in-hash counted)] #:when (< l level)) (values l next)))
      (define here (list marker format number))
      (define list-now
        (cond [(and goes-on? (pair? lists)) (if said (car lists) (rtf-list (rtf-list-id (car lists)) (hash-set levels level here)))]
              ;; a new one, whose outer levels start where they are, for the numbers that this level shows of them
              [else (rtf-list (add1 (length lists))
                              (for/fold ([new (hasheqv level here)]) ([(l next) (in-hash outer)] #:when (hash-ref levels l #f))
                                (define was (hash-ref levels l))
                                (hash-set new l (list (car was) (cadr was) (max 0 (sub1 next))))))]))
      (values (cons list-now (if (and goes-on? (pair? lists)) (cdr lists) lists))
              (hash-set places block (cons (rtf-list-id list-now) level))
              (hash-set outer level (add1 number)))))
  (values (reverse lists) places))
(define (write-lists lists out)
  (write-string "{\\*\\listtable" out)
  (for ([l (in-list lists)])
    (fprintf out "{\\list\\listtemplateid~a" (rtf-list-id l))
    (for ([level (in-range 1 (add1 most-levels))])
      (define-values (marker format start) (apply values (hash-ref (rtf-list-levels l) level '(decimal #f 1))))
      (define kind (cdr (assq marker list-kinds)))
      (fprintf out "{\\listlevel\\levelnfc~a\\levelnfcn~a\\leveljc0\\leveljcn0\\levelfollow0\\levelstartat~a{\\leveltext" kind kind start)
      (write-level-text (or format (if (eq? marker 'bullet) "\u2022" (string-append "%" (number->string level) "."))) (eq? marker 'bullet) level out)
      (fprintf out "\\fi-360\\li~a}" (* list-indent level)))
    (fprintf out "{\\listname ;}\\listid~a}" (rtf-list-id l)))
  (write-string "}{\\*\\listoverridetable" out)
  (for ([l (in-list lists)]) (fprintf out "{\\listoverride\\listid~a\\listoverridecount0\\ls~a}" (rtf-list-id l) (rtf-list-id l)))
  (write-string "}\n" out))
(define list-indent 360)     ; 24 logical pixels a level, as a view has it
(define list-kinds '((decimal . 0) (upper-roman . 1) (lower-roman . 2) (upper-letter . 3) (lower-letter . 4) (bullet . 23)))
;; How long the text is, the text with each number as the level it is of, from 0; and then where in it those are.
(define (write-level-text format bullet? level out)
  (define parts     ; characters, and levels
    (let loop ([chars (string->list format)])
      (cond [(null? chars) '()]
            [(and (not bullet?) (char=? (car chars) #\%) (pair? (cdr chars)) (char<=? #\1 (cadr chars) #\9))
             (define l (- (char->integer (cadr chars)) 49))
             (if (< l level) (cons l (loop (cddr chars))) (loop (cddr chars)))]
            [else (cons (car chars) (loop (cdr chars)))])))
  (define (hex n) (string-append "\\'" (if (< n 16) "0" "") (number->string n 16)))
  (write-string (hex (length parts)) out)
  (for ([part (in-list parts)]) (if (char? part) (write-rtf-char part out) (write-string (hex part) out)))
  (write-string ";}{\\levelnumbers" out)
  (for ([part (in-list parts)] [i (in-naturals 1)] #:unless (char? part)) (write-string (hex i) out))
  (write-string ";}" out))

;; words: control words for the paragraph beside its own. fills: a colour's number. place: of an item, its list and level
(define (write-paragraph block words fills place out)
  (define-values (line attributes) (values (paragraph-block-runs block) (paragraph-block-attributes block)))
  (define level (and (pair? line) (hash-ref (cdar line) 'heading #f)))
  (write-string "\\pard" out)
  (write-string words out)
  (case (hash-ref attributes 'align 'start) [(center) (write-string "\\qc" out)] [(end) (write-string "\\qr" out)] [(justify) (write-string "\\qj" out)] [else (void)])
  (define item (paragraph-block-item block))
  (when place (fprintf out "\\ls~a\\ilvl~a" (car place) (sub1 (cdr place))))
  (for ([key+word (in-list '((indent-start . "\\li") (indent-end . "\\ri") (indent-first . "\\fi") (space-before . "\\sb") (space-after . "\\sa")))])
    (define key (car key+word))
    (define value (cond [(and place (eq? key 'indent-first)) (/ list-indent (- twips))]
                        [(and item (eq? key 'indent-start)) (hash-ref attributes key (/ (* list-indent (list-item-level item)) twips))]
                        [else (hash-ref attributes key #f)]))
    (when value (fprintf out "~a~a" (cdr key+word) (in-twips (length-value value)))))
  (define spacing (hash-ref attributes 'line-spacing #f))
  (when spacing (fprintf out "\\sl~a\\slmult1" (inexact->exact (round (* one-line spacing)))))
  (for ([stop (in-list (hash-ref attributes 'tab-stops '()))])
    (write-string (case (cadr stop) [(center) "\\tqc"] [(end) "\\tqr"] [(decimal) "\\tqdec"] [else ""]) out)
    (write-string (case (caddr stop) [(dots) "\\tldot"] [(line) "\\tlul"] [else ""]) out)
    (fprintf out "\\tx~a" (in-twips (length-value (car stop)))))
  (for* ([key+word (in-list border-words)] [border (in-value (hash-ref attributes (car key+word) #f))] #:when border)
    (define color (and (pair? border) (hash-ref fills (solid-color (cadr border)) #f)))
    (fprintf out "~a\\brdrs\\brdrw~a\\brsp60~a" (cdr key+word) (min 255 (max 1 (in-twips (if (pair? border) (car border) border)))) (if color (format "\\brdrcf~a" color) "")))
  (define ground (hash-ref fills (solid-color (hash-ref attributes 'background #f)) #f))
  (when ground (fprintf out "\\cbpat~a" ground))
  ;; for a program that knows no lists
  (when (and place (non-empty-string? (list-item-label item)))
    (write-string "{\\listtext " out)
    (for ([ch (in-string (list-item-label item))]) (write-rtf-char ch out))
    (write-string "\\tab}" out))
  (if level
      (fprintf out "\\outlinelevel~a{\\b\\fs~a " (sub1 level) (vector-ref heading-sizes (sub1 level)))
      (write-string "{" out))
  (for ([run (in-list line)]) (write-run (car run) (cdr run) out))
  (write-string "}" out))

(define (write-table block fills put-paragraph out)
  (define widths (let ([even (/ 600 (length (table-block-widths block)))]) (for/list ([w (in-list (table-block-widths block))]) (max 1 (in-twips (or w even))))))
  (for ([row (in-list (table-block-rows block))])
    (write-string "\\trowd\\trgaph100" out)
    (when (from-right? block) (write-string "\\rtlrow" out))
    (for/fold ([left 0] #:result (void)) ([cell (in-list row)] [width (in-list widths)] [c (in-naturals)])
      ;; the cell on its right is covered in this row: a merged cell starts here, or goes on from above
      (define-values (below? right?) (if (covered-block? cell) (values (covered-block-below? cell) (covered-block-right? cell)) (values #f #f)))
      (define wide? (and (not right?) (< (add1 c) (length row)) (let ([next (list-ref row (add1 c))]) (and (covered-block? next) (covered-block-right? next)))))
      (cond [below? (write-string "\\clvmrg" out)]
            [(and (cell-block? cell) (> (cell-block-row-span cell) 1)) (write-string "\\clvmgf" out)])
      (cond [right? (write-string "\\clmrg" out)] [wide? (write-string "\\clmgf" out)])
      (for ([side (in-string "tlbr")]) (fprintf out "\\clbrdr~a\\brdrs\\brdrw10" side))
      (define fill (and (cell-block? cell) (solid-color (cell-block-fill cell))))
      (when fill (fprintf out "\\clcbpat~a" (hash-ref fills fill)))
      (fprintf out "\\cellx~a" (+ left width))
      (+ left width))
    (write-string "\n" out)
    (for ([cell (in-list row)])
      (if (cell-block? cell)
          (for ([paragraph (in-list (cell-block-paragraphs cell))] [i (in-naturals)])
            (unless (= i 0) (write-string "\\par\n" out))
            (put-paragraph paragraph "\\intbl"))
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

;; into: where characters go: 'text, 'fonts (the font table), 'colors (the colour table), 'lists (the tables of lists), 'level (what a list's
;; level shows), 'instruction (a field's) or 'nowhere.
;; attributes: the paragraph's, and what is read of it under names of this module's own, reading-keys, until it ends. in-table?: it is in a table's cell.
;; fallback: how many characters follow a Unicode one for readers without Unicode. font: its number.
;; link: a box shared by the groups of one field, with where it goes or #f; result?: this is the field's text.
(struct group (into style hidden? fallback font link result? attributes in-table?))
(define document-group (group 'text plain-style #f 1 #f #f #f plain-style #f))

;; Destinations that are not the document's text and that older programs do not mark as ones to pass over.
(define skipped-words
  (for/hash ([word (in-list '("stylesheet" "info" "pict" "object" "nonshppict" "header" "headerl" "headerr" "headerf" "footer" "footerl"
                              "footerr" "footerf" "footnote" "ftnsep" "ftnsepc" "ftncn" "aftnsep" "aftnsepc" "aftncn" "rsidtbl" "generator" "themedata" "colorschememapping" "latentstyles" "datastore"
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

(define (rtf->styled-text s #:rich? [rich? #f]) (read-rtf s rich?))
(define (read-rtf s rich?)
  (unless (string? s) (raise-argument-error 'rtf->styled-text "string?" s))
  (define start (let skip ([i 0]) (if (and (< i (string-length s)) (char-whitespace? (string-ref s i))) (skip (add1 i)) i)))
  (define head "{\\rtf")
  (and (<= (string-length s) input-limit)
       (<= (+ start (string-length head)) (string-length s))
       (string=? (substring s start (+ start (string-length head))) head)
       (or (and rich? (let ([st (let/ec stop (read-document s start (lambda () (stop #f))))]) (and st (without-needless-starts st))))
           (read-document s start #f))))

;; ---- reading: tokens ------------------------------------------------------------------------------------------------

;; What stands at `at` in s, which has n characters: its kind, up to two values, and the index after it, which is never more than n.
;;   'open, 'close     a brace                    'star     \*: what the next word is of may be passed over
;;   'word word num    a control word, with its number or #f      'char ch    a character
;;   'byte b           a character as a byte of a code page       'line      a line's end, written as a backslash and a line break
;;   'data             bytes that are no RTF      'blank    nothing      'unknown    an escape that is none
(define (next-token s at n)
  (define ch (string-ref s at))
  (define next (if (< (add1 at) n) (string-ref s (add1 at)) #\nul))
  (define after (min n (+ at 2)))
  (case ch
    [(#\{) (values 'open #f #f (add1 at))]
    [(#\}) (values 'close #f #f (add1 at))]
    [(#\return #\newline #\nul) (values 'blank #f #f (add1 at))]
    [(#\\)
     (case next
       [(#\')
        (define-values (high low) (if (<= (+ at 4) n) (values (hex-digit (string-ref s (+ at 2))) (hex-digit (string-ref s (+ at 3)))) (values #f #f)))
        (if (and high low) (values 'byte (+ (* 16 high) low) #f (+ at 4)) (values 'unknown #f #f after))]
       [(#\*) (values 'star #f #f after)]
       [(#\\ #\{ #\}) (values 'char next #f after)]
       [(#\~) (values 'char #\u00A0 #f after)]
       [(#\_) (values 'char #\u2011 #f after)]
       [(#\newline #\return) (values 'line #f #f after)]
       [else (if (letter? next) (word-token s at n) (values 'unknown #f #f after))])]
    [else (values 'char ch #f (add1 at))]))
(define (word-token s at n)
  (define word-end (let scan ([i (add1 at)]) (if (and (< i n) (letter? (string-ref s i))) (scan (add1 i)) i)))
  (define-values (num num-end) (read-number s word-end n))
  (define after (if (and (< num-end n) (char=? (string-ref s num-end) #\space)) (add1 num-end) num-end))
  (define word (if (<= (- word-end at) 33) (substring s (add1 at) word-end) ""))
  (if (string=? word "bin")
      (values 'data #f #f (min n (+ after (max 0 (or num 0)))))
      (values 'word word num after)))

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

;; ---- reading: words that say how text looks ---------------------------------------------------------------------------

;; g after such a word, with its number or #f; or #f for another word. Nothing else is changed by one.
(define (formatted g word num)
  (define on? (not (eqv? num 0)))
  (define (with key value) (struct-copy group g [style (if value (hash-set (group-style g) key value) (hash-remove (group-style g) key))]))
  (define (paragraph key value) (struct-copy group g [attributes (if value (hash-set (group-attributes g) key value) (hash-remove (group-attributes g) key))]))
  (define (indent key [negative? #f])
    (define pixels (length-value (/ (or num 0) twips)))
    (paragraph key (and (not (zero? pixels)) (or negative? (> pixels 0)) pixels)))
  (case word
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
    [("uc") (struct-copy group g [fallback (max 0 (min 100 (or num 1)))])]
    [("outlinelevel") (with 'heading (and num (<= 0 num 5) (add1 num)))]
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
    [("sl") (paragraph 'sl num)]
    [("slmult")
     (define spacing (length-value (/ (hash-ref (group-attributes g) 'sl 0) one-line)))
     (paragraph 'line-spacing (and (eqv? num 1) (< 1 spacing 10) spacing))]
    [("tqc") (paragraph 'tab-align 'center)]
    [("tqr") (paragraph 'tab-align 'end)]
    [("tqdec") (paragraph 'tab-align 'decimal)]
    [("tldot") (paragraph 'tab-leader 'dots)]
    [("tlul") (paragraph 'tab-leader 'line)]
    [("tx")
     (define a (group-attributes g))
     (define stops (hash-ref a 'tab-stops '()))
     (define at (length-value (/ (or num 0) twips)))
     (define next
       (if (and (> at 0) (< (length stops) 50) (not (hash-ref a 'list-tab #f)))
           (sort (cons (list at (hash-ref a 'tab-align 'start) (hash-ref a 'tab-leader #f)) (filter (lambda (stop) (not (= (car stop) at))) stops)) < #:key car)
           stops))
     (struct-copy group (paragraph 'tab-stops (and (pair? next) next))
                  [attributes (without (if (pair? next) (hash-set a 'tab-stops next) a) '(tab-align tab-leader list-tab))])]
    [("jclisttab") (paragraph 'list-tab #t)]     ; the stop after it is of the item's number
    [("ls") (paragraph 'ls (and num (> num 0) num))]
    [("ilvl") (paragraph 'ilvl (and num (<= 0 num 8) num))]
    [("brdrt") (paragraph 'edges '(border-top))]
    [("brdrr") (paragraph 'edges '(border-end))]
    [("brdrb") (paragraph 'edges '(border-bottom))]
    [("brdrl") (paragraph 'edges '(border-start))]
    [("box") (paragraph 'edges '(border-top border-end border-bottom border-start))]
    ;; what follows these is of a cell, a row or a page
    [("clbrdrt" "clbrdrl" "clbrdrb" "clbrdrr" "trbrdrt" "trbrdrl" "trbrdrb" "trbrdrr" "trbrdrh" "trbrdrv" "brdrbtw" "brdrbar" "pgbrdrt" "pgbrdrl" "pgbrdrb" "pgbrdrr")
     (paragraph 'edges #f)]
    [("brdrs" "brdrth" "brdrdb" "brdrdot" "brdrdash" "brdrhair" "brdrdashsm" "brdrtriple") (borders g (lambda (_width color) (bordered 1 color)))]
    [("brdrw") (borders g (lambda (_width color) (let ([n (length-value (/ (or num 0) twips))]) (and (> n 0) (bordered n color)))))]
    [("brdrnone" "brdrnil") (borders g (lambda (_width _color) #f))]
    [else #f]))

;; g with the borders that it is read of as proc says, a procedure of their width and colour, each #f when it isn't known.
(define (borders g proc)
  (define a (group-attributes g))
  (struct-copy group g [attributes (for/fold ([a a]) ([key (in-list (hash-ref a 'edges '()))])
                                     (define old (hash-ref a key #f))
                                     (define new (if (pair? old) (proc (car old) (cadr old)) (proc old #f)))
                                     (if new (hash-set a key new) (hash-remove a key)))]))
;; Black is what most programs write for the colour of the text, which on a dark window is another.
(define (bordered width color) (if (and color (not (string=? color "#000000"))) (list width color) width))
(define reading-keys '(sl tab-align tab-leader list-tab ls ilvl edges))
(define (without attributes keys) (for/fold ([a attributes]) ([key (in-list keys)]) (hash-remove a key)))

;; ---- reading: lists ---------------------------------------------------------------------------------------------------

;; What the tables say so far. levels: of the list that is read, (cons marker (cons format first-number)), the last one first. lists: listid -> a vector
;; of its levels. override?: an entry of the second table is read, not a list. overrides: ls -> (cons listid (hash level -> first-number)). id: of the list that an entry of the second table is for.
(struct list-table (levels lists overrides id override?) #:mutable)
(define (new-list-table) (list-table '() (hash) (hash) #f #f))
(define most-lists 5000)
;; A word of the tables.
(define (list-word! t word num)
  (define (level! proc)
    (when (pair? (list-table-levels t)) (set-list-table-levels! t (cons (proc (car (list-table-levels t))) (cdr (list-table-levels t))))))
  (case word
    [("list" "listoverride") (set-list-table-levels! t '()) (set-list-table-id! t #f) (set-list-table-override?! t (string=? word "listoverride"))]
    [("listlevel" "lfolevel") (when (< (length (list-table-levels t)) most-levels) (set-list-table-levels! t (cons (list 'decimal #f #f) (list-table-levels t))))]
    [("levelnfc" "levelnfcn")
     (define marker (for/or ([kind (in-list list-kinds)]) (and (eqv? (cdr kind) num) (car kind))))
     (level! (lambda (l) (cons (or marker (if (eqv? num 255) 'none 'decimal)) (cdr l))))]
    [("levelstartat") (level! (lambda (l) (list (car l) (cadr l) (max 0 (min 1000000 (or num 1))))))]
    [("listid") (set-list-table-id! t num)]
    [("ls")
     (when (and num (< (hash-count (list-table-overrides t)) most-lists))
       (set-list-table-overrides! t (hash-set (list-table-overrides t) num
                                              (cons (list-table-id t)
                                                    (for/hasheqv ([l (in-list (reverse (list-table-levels t)))] [i (in-naturals)] #:when (caddr l)) (values i (caddr l)))))))]
    [else (void)]))
;; At the end of a group in the first table: a list that has its id is done.
(define (list-done! t)
  (define id (list-table-id t))
  (when (and id (not (list-table-override? t)) (pair? (list-table-levels t)) (< (hash-count (list-table-lists t)) most-lists))
    (set-list-table-lists! t (hash-set (list-table-lists t) id (list->vector (reverse (list-table-levels t)))))
    (set-list-table-levels! t '())
    (set-list-table-id! t #f)))
;; chars: how many there are, and they, with the levels whose numbers are shown as characters from 0 to 8.
(define (level-shows! t chars)
  (define levels (list-table-levels t))
  (when (and (pair? levels) (pair? chars))
    (define shown (take (cdr chars) (min (length (cdr chars)) (char->integer (car chars)))))
    (define s (string-append* (for/list ([ch (in-list shown)]) (if (char<=? ch #\u8) (format "%~a" (add1 (char->integer ch))) (string ch)))))
    (define l (car levels))
    (define usual? (if (eq? (car l) 'bullet)
                       ;; a letter is one of a font of pictures, or Word's "o"
                       (not (and (= (string-length s) 1)
                                 (let ([ch (string-ref s 0)]) (not (or (char-alphabetic? ch) (char-numeric? ch) (char-whitespace? ch) (eq? (char-general-category ch) 'co) (char=? ch #\u2022))))))
                       (string=? s (format "%~a." (length levels)))))
    (set-list-table-levels! t (cons (list (car l) (and (not usual?) (paragraph-attribute? 'list-format s) s) (caddr l)) (cdr levels)))))

;; Where the counting of items is. numbers: (cons listid level) -> the last number. last: level -> the last number of any list. begun: the ls that
;; were seen. more?: the paragraph goes on after a line's end inside it.
(struct counting (numbers last begun more?) #:mutable)
(define (new-counting) (counting (hash) (hasheqv) (hasheqv) #f))
;; The attributes of a paragraph that ends, or of a line in one, as rich text has them. It counts the item.
(define (settled! attributes t c line?)
  (define plain (without attributes reading-keys))
  (define-values (ls level) (values (hash-ref attributes 'ls #f) (hash-ref attributes 'ilvl 0)))
  (cond
    [(not ls) (set-counting-more?! c #f) plain]
    [else
     (define said (let ([a (hash-remove plain 'indent-first)]) (if (eqv? (hash-ref a 'indent-start #f) (/ (* list-indent (add1 level)) twips)) (hash-remove a 'indent-start) a)))
     (define item (hash-set said 'list-level (add1 level)))
     (define override (hash-ref (list-table-overrides t) ls (cons ls (hasheqv))))
     (define levels (hash-ref (list-table-lists t) (car override) (vector)))
     (define-values (marker format start) (apply values (if (< level (vector-length levels)) (vector-ref levels level) '(bullet #f 1))))
     (define shown (if format (hash-set item 'list-format format) item))
     (define more? (counting-more? c))
     (set-counting-more?! c line?)
     (cond
       [(or more? (eq? marker 'none)) (hash-set item 'list-marker 'none)]
       [(eq? marker 'bullet) shown]
       [else
        (define id (car override))
        (define begins (and (not (hash-ref (counting-begun c) ls #f)) (hash-ref (cdr override) level #f)))
        (define before (and (not begins) (hash-ref (counting-numbers c) (cons id level) #f)))
        (define number (if before (add1 before) (or begins start 1)))
        (define on? (and before (eqv? (hash-ref (counting-last c) level #f) before)))
        (set-counting-begun! c (hash-set (counting-begun c) ls #t))
        (set-counting-numbers! c (for/fold ([numbers (hash-set (counting-numbers c) (cons id level) number)]) ([l (in-range (add1 level) most-levels)])
                                   (hash-remove numbers (cons id l))))
        (set-counting-last! c (hash-set (counting-last c) level number))
        (hash-set* shown 'list-marker marker 'list-start (if on? 'continue number))])]))

;; ---- reading: the text and its tables ---------------------------------------------------------------------------------

;; Where the characters go: the text between two tables, or a cell's.
;; too-large: #f to read tables as lines, else what to call when there is more in them than may be. It does not return.
;; runs: what is read. line-open?: it has something after its last line break. pieces: the styled texts before it.
;; rows: those of the table that is read, or #f; size: how many cells it has, those that only an edge tells of too.
;; cells, edges: of the row that is read. below?, beside?, fill: what is said of the edge that comes next. Each list has its last first.
(struct body (too-large runs line-open? pieces rows size cells edges below? beside? fill) #:mutable)
(define (new-body too-large) (body too-large (make-runs) #f '() #f 0 '() '() #f #f #f))

(define (body-new-text! b)
  (set-body-runs! b (make-runs))
  (set-body-line-open?! b #f))
(define (body-piece! b st) (set-body-pieces! b (cons (or st ((body-too-large b))) (body-pieces b))))
(define (body-count! b n)
  (set-body-size! b (+ (body-size b) n))
  (when (> (body-size b) cell-limit) ((body-too-large b))))

(define (open-table! b attributes)
  (unless (body-rows b)
    (when (body-line-open? b) (runs-char! (body-runs b) #\newline attributes))
    (body-piece! b (runs-result (body-runs b)))
    (body-new-text! b)
    (set-body-rows! b '())
    (set-body-size! b 0)))
(define (close-cell! b attributes)
  (runs-char! (body-runs b) #\newline attributes)
  (set-body-cells! b (cons (or (runs-result (body-runs b)) ((body-too-large b))) (body-cells b)))
  (body-count! b 1)
  (body-new-text! b))
(define (close-row! b attributes)
  (when (> (runs-length (body-runs b)) 0) (close-cell! b attributes))
  (define-values (cells edges) (values (body-cells b) (body-edges b)))
  (when (or (pair? cells) (pair? edges))
    (body-count! b (max 0 (- (length edges) (length cells))))
    (set-body-rows! b (cons (row-text (reverse cells) (reverse edges)) (body-rows b))))
  (set-body-cells! b '()))
(define (close-table! b attributes)
  (when (or (pair? (body-cells b)) (> (runs-length (body-runs b)) 0)) (close-row! b attributes))
  (when (pair? (body-rows b))
    (define-values (cells widths) (rows->cells (reverse (body-rows b))))
    (body-piece! b (cells->table cells widths)))
  (set-body-rows! b #f)
  (body-new-text! b))

;; A character of the text, after as many tabs, in a group with these attributes: into a cell, or after the table that was read.
(define (body-char! b ch tabs style attributes in-table?)
  (when (body-too-large b)
    (cond [in-table? (open-table! b attributes)]
          [(body-rows b) (close-table! b attributes)]))
  (set-body-line-open?! b (not (char=? ch #\newline)))
  (runs-string! (body-runs b) (make-string tabs #\tab) plain-style)
  (runs-char! (body-runs b) ch style))

;; What a word says of the row's edges. color: what \clcbpat's number stands for.
(define (next-edge! b)
  (set-body-below?! b #f)
  (set-body-beside?! b #f)
  (set-body-fill! b #f))
(define (edge! b right)
  (when (body-too-large b)
    (when (>= (length (body-edges b)) column-limit) ((body-too-large b)))
    (set-body-edges! b (cons (edge (max -100000 (min 100000 right)) (body-below? b) (body-beside? b) (body-fill b)) (body-edges b))))
  (next-edge! b))

;; All that was read, or #f when it is past a limit.
(define (body-result b attributes)
  (when (body-rows b) (close-table! b attributes))
  (define last-piece (runs-result (body-runs b)))
  (if (null? (body-pieces b)) last-piece (and last-piece (pieces-result (reverse (cons last-piece (body-pieces b)))))))

;; ---- reading: the document --------------------------------------------------------------------------------------------

(define (read-document s start too-large)
  (define n (string-length s))
  (define b (new-body too-large))
  (define colors '())                          ; the colour table, the last one first
  (define color #f)                            ; the entry that is read: a list of red, green and blue, or #f
  (define fonts (make-hash))
  (define font-name (open-output-string))      ; of the font whose entry is being read
  (define instruction (open-output-string))    ; of the field whose instruction is being read
  (define document-page "CP1252")
  (define lists (new-list-table))
  (define counted (new-counting))
  (define level-text '())                      ; of the level of a list that is read, the last character first
  (define tables (make-hash))                  ; a code page's name -> its table
  (define tabs 0)                              ; cells ended since the last text: a tab each, unless the row ends
  (define high #f)                             ; the first half of a character written as two UTF-16 units
  (define fall 0)                              ; characters still to pass over after a Unicode one

  (define (font-of g) (hash-ref fonts (group-font g) no-font))
  ;; the style a group had last, made once: its characters come one at a time
  (define styled-group #f)
  (define styled-link #f)
  (define styled plain-style)
  (define (text-style g)
    (define link (and (group-link g) (unbox (group-link g))))
    (unless (and (eq? g styled-group) (eq? link styled-link))
      (define coded (if (font-fixed? (font-of g)) (hash-set (group-style g) 'code #t) (group-style g)))
      (set! styled-group g)
      (set! styled-link link)
      (set! styled (if (and link (group-result? g)) (hash-set coded 'link link) coded)))
    styled)

  (define (plain-of g) (without (group-attributes g) reading-keys))
  ;; line?: of a line break, that the paragraph goes on after it
  (define (put-char! g ch [line? #f])
    (case (group-into g)
      [(text)
       (unless (or (group-hidden? g) (and (char-iso-control? ch) (not (memv ch '(#\tab #\newline)))))
         (define style (cond [(not (char=? ch #\newline)) (text-style g)] [too-large (settled! (group-attributes g) lists counted line?)] [else plain-style]))
         (body-char! b ch tabs style (plain-of g) (group-in-table? g))
         (set! tabs 0))]
      [(colors)
       (when (char=? ch #\;)
         (when (< (length colors) 1000) (set! colors (cons (and color (rgb->string color)) colors)))
         (set! color #f))]
      [(fonts)
       (cond [(char=? ch #\;)
              (define name (get-output-string font-name))
              (open-font-name!)
              (when (fixed-family? name) (fix-font! g))]
             [else (write-char ch font-name)])]
      [(instruction) (write-char ch instruction)]
      [(level) (when (< (length level-text) 100) (set! level-text (cons ch level-text)))]
      [else (void)]))
  (define (open-font-name!) (set! font-name (open-output-string)))
  (define (update-font! g f) (when (group-font g) (hash-set! fonts (group-font g) (f (font-of g)))))
  (define (fix-font! g) (update-font! g (lambda (f) (font #t (font-charset f)))))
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
  (define (byte! g byte)
    (cond
      [(> fall 0) (set! fall (sub1 fall)) #t]
      [(not (eq? (group-into g) 'text)) (when (< byte 128) (put-char! g (integer->char byte))) #t]
      [(< byte 128) (put-char! g (integer->char byte)) #t]
      [(and (= byte #xB7) (eqv? (font-charset (font-of g)) 2)) (put-char! g #\u2022) #t]   ; the Symbol font's bullet
      [else
       (define name (or (charset-page (font-charset (font-of g))) document-page))
       (define table (hash-ref! tables name (lambda () (page-table name))))
       (and table (begin (put-char! g (vector-ref table (- byte 128))) #t))]))
  (define (new-line! g [line? #f]) (unless (group-hidden? g) (put-char! g #\newline line?)))

  ;; g after the control word, with its number or #f. starred?: \* stood before it, so what is not known is passed over.
  (define (control g word num starred?)
    (case (group-into g)
      [(nowhere) g]
      [(colors) (color-word! word num) g]
      [(lists) (case word
                 [("leveltext") (set! level-text '()) (struct-copy group g [into 'level])]
                 [("levelnumbers" "listname" "liststylename" "listpicture") (struct-copy group g [into 'nowhere])]
                 [else (list-word! lists word num) g])]
      [(level) (when (string=? word "u") (text-word! g word num)) g]
      [(fonts) (font-word g word num starred?)]
      [else
       (cond [(formatted g word num)]
             [(member word '("brdrcf" "cbpat")) (colored g word (color-at num))]
             [(into-word g word)]
             [(text-word! g word num) g]
             [(or starred? (hash-ref skipped-words word #f)) (struct-copy group g [into 'nowhere])]
             [else g])]))
  (define (color-at num) (and num (< 0 num (length colors)) (list-ref colors (- (length colors) num 1))))
  (define (colored g word color)
    (define a (group-attributes g))
    (define ground (and color (paragraph-ground color)))
    (cond [(string=? word "brdrcf") (borders g (lambda (width _color) (and width (bordered width color))))]
          [else (struct-copy group g [attributes (if ground (hash-set a 'background ground) (hash-remove a 'background))])]))
  (define (color-word! word num)
    (define at (case word [("red") 0] [("green") 1] [("blue") 2] [else #f]))
    (when at (set! color (list-set (or color '(0 0 0)) at (max 0 (min 255 (or num 0)))))))
  (define (font-word g word num starred?)
    (case word
      [("f") (open-font-name!) (let ([in-font (struct-copy group g [font num])]) (update-font! in-font values) in-font)]
      [("fmodern") (fix-font! g) g]
      [("fprq") (when (eqv? num 1) (fix-font! g)) g]
      [("fcharset") (update-font! g (lambda (f) (font (font-fixed? f) num))) g]
      [else (if starred? (struct-copy group g [into 'nowhere]) g)]))
  ;; A word that says what the group's characters are, or #f.
  (define (into-word g word)
    (case word
      [("colortbl") (struct-copy group g [into (if too-large 'colors 'nowhere)])]
      [("listtable" "listoverridetable") (struct-copy group g [into (if too-large 'lists 'nowhere)])]
      [("listtext") (and too-large (struct-copy group g [into 'nowhere]))]
      [("fonttbl") (struct-copy group g [into 'fonts])]
      [("field") (struct-copy group g [link (box #f)] [result? #f])]
      [("fldinst") (set! instruction (open-output-string)) (struct-copy group g [into 'instruction])]
      [("fldrslt") (struct-copy group g [result? #t])]
      [else #f]))
  ;; Whether it is a word that stands for text, or says something of a row or of the document.
  (define (text-word! g word num)
    (case word
      [("par" "sect" "page" "column") (new-line! g) #t]
      [("line") (new-line! g #t) #t]
      [("tab") (put-char! g #\tab) #t]
      [("u") (when num (unicode-unit! g (bitwise-and num #xFFFF))) #t]
      [("cell" "nestcell")
       (cond [(not (and too-large (string=? word "cell"))) (set! tabs (add1 tabs))]
             [else (set! tabs 0)
                   (unless (group-hidden? g)
                     (open-table! b (plain-of g))
                     (close-cell! b (settled! (group-attributes g) lists counted #f)))])
       #t]
      [("row" "nestrow")
       (set! tabs 0)
       (cond [(not (and too-large (string=? word "row"))) (new-line! g)]
             [(body-rows b) (close-row! b (plain-of g))])
       #t]
      [("trowd") (set-body-edges! b '()) (next-edge! b) #t]
      [("clvmgf" "clmgf") #t]
      [("clvmrg") (set-body-below?! b #t) #t]
      [("clmrg") (set-body-beside?! b #t) #t]
      [("clcbpat") (set-body-fill! b (and num (>= num 0) (< num (length colors)) (list-ref colors (- (length colors) num 1)))) #t]
      [("cellx") (edge! b (or num 0)) #t]
      [("ansicpg") (when num (set! document-page (format "CP~a" num))) #t]
      [("mac") (set! document-page "MACINTOSH") #t]
      [("pc") (set! document-page "CP437") #t]
      [("pca") (set! document-page "CP850") #t]
      [else
       (define ch (hash-ref word-characters word #f))
       (when ch (put-char! g ch))
       (and ch #t)]))
  ;; What is left when inner ends inside outer.
  (define (close! inner outer)
    (case (group-into inner)
      [(level) (level-shows! lists (reverse level-text)) (set! level-text '())]
      [(lists) (when (eq? (group-into outer) 'lists) (list-done! lists))]
      [else (void)])
    (when (and (eq? (group-into inner) 'instruction) (not (eq? (group-into outer) 'instruction)) (group-link inner))
      (define m (regexp-match #rx"HYPERLINK +\"([^\"]*)\"" (get-output-string instruction)))
      (set-box! (group-link inner) (and m (allowed-link (cadr m))))))

  ;; at: the index in s. g: what holds there, in the groups `around`, the innermost first, depth of them
  (let loop ([at start] [g document-group] [around '()] [depth 0] [starred? #f])
    (define (finish) (body-result b (plain-of g)))
    (cond
      [(> depth depth-limit) #f]
      [(>= at n) (finish)]
      [else
       (define-values (kind value num after) (next-token s at n))
       (define (on [g g]) (loop after g around depth #f))
       (case kind
         [(char) (character! g value) (on)]
         [(word) (set! fall 0) (on (control g value num starred?))]
         [(open) (set! fall 0) (loop after g (cons g around) (add1 depth) #f)]
         [(close)
          (set! fall 0)
          (when (pair? around) (close! g (car around)))
          (if (or (null? around) (null? (cdr around)))
              (finish)
              (loop after (car around) (cdr around) (sub1 depth) #f))]
         [(byte) (and (byte! g value) (on))]
         [(line) (when (eq? (group-into g) 'text) (new-line! g)) (on)]
         [(star) (loop after g around depth #t)]
         [(blank) (loop after g around depth starred?)]
         [(data) (set! fall 0) (on)]
         [else (on)])])))
