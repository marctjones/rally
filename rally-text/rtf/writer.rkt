#lang racket/base
;; Styled text written as RTF.
(require racket/list racket/string "../text-runs.rkt" "../table-text.rkt" "../lists.rkt"
         "units.rkt")
(provide styled-text->rtf)

;; ---- writing --------------------------------------------------------------------------------------------------------

(define heading-sizes #(40 32 28 26 24 24))   ; in half points, by level

(define (styled-text->rtf st)
  (define out (open-output-string))
  (define blocks (styled-text-blocks st))
  (define cells (for*/list ([block (in-list blocks)] #:when (table-block? block) [row (in-list (table-block-rows block))] [cell (in-list row)] #:when (cell-block? cell)) cell))
  (define paragraphs (append-map (lambda (block) (if (table-block? block) (table-paragraphs block) (list block))) blocks))
  (define fills     ; a colour -> its number in the colour table
    (for/fold ([fills (hash)]) ([color (in-list (append (map cell-block-fill cells) (append-map line-colors cells) (append-map paragraph-colors paragraphs)))])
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
  ;; a heading is one by its style, for Word and LibreOffice, and not by the level in an outline that its paragraph has (#433)
  (define levels (sort (remove-duplicates (filter values (map heading-of paragraphs))) <))
  (unless (null? levels)
    (write-string "{\\stylesheet{\\s0 Normal;}" out)
    (for ([level (in-list levels)])
      (fprintf out "{\\s~a\\outlinelevel~a\\b\\fs~a\\sbasedon0\\snext0 heading ~a;}" level (sub1 level) (vector-ref heading-sizes (sub1 level)) level))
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
(define (line-colors cell) (for/list ([l (in-list (or (cell-block-lines cell) '()))] #:when (pair? l)) (cadr l)))
(define (table-paragraphs t)
  (for*/list ([row (in-list (table-block-rows t))] [cell (in-list row)] #:when (cell-block? cell) [p (in-list (cell-block-paragraphs cell))]) p))
(define border-words '((border-top . "\\brdrt") (border-end . "\\brdrr") (border-bottom . "\\brdrb") (border-start . "\\brdrl")))
(define (paragraph-colors block)
  (define attributes (paragraph-block-attributes block))
  (cons (hash-ref attributes 'background #f)
        (for*/list ([key (in-list (map car border-words))] [border (in-value (hash-ref attributes key #f))] #:when (pair? border)) (cadr border))))
(define (in-twips x) (inexact->exact (round (* twips x))))

;; A list as RTF has one: its number, and what is said of each level that an item of it is on, level -> (list marker format first-number).
(struct rtf-list (id levels))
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

(define (heading-of block)
  (define line (paragraph-block-runs block))
  (and (pair? line) (hash-ref (cdar line) 'heading #f)))
;; words: control words for the paragraph beside its own. fills: a colour's number. place: of an item, its list and level
(define (write-paragraph block words fills place out)
  (define-values (line attributes) (values (paragraph-block-runs block) (paragraph-block-attributes block)))
  (define level (heading-of block))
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
      (fprintf out "\\s~a\\outlinelevel~a{\\b\\fs~a " level (sub1 level) (vector-ref heading-sizes (sub1 level)))
      (write-string "{" out))
  (for ([run (in-list line)]) (write-run (car run) (cdr run) out))
  (write-string "}" out))

(define (write-table block fills put-paragraph out)
  (define widths (let ([even (/ 600 (length (table-block-widths block)))]) (for/list ([w (in-list (table-block-widths block))]) (max 1 (in-twips (or w even))))))
  ;; the margins of the first cell that says any are said of the rows, and those of a cell with others beside it
  (define margins (for*/or ([row (in-list (table-block-rows block))] [cell (in-list row)]) (and (cell-block? cell) (cell-block-margins cell))))
  (define start (in-twips (length-value (table-block-indent block))))
  (for ([row (in-list (table-block-rows block))] [height (in-list (table-block-heights block))] [i (in-naturals)])
    (write-string "\\trowd" out)
    (case (table-block-align block) [(center) (write-string "\\trqc" out)] [(end) (write-string "\\trqr" out)] [else (void)])
    (when height (fprintf out "\\trrh~a" (if (pair? height) (- (in-twips (length-value (cadr height)))) (in-twips (length-value height)))))
    (unless (= start 0) (fprintf out "\\trleft~a" start))
    (when (< i (table-block-heading-rows block)) (write-string "\\trhdr" out))
    (cond [margins
           (fprintf out "\\trgaph~a" (quotient (+ (in-twips (cadr margins)) (in-twips (cadddr margins))) 2))
           (for ([m (in-list margins)] [side (in-string "trbl")]) (fprintf out "\\trpadd~a~a\\trpaddf~a3" side (in-twips (length-value m)) side))]
          [else (write-string "\\trgaph100" out)])
    (when (from-right? block) (write-string "\\rtlrow" out))
    (for/fold ([left start] #:result (void)) ([cell (in-list row)] [width (in-list widths)] [c (in-naturals)])
      ;; the cell on its right is covered in this row: a merged cell starts here, or goes on from above
      (define-values (below? right?) (if (covered-block? cell) (values (covered-block-below? cell) (covered-block-right? cell)) (values #f #f)))
      (define wide? (and (not right?) (< (add1 c) (length row)) (let ([next (list-ref row (add1 c))]) (and (covered-block? next) (covered-block-right? next)))))
      (cond [below? (write-string "\\clvmrg" out)]
            [(and (cell-block? cell) (> (cell-block-row-span cell) 1)) (write-string "\\clvmgf" out)])
      (cond [right? (write-string "\\clmrg" out)] [wide? (write-string "\\clmgf" out)])
      (define lines (if (covered-block? cell) (covered-block-lines cell) (cell-block-lines cell)))
      (if lines
          (for ([l (in-list lines)] [side (in-string "trbl")] #:when l)
            (define color (and (pair? l) (hash-ref fills (solid-color (cadr l)) #f)))
            ;; of a double line the width is that of each of the two
            (fprintf out "\\clbrdr~a~a" side
                     (if (pair? l) (format "~a\\brdrw~a~a" (case (caddr l) [(double) "\\brdrdb"] [(dashed) "\\brdrdash"] [(dotted) "\\brdrdot"] [else "\\brdrs"])
                                           (min 255 (max 1 (in-twips (if (eq? (caddr l) 'double) (/ (car l) 3) (car l))))) (if color (format "\\brdrcf~a" color) "")) "\\brdrnone")))
          (for ([side (in-string "tlbr")]) (fprintf out "\\clbrdr~a\\brdrs\\brdrw10" side)))
      (define fill (and (cell-block? cell) (solid-color (cell-block-fill cell))))
      (when fill (fprintf out "\\clcbpat~a" (hash-ref fills fill)))
      (when (cell-block? cell)
        (case (cell-block-place cell) [(center) (write-string "\\clvertalc" out)] [(bottom) (write-string "\\clvertalb" out)] [else (void)])
        (define own (cell-block-margins cell))
        ;; the letters of the top and the left have changed places, as in Word (body.rkt)
        (when (and own (not (equal? own margins)))
          (for ([m (in-list own)] [side (in-string "lrbt")]) (fprintf out "\\clpad~a~a\\clpadf~a3" side (in-twips (length-value m)) side))))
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
