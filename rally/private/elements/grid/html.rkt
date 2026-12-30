#lang racket/base
;; The cells that are copied as an HTML table (rally #540), for word processors and spreadsheets. Loaded for the first copy.
;;
;; It has what the grid shows of the cells: their text, its weight, slant, size, lines and place, fills, borders, merged ranges and the columns'
;; widths. A role of the theme's is written as the color it stands for now. What a cell says nothing of is left out, so that it looks as the rest of the
;; page it is pasted into: the ink on a page is black where a dark window's is white. The exception is text on a fill that is the theme's,
;; which has the theme's ink, or it might not be readable there. The grid's own lines are not written, nor are marks.
(require racket/list (only-in racket/string string-prefix?) (only-in racket/math exact-round) "../../runtime/element-services.rkt" "../../mechanisms/grid-source.rkt"
         "../../drawing/color.rkt" "../../drawing/text-style.rkt" (only-in "../../drawing/font.rkt" font-size font-families) "../../paint-kit/base.rkt"
         "table.rkt" "merges.rkt" "styled.rkt")
(provide cells->html)

(define (cells->html el range)
  (define-values (top left bottom right) (values (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range)))
  (define merges      ; a cell's place -> the merged range that it is in
    (for*/hash ([m (in-list (merges-in el top left bottom right))] [at (in-list (grid-range-cells m))]) (values at m)))
  (define out (open-output-string))
  (write-string "<meta charset=\"utf-8\"><table style=\"border-collapse:collapse\"><colgroup>" out)
  (for ([c (in-range left (add1 right))]) (fprintf out "<col width=\"~a\">" (exact-round (col-w el c))))
  (write-string "</colgroup>" out)
  (for ([r (in-range top (add1 bottom))])
    (write-string "<tr>" out)
    (for ([c (in-range left (add1 right))])
      (define m (hash-ref merges (cons r c) #f))
      (when (or (not m) (and (= r (grid-range-top m)) (= c (grid-range-left m)))) (write-cell el r c m out)))
    (write-string "</tr>" out))
  (write-string "</table>" out)
  (get-output-string out))

(define (write-cell el r c m out)
  (define kind (kind-at el r c))
  (define heads? (and (memq kind '(header row-header)) #t))
  (define tag (if heads? "th" "td"))
  (define st (style-at el r c))
  (fprintf out "<~a" tag)
  (when m
    (define-values (rows columns) (values (add1 (- (grid-range-bottom m) (grid-range-top m))) (add1 (- (grid-range-right m) (grid-range-left m)))))
    (when (> rows 1) (fprintf out " rowspan=\"~a\"" rows))
    (when (> columns 1) (fprintf out " colspan=\"~a\"" columns)))
  (define says (append (place-css (align-at el r c) heads?) (ground-css el kind st) (if st (style-css el r c st) '())))
  (unless (null? says)
    (write-string " style=\"" out)
    (for ([one (in-list says)] [i (in-naturals)])
      (unless (= i 0) (write-char #\; out))
      (write-text one out))
    (write-string "\"" out))
  ;; LibreOffice's spreadsheet goes by the older words for these and by none of CSS (#433)
  (define (value-of property) (for/or ([one (in-list says)]) (and (string-prefix? one property) (substring one (string-length property)))))
  (for ([property (in-list '("text-align:" "background-color:"))] [attribute (in-list '("align" "bgcolor"))])
    (define v (value-of property))
    (when v (fprintf out " ~a=\"~a\"" attribute v)))
  (write-string ">" out)
  (define marks (if st (marks-of (cell-style-text st)) '()))
  (for ([mark (in-list marks)]) (fprintf out "<~a>" mark))
  (write-text (grid-view-text-at el r c) out #:lines? #t)
  (for ([mark (in-list (reverse marks))]) (fprintf out "</~a>" mark))
  (fprintf out "</~a>" tag))
(define (marks-of text)
  (define weight (text-style-weight text))
  (append (if (or (eq? weight 'bold) (and (real? weight) (>= weight 600))) '("b") '())
          (if (memq (text-style-slant text) '(italic oblique)) '("i") '())
          (if (memq (text-style-underline text) '(line wavy dotted)) '("u") '())
          (if (eq? (text-style-strike text) 'line) '("s") '())))

;; Each a list of what it says, "property:value".
(define (place-css align heads?)
  (case align [(end) '("text-align:right")] [(center) '("text-align:center")] [else (if heads? '("text-align:left") '())]))
(define (ground-css el kind st)
  (define fill (and st (cell-style-fill st)))
  (define own (and st (text-style-color (cell-style-text st))))
  (define kind-ground (and (not fill) (memq kind '(header row-header section)) (look-ref (element-look el kind) 'background)))
  (define ground (css-color el (if fill (cell-color el fill) kind-ground)))
  (define ink (cond [own (cell-color el own)] [(and ground (not (and fill (not (symbol? fill))))) (look-ref (element-look el) 'foreground)] [else #f]))
  (append (said "color:" (css-color el ink)) (said "background-color:" ground)))
(define (style-css el r c st)
  (define text (cell-style-text st))
  (define align (align-at el r c))
  (define indent (indent-of st align))
  (define weight (text-style-weight text))
  (define lines (filter values (list (and (memq (text-style-underline text) '(line wavy dotted)) " underline") (and (eq? (text-style-strike text) 'line) " line-through"))))
  (define font (and (or (text-style-size text) (text-style-family text)) (cell-font el r c st)))
  (append
   (cond [(not weight) '()] [(symbol? weight) (list (format "font-weight:~a" (if (eq? weight 'medium) 500 weight)))] [else (list (format "font-weight:~a" weight))])
   (if (text-style-slant text) (list (format "font-style:~a" (text-style-slant text))) '())
   (if (null? lines) '() (list (apply string-append "text-decoration:" lines)))
   (if (text-style-size text) (list (format "font-size:~apt" (decimal (* 3/4 (font-size font))))) '())
   (if (text-style-family text) (list (format "font-family:~a" (family-css (font-families font)))) '())
   (list (format "vertical-align:~a" (case (cell-style-vertical-align st) [(top) "top"] [(bottom) "bottom"] [else "middle"]))
         (if (wraps? st) "white-space:normal" "white-space:nowrap"))
   ;; the second is what Excel goes by, in steps of its own
   (if (> indent 0) (list (format "padding-~a:~apx" (if (eq? align 'end) "right" "left") (decimal (+ pad indent))) (format "mso-char-indent-count:~a" (max 1 (exact-round (/ indent 12))))) '())
   (let ([b (cell-style-border st)])
     (if b
         (for/list ([line (in-list (list (cell-border-top b) (cell-border-right b) (cell-border-bottom b) (cell-border-left b)))] [side (in-list '("top" "right" "bottom" "left"))]
                    #:when line)
           (define double? (eq? (cell-line-kind line) 'double))
           (define width (max (if double? 3 1) (or (cell-line-width line) 1)))
           (define color (and (cell-line-color line) (css-color el (cell-color el (cell-line-color line)))))
           (string-append "border-" side ":" (decimal width) "px " (symbol->string (cell-line-kind line)) (if color (string-append " " color) "")))
         '()))))
(define (said property value) (if value (list (string-append property value)) '()))
(define (decimal x) (number->string (let ([n (/ (round (* 100 (inexact->exact x))) 100)]) (if (integer? n) n (exact->inexact n)))))
(define (family-css families)
  (apply string-append (add-between (for/list ([f (in-list families)]) (if (symbol? f) (symbol->string f) (string-append "'" (regexp-replace* #rx"['\\\\;]" f "") "'"))) ",")))
;; A color as #rrggbb, or #f for what is none: one that is seen through as it is over the grid's ground, for programs read no other.
(define (css-color el v)
  (define (parts v) (and (or (string? v) (rgba? v)) (parse-color v)))
  (define c (parts v))
  (cond
    [(or (not c) (= (rgba-alpha c) 0)) #f]
    [else
     (define under (or (parts (look-ref (element-look el) 'background)) (parse-color "white")))
     (define (mixed get) (exact-round (+ (* (rgba-alpha c) (get c)) (* (- 1 (rgba-alpha c)) (get under)))))
     (color->hex (rgba (mixed rgba-red) (mixed rgba-green) (mixed rgba-blue)))]))

;; HTML runs spaces together and drops those at a line's ends, so all but the first of several are no-break ones.
(define (write-text s out #:lines? [lines? #f])
  (define last-place (sub1 (string-length s)))
  (for/fold ([after-space? #t] [return? #f] #:result (void)) ([ch (in-string s)] [i (in-naturals)])
    (case ch
      [(#\<) (write-string "&lt;" out) (values #f #f)]
      [(#\>) (write-string "&gt;" out) (values #f #f)]
      [(#\&) (write-string "&amp;" out) (values #f #f)]
      [(#\") (write-string "&quot;" out) (values #f #f)]
      [(#\space #\tab) (write-string (if (and lines? (or after-space? (= i last-place))) "&nbsp;" " ") out) (values #t #f)]
      [(#\newline #\return #\u2028 #\u2029)
       ;; without this a spreadsheet makes a row of each line
       (unless (or (not lines?) (and return? (char=? ch #\newline))) (write-string "<br style=\"mso-data-placement:same-cell\">" out))
       (values #t (char=? ch #\return))]
      [else (unless (char-iso-control? ch) (write-char ch out)) (values #f #f)])))
