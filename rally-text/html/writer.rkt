#lang racket/base
;; Styled text written as HTML.
(require racket/string "../text-runs.rkt" "../table-text.rkt" "../lists.rkt" "../number-words.rkt"
         "words.rkt")
(provide styled-text->html)

;; ---- writing --------------------------------------------------------------------------------------------------------

(define (styled-text->html st)
  (define out (open-output-string))
  (write-string "<meta charset=\"utf-8\">" out)
  (write-blocks (styled-text-blocks st) out)
  (get-output-string out))
(define (write-blocks blocks out)
  (define several? (pair? (cdr blocks)))
  (for/fold ([open '()] #:result (end-lists! open 0 out)) ([block (in-list blocks)])
    (define item (and (paragraph-block? block) (paragraph-block-item block)))
    (cond
      [item (write-item block item open out)]
      [else
       (end-lists! open 0 out)
       (if (table-block? block) (write-table block out) (write-paragraph block several? out))
       '()])))
(define (heading-of block)
  (define line (paragraph-block-runs block))
  (and (pair? line) (hash-ref (cdar line) 'heading #f)))
(define (write-paragraph block several? out #:more [more ""])
  (define level (heading-of block))
  (define css (paragraph-css (paragraph-block-attributes block)))
  (define tag (cond [level (format "h~a" level)] [(or several? css) "p"] [else #f]))
  (when tag (fprintf out "<~a~a~a>" tag (if css (format " style=\"~a\"" css) "") more))
  (write-content block out)
  (when tag (fprintf out "</~a>" tag)))
(define (write-content block out)
  (define line (paragraph-block-runs block))
  (if (null? line) (write-string "<br>" out) (write-line-html line out)))

;; A list that is open, and its last item with it. next: the number that an item has here without saying one.
(struct open-list (level marker next))
(define (list-tag l) (if (memq (open-list-marker l) counting-markers) "ol" "ul"))
(define (end-lists! open level out)    ; those further in than level: -> the others
  (cond [(or (null? open) (<= (open-list-level (car open)) level)) open]
        [else (fprintf out "</li></~a>" (list-tag (car open)))
              (end-lists! (cdr open) level out)]))
;; -> the lists that are open after it
(define (write-item block item open out)
  (define-values (level marker number attributes) (values (list-item-level item) (list-item-marker item) (list-item-number item) (paragraph-block-attributes block)))
  (define inside (end-lists! open level out))
  (define (said key name) (let ([v (hash-ref attributes key #f)]) (if v (format " ~a=\"~a\"" name (escaped (if (number? v) (length-value v) v))) "")))
  (define data (string-append (format " data-list-level=\"~a\"" level) (said 'list-format "data-list-format") (said 'indent-start "data-indent-start")))
  (cond
    [(eq? marker 'none)
     (write-paragraph block #t out #:more (string-append " data-list-marker=\"none\"" data))
     inside]
    [else
     (define same (and (pair? inside) (= (open-list-level (car inside)) level) (eq? (open-list-marker (car inside)) marker) (car inside)))
     (define around (if same (cdr inside) (end-lists! inside (sub1 level) out)))
     (define now (open-list level marker (and number (add1 number))))
     (cond [same (write-string "</li>" out)]
           [else (fprintf out "<~a" (list-tag now))
                 (when number (fprintf out " type=\"~a\"" (cdr (assq marker list-types))))
                 (when (and number (not (= number 1))) (fprintf out " start=\"~a\"" number))
                 (write-string ">" out)])
     (write-string "<li" out)
     (when (and same number (not (eqv? number (open-list-next same)))) (fprintf out " value=\"~a\"" number))
     (define css (and (not (heading-of block)) (paragraph-css attributes)))
     (define shown (shown-label item attributes))
     (when (or css shown) (fprintf out " style=\"~a\"" (string-join (filter values (list css shown)) ";")))
     (fprintf out "~a~a>" data (if (eq? (hash-ref attributes 'list-start #f) 'continue) " data-list-start=\"continue\"" ""))
     (if (heading-of block) (write-paragraph block #t out) (write-content block out))
     (cons now around)]))
;; What browsers show for an item with a format of its own, as long as nothing in it could mean something in CSS.
(define (shown-label item attributes)
  (and (hash-ref attributes 'list-format #f)
       (regexp-match? #px"^(?:\\p{L}|\\p{N}|[(),. \u2013\u2022\u25a0-\u25ff-])+$" (list-item-label item))
       (format "list-style-type:'~a '" (list-item-label item))))

(define (paragraph-css attributes)
  (define item? (hash-ref attributes 'list-level #f))      ; its indents are its list's
  (define parts
    (append
     (for*/list ([key+name (in-list '((align . "text-align") (indent-start . "margin-left") (indent-end . "margin-right")
                                      (indent-first . "text-indent") (space-before . "margin-top") (space-after . "margin-bottom")))]
                 #:unless (and item? (memq (car key+name) '(indent-start indent-first)))
                 [value (in-value (hash-ref attributes (car key+name) #f))] #:when value)
       (format "~a:~a" (cdr key+name)
               (case value [(start) "left"] [(end) "right"] [(center justify) value] [else (format "~apx" (length-value value))])))
     (for*/list ([key+name (in-list border-names)] [border (in-value (hash-ref attributes (car key+name) #f))] #:when border)
       (define color (and (pair? border) (or (solid-color (cadr border)) (named-color (cadr border)))))
       (format "~a:~apx solid~a" (cdr key+name) (length-value (if (pair? border) (car border) border)) (if color (string-append " " color) "")))
     (let ([color (let ([v (hash-ref attributes 'background #f)]) (or (solid-color v) (named-color v)))]) (if color (list (string-append "background-color:" color)) '()))
     (if (or (hash-ref attributes 'background #f) (ormap (lambda (key+name) (hash-ref attributes (car key+name) #f)) border-names)) '("padding:4px") '())
     (let ([spacing (hash-ref attributes 'line-spacing #f)]) (if spacing (list (format "line-height:~a%" (length-value (* 100 spacing)))) '()))
     (let ([stops (hash-ref attributes 'tab-stops #f)]) (if stops (list (string-append "tab-stops:" (string-join (map stop-css stops) " "))) '()))))
  (and (pair? parts) (string-join parts ";")))
(define (named-color v) (and (string? v) (regexp-match? #px"^[A-Za-z]{1,30}$" v) v))
;; As Word writes one: "right dotted 72pt".
(define (stop-css stop)
  (string-append (case (cadr stop) [(center) "center "] [(end) "right "] [(decimal) "decimal "] [else ""])
                 (case (caddr stop) [(dots) "dotted "] [(line) "lined "] [else ""])
                 (format "~apx" (length-value (car stop)))))

(define (write-table block out)
  (define align (table-block-align block))
  (define indent (table-block-indent block))
  (fprintf out "<table~a~a style=\"border-collapse:collapse~a\">" (if (from-right? block) " dir=\"rtl\"" "")
           (case align [(center) " align=\"center\""] [(end) (if (from-right? block) " align=\"left\"" " align=\"right\"")] [else ""])
           (if (not (zero? indent)) (format ";margin-~a:~apx" (if (from-right? block) "right" "left") (length-value indent)) ""))
  (when (ormap values (table-block-widths block))
    (write-string "<colgroup>" out)
    (for ([w (in-list (table-block-widths block))]) (if w (fprintf out "<col width=\"~a\">" (length-value w)) (write-string "<col>" out)))
    (write-string "</colgroup>" out))
  (define heading-rows (table-block-heading-rows block))
  (define rtl? (from-right? block))
  (when (> heading-rows 0) (write-string "<thead>" out))
  (for ([row (in-list (table-block-rows block))] [height (in-list (table-block-heights block))] [i (in-naturals)])
    (when (and (= i heading-rows) (> i 0)) (write-string "</thead><tbody>" out))
    (if height
        (fprintf out "<tr style=\"height:~apx~a\">" (length-value (if (pair? height) (cadr height) height)) (if (pair? height) ";mso-height-rule:exactly" ""))
        (write-string "<tr>" out))
    (for ([cell (in-list row)] #:when (cell-block? cell))
      (define fill (cell-block-fill cell))
      (define margins (cell-block-margins cell))
      (write-string "<td" out)
      (when (> (cell-block-row-span cell) 1) (fprintf out " rowspan=\"~a\"" (cell-block-row-span cell)))
      (when (> (cell-block-column-span cell) 1) (fprintf out " colspan=\"~a\"" (cell-block-column-span cell)))
      (fprintf out " style=\"~a;vertical-align:~a~a~a\">"
               (if (cell-block-lines cell) (lines-css (cell-block-lines cell) rtl?) "border:1px solid")
               (case (cell-block-place cell) [(center) "middle"] [(bottom) "bottom"] [else "top"])
               (if margins (format ";padding:~a" (string-join (for/list ([m (in-list (physical margins rtl?))]) (format "~apx" (length-value m))) " ")) "")
               ;; a program's own value, such as a name in its theme, means nothing elsewhere
               (let ([color (or (solid-color fill) (named-color fill))]) (if color (string-append ";background-color:" color) "")))
      (define paragraphs (cell-block-paragraphs cell))
      (unless (and (null? (cdr paragraphs)) (null? (paragraph-block-runs (car paragraphs)))) (write-blocks paragraphs out))
      (write-string "</td>" out))
    (write-string "</tr>" out))
  (when (> heading-rows 0) (write-string (if (< heading-rows (length (table-block-rows block))) "</tbody>" "</thead>") out))
  (write-string "</table>" out))
;; (list top end bottom start) as CSS has them: top, right, bottom, left
(define (physical sides rtl?) (if rtl? (list (car sides) (cadddr sides) (caddr sides) (cadr sides)) sides))
(define (lines-css lines rtl?)
  (string-join
   (for/list ([l (in-list (physical lines rtl?))] [side (in-list '("top" "right" "bottom" "left"))])
     (define color (and (pair? l) (cadr l) (or (solid-color (cadr l)) (named-color (cadr l)))))
     (format "border-~a:~a" side (if (pair? l) (format "~apx ~a~a" (length-value (car l)) (caddr l) (if color (string-append " " color) "")) "none")))
   ";"))

;; HTML runs spaces together and drops those at a line's ends, so of such spaces all but one are no-break ones.
(define (write-line-html line out)
  (define last-one (sub1 (for/sum ([run (in-list line)]) (string-length (car run)))))
  (for/fold ([at 0] [after-space? #t] #:result (void)) ([run (in-list line)])
    (define style (cdr run))
    (define tags (for/list ([key+tag (in-list '((bold . "b") (italic . "i") (underline . "u") (strike . "s") (code . "code")))]
                            #:when (hash-ref style (car key+tag) #f))
                   (cdr key+tag)))
    (define link (hash-ref style 'link #f))
    (when link
      (write-string "<a href=\"" out)
      (for ([ch (in-string link)]) (write-escaped ch out))
      (write-string "\">" out))
    (for ([tag (in-list tags)]) (fprintf out "<~a>" tag))
    (define space?
      (for/fold ([after-space? after-space?]) ([ch (in-string (car run))] [i (in-naturals at)])
        (cond [(char=? ch #\space) (write-string (if (or after-space? (= i last-one)) "&nbsp;" " ") out) #t]
              [(char=? ch #\tab) (write-string "<span style=\"white-space:pre\">\t</span>" out) #f]
              [else (write-escaped ch out) #f])))
    (for ([tag (in-list (reverse tags))]) (fprintf out "</~a>" tag))
    (when link (write-string "</a>" out))
    (values (+ at (string-length (car run))) space?)))
(define (escaped v)
  (define out (open-output-string))
  (for ([ch (in-string (format "~a" v))]) (write-escaped ch out))
  (get-output-string out))
(define (write-escaped ch out)
  (case ch
    [(#\<) (write-string "&lt;" out)]
    [(#\>) (write-string "&gt;" out)]
    [(#\&) (write-string "&amp;" out)]
    [(#\") (write-string "&quot;" out)]
    [else (unless (control? ch) (write-char ch out))]))
(define (control? ch) (and (char-iso-control? ch) (not (memv ch '(#\tab #\newline)))))
