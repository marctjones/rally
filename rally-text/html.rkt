#lang racket/base
;; Styled text to HTML and back (rally #380), as programs put it on the clipboard. HTML has no other use here: this is no
;; browser's parser. It reads the text and the few styles of styled-text.rkt, from elements and from the inline CSS that
;; word processors and browsers write.
;;
;;   (styled-text->html st)    a fragment: one line is inline text, several are a paragraph each
;;   (html->styled-text html #:rich? [#f])  a styled-text, or #f past the limits of text-runs.rkt
;;
;; What it makes of the rest: a paragraph, a list item and a table's row are a line each, an item starts with a bullet or
;; its number, and the cells of a row are apart by tabs. Pictures, scripts, style sheets, frames and what the page hides
;; are left out, and nothing is loaded.
;;
;; With rich? it reads tables as tables, with merged cells, the widths of columns and what fills a cell, and the attributes of
;; paragraphs, as rich-text.rkt has them (#363). A table in a cell is lines still, and so is everything when a table is larger
;; than table-text.rkt lets one be. A row's cells end where the next one starts, whatever is closed; text in a table and in no cell
;; goes before the table. Left is taken for the start of a line and right for its end, also where the text is read from the
;; right. A list's item is a paragraph with a level, a marker and, where the list doesn't count to it by itself, a number (lists.rkt, #435); what
;; follows in the same item is a paragraph with no marker. Word writes items as paragraphs that say "mso-list", with the number as text.
;; HTML has no word for a tab stop: Word's "tab-stops" is written and read. What it has none for at all is in data- attributes.
;;
;; The text is looked at one character at a time, from an index: a regexp matched from the middle of a string costs as much
;; as the rest of the string is long, which a page of a million tags would make felt.
(require racket/list racket/string "styled-text.rkt" "text-runs.rkt" "table-text.rkt" "breaks.rkt" "lists.rkt" "number-words.rkt")
(provide styled-text->html html->styled-text read-html)      ; read-html: for exchange.rkt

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
(define list-types '((decimal . "1") (lower-letter . "a") (upper-letter . "A") (lower-roman . "i") (upper-roman . "I")))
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
(define border-names '((border-top . "border-top") (border-end . "border-right") (border-bottom . "border-bottom") (border-start . "border-left")))
(define (named-color v) (and (string? v) (regexp-match? #px"^[A-Za-z]{1,30}$" v) v))
;; As Word writes one: "right dotted 72pt".
(define (stop-css stop)
  (string-append (case (cadr stop) [(center) "center "] [(end) "right "] [(decimal) "decimal "] [else ""])
                 (case (caddr stop) [(dots) "dotted "] [(line) "lined "] [else ""])
                 (format "~apx" (length-value (car stop)))))

(define (write-table block out)
  (fprintf out "<table~a style=\"border-collapse:collapse\">" (if (from-right? block) " dir=\"rtl\"" ""))
  (when (ormap values (table-block-widths block))
    (write-string "<colgroup>" out)
    (for ([w (in-list (table-block-widths block))]) (if w (fprintf out "<col width=\"~a\">" (length-value w)) (write-string "<col>" out)))
    (write-string "</colgroup>" out))
  (for ([row (in-list (table-block-rows block))])
    (write-string "<tr>" out)
    (for ([cell (in-list row)] #:when (cell-block? cell))
      (define fill (cell-block-fill cell))
      (write-string "<td" out)
      (when (> (cell-block-row-span cell) 1) (fprintf out " rowspan=\"~a\"" (cell-block-row-span cell)))
      (when (> (cell-block-column-span cell) 1) (fprintf out " colspan=\"~a\"" (cell-block-column-span cell)))
      (fprintf out " style=\"border:1px solid;vertical-align:top~a\">"
               ;; a program's own value, such as a name in its theme, means nothing elsewhere
               (let ([color (or (solid-color fill) (named-color fill))]) (if color (string-append ";background-color:" color) "")))
      (define paragraphs (cell-block-paragraphs cell))
      (unless (and (null? (cdr paragraphs)) (null? (paragraph-block-runs (car paragraphs)))) (write-blocks paragraphs out))
      (write-string "</td>" out))
    (write-string "</tr>" out))
  (write-string "</table>" out))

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

;; ---- lines ----------------------------------------------------------------------------------------------------------
;; A page is laid out as text while it is read: what stands between two words is known only when the second one comes.

;; breaks: line breaks before the next text, the attributes of the paragraph that each ends, the newest first. line?: the line has text. gap: the style of each space since the last text, the
;; newest first. kept: those that count at a line's end too, up to the last no-break space, as the same list or a tail of it.
;; soft?: the last is one that others run into.
;; prefix: what the next text's line starts with, a list item's bullet, or #f.
;; cell: how many cells the row has so far; row-breaks, row-length: breaks, and the length of the text, where it began.
;; cell-start: the length of the text where the cell began, after its tab, or #f.
;; now: the attributes of a paragraph at the place that is read, or none. attributes: those of the line that is open.
(struct page (runs [breaks #:mutable] [line? #:mutable] [gap #:mutable] [kept #:mutable] [soft? #:mutable]
                   [prefix #:mutable] [cell #:mutable] [row-breaks #:mutable] [row-length #:mutable] [cell-start #:mutable]
                   [now #:mutable] [attributes #:mutable]))
(define (make-page) (page (make-runs) '() #f '() '() #f #f 0 '() 0 #f plain-style plain-style))

(define (no-gap! p)
  (set-page-gap! p '())
  (set-page-kept! p '())
  (set-page-soft?! p #f))
(define (hard-space! p style)
  (unless (page-line? p) (set-page-attributes! p (page-now p)))
  (set-page-gap! p (cons style (page-gap p)))
  (set-page-kept! p (page-gap p))
  (set-page-soft?! p #f))
(define (soft-space! p style)
  (unless (or (page-soft? p) (and (not (page-line? p)) (null? (page-gap p))))
    (set-page-gap! p (cons style (page-gap p)))
    (set-page-soft?! p #t)))
(define (put-spaces! p styles) (for ([style (in-list (reverse styles))]) (runs-char! (page-runs p) #\space style)))
(define (end-line! p)
  (define attributes (if (or (page-line? p) (pair? (page-kept p))) (page-attributes p) (page-now p)))
  (when (page-line? p) (put-spaces! p (page-kept p)))
  (no-gap! p)
  (set-page-line?! p #f)
  (set-page-breaks! p (cons (settled attributes) (page-breaks p))))
(define (put-breaks! p breaks) (for ([attributes (in-list (reverse breaks))]) (runs-char! (page-runs p) #\newline attributes)))
;; Where a block starts or ends: a new line, if there is anything on this one. A no-break space alone makes an empty line, as
;; word processors write one. What starts or ends right after a cell's tab stays on the row's line, but for the row itself.
(define (block-edge! p name)
  (define in-cell? (and (eqv? (page-cell-start p) (runs-length (page-runs p))) (not (member name '("tr" "table")))))
  (if (and (not in-cell?) (or (page-line? p) (pair? (page-kept p)))) (end-line! p) (no-gap! p)))
(define (put-char! p ch style)
  (define r (page-runs p))
  (unless (page-line? p)
    (put-breaks! p (page-breaks p))
    (set-page-breaks! p '())
    (set-page-attributes! p (page-now p))
    (when (page-prefix p)
      (runs-string! r (page-prefix p) plain-style)
      (set-page-prefix! p #f))
    (set-page-line?! p #t))
  (put-spaces! p (page-gap p))
  (no-gap! p)
  (set-page-soft?! p #f)
  (runs-char! r ch style))
(define (start-row! p)
  (block-edge! p "tr")
  (set-page-cell-start! p #f)
  (set-page-cell! p 0)
  (set-page-row-breaks! p (page-breaks p))
  (set-page-row-length! p (runs-length (page-runs p))))
;; A cell's own paragraphs end with a line break that the tab after the cell takes the place of.
(define (start-cell! p)
  (when (> (page-cell p) 0)
    (no-gap! p)
    (set-page-prefix! p #f)
    (unless (page-line? p)
      (set-page-breaks! p (if (= (runs-length (page-runs p)) (page-row-length p)) (page-row-breaks p) '())))
    (put-char! p #\tab plain-style)
    (set-page-cell-start! p (runs-length (page-runs p))))
  (set-page-cell! p (add1 (page-cell p))))
;; The last line needs no line break after it, but for an item, which is one by its break.
(define (page-result p)
  (define r (page-runs p))
  (when (page-line? p) (end-line! p))
  (when (pair? (page-breaks p)) (put-breaks! p (if (hash-has-key? (car (page-breaks p)) 'list-level) (page-breaks p) (cdr (page-breaks p)))))
  (runs-result r))
;; All of the page with a break after its last line. least: how many lines it has at least, 0 or 1.
(define (page-paragraphs p least)
  (when (page-line? p) (end-line! p))
  (when (and (= least 1) (null? (page-breaks p)) (= (runs-length (page-runs p)) 0)) (end-line! p))
  (put-breaks! p (page-breaks p))
  (runs-result (page-runs p)))

;; ---- items ----------------------------------------------------------------------------------------------------------

;; An item of a list as it is read, under 'item in the attributes of the paragraphs that are in it. The first of these is the item, and
;; the others go on with it. said: the item's attributes, but where label, a port, has what another program shows before it. indent:
;; where its text starts, #f for where its level has it, or for one with a label where its paragraph's CSS does. seen: level -> (cons marker number) of the last item with a label.
(struct item (level said label indent seen [used? #:mutable]))
(define (settled attributes)
  (define i (hash-ref attributes 'item #f))
  (cond
    [(not i) attributes]
    [else
     (define-values (level indent) (values (item-level i) (item-indent i)))
     (define plain (for/fold ([a attributes]) ([key (in-list (if (item-label i) '(item indent-first) '(item indent-first indent-start)))]) (hash-remove a key)))
     (define said
       (cond [(item-used? i) (hasheq 'list-marker 'none)]
             [(item-label i) => (lambda (label) (labelled (string-trim (get-output-string label) #px"[\\s\u00a0]+") level (item-seen i)))]
             [else (item-said i)]))
     (set-item-used?! i #t)
     (for/fold ([a (hash-set plain 'list-level level)]) ([(key value) (in-hash (if indent (hash-set said 'indent-start indent) said))])
       (if (paragraph-attribute? key value) (hash-set a key value) a))]))
(define (labelled label level seen)
  (define-values (marker number format) (label->marker label level (hash-ref seen level #f)))
  (for ([l (in-list (hash-keys seen))] #:when (> l level)) (hash-remove! seen l))
  (hash-set! seen level (cons marker number))
  (if number (hasheq 'list-marker marker 'list-start number 'list-format format) (hasheq)))

;; ---- elements -------------------------------------------------------------------------------------------------------

;; What holds inside an element. numbering: the list it is in, or #f. attributes: of a paragraph there. fill: of a cell there, or #f.
;; width: what the element itself says of its width, or #f. marker: how an item there is marked. label: where its characters go when they are
;; an item's number, or #f. seen: see item; #f where items are lines with their number as text.
(struct context (style pre? hidden? numbering attributes fill width marker label seen))
(struct numbering (ordered? [next #:mutable] depth))
;; An open element, and the context around it.
;; part: 'table or 'cell for those of a table that is read as one, else #f.
(struct opened (name outside part))

(define block-names
  (for/hash ([name (in-list '("p" "div" "h1" "h2" "h3" "h4" "h5" "h6" "ul" "ol" "li" "dl" "dt" "dd" "blockquote" "pre" "table" "caption" "tr"
                              "section" "article" "header" "footer" "nav" "aside" "main" "address" "figure" "figcaption" "form"
                              "fieldset" "center" "details" "summary"))])
    (values name #t)))
(define (block? name) (hash-ref block-names name #f))
(define empty-names '("br" "hr" "img" "input" "meta" "link" "wbr" "col" "base" "area" "embed" "source" "track" "param"))
;; Elements whose content is not the page's text.
(define skipped-names '("script" "style" "title" "template" "iframe" "object" "noscript" "svg" "math" "textarea" "select" "audio" "video"))

;; The elements that a start tag ends when they are open, and those that keep it from looking further out.
(define (ended-by name)
  (cond [(equal? name "li") (values '("li") '("ul" "ol"))]
        [(equal? name "tr") (values '("tr") '("table"))]
        [(member name '("td" "th")) (values '("td" "th") '("tr" "table"))]
        [(member name '("dt" "dd")) (values '("dt" "dd") '("dl"))]
        [(block? name) (values '("p") #f)]
        [else (values '() '())]))

(define (style-for name attributes style)
  (define (on key [value #t]) (hash-set style key value))
  (case name
    [("b" "strong") (on 'bold)]
    [("i" "em") (on 'italic)]
    [("u" "ins") (on 'underline)]
    [("s" "strike" "del") (on 'strike)]
    [("code" "tt" "kbd" "samp" "pre") (on 'code)]
    [("a") (let ([link (allowed-link (hash-ref attributes 'href ""))]) (if link (on 'link link) style))]
    [("h1" "h2" "h3" "h4" "h5" "h6") (on 'heading (- (char->integer (string-ref name 1)) 48))]
    [else style]))

;; An element's context: its name's style, then what its own CSS says. outer: the context around it.
(define (context-inside name attributes outer)
  (define named
    (context (style-for name attributes (context-style outer)) (or (equal? name "pre") (context-pre? outer)) (context-hidden? outer)
             (if (member name '("ul" "ol"))
                 (numbering (equal? name "ol") (or (small-number (hash-ref attributes 'start "1")) 1)
                            (let ([around (context-numbering outer)]) (if around (add1 (numbering-depth around)) 0)))
                 (context-numbering outer))
             (attributes-for name attributes (context-attributes outer))
             (if (equal? name "table") #f (or (css-color (string-downcase (hash-ref attributes 'bgcolor ""))) (context-fill outer)))
             (css-length (hash-ref attributes 'width ""))
             (cond [(equal? name "ul") 'bullet]
                   [(equal? name "ol") (let ([type (rassoc-type (hash-ref attributes 'type ""))]) (or type 'decimal))]
                   [else (context-marker outer)])
             (context-label outer) (context-seen outer)))
  (define css (hash-ref attributes 'style ""))
  (if (or (string=? css "") (> (string-length css) css-limit))
      named
      (for/fold ([c named]) ([declaration (in-list (string-split (string-downcase css) ";"))])
        (define parts (string-split declaration ":" #:trim? #f))
        (if (= (length parts) 2) (declared c (string-trim (car parts)) (string-trim (cadr parts)) name outer) c))))
(define css-limit 10000)

(define (rassoc-type type) (for/first ([marker+type (in-list list-types)] #:when (equal? (cdr marker+type) type)) (car marker+type)))
(define css-markers
  (hash "decimal" 'decimal "lower-alpha" 'lower-letter "lower-latin" 'lower-letter "upper-alpha" 'upper-letter "upper-latin" 'upper-letter
        "lower-roman" 'lower-roman "upper-roman" 'upper-roman "disc" 'bullet "circle" 'bullet "square" 'bullet "none" 'none))
;; What an item in the context c says of itself. It takes the next number of its list.
(define (item-of attributes c)
  (define list-of (context-numbering c))
  (define number (or (small-number (hash-ref attributes 'value "")) (if list-of (numbering-next list-of) 1)))
  (when list-of (set-numbering-next! list-of (add1 number)))
  (define marker (context-marker c))
  (define said (if (eq? marker 'bullet) (hasheq) (hasheq 'list-marker marker)))
  (define shown (let ([format (hash-ref attributes 'list-format #f)]) (if format (hash-set said 'list-format format) said)))
  (item (level-of attributes (if list-of (add1 (numbering-depth list-of)) 1))
        (cond [(not (memq marker counting-markers)) shown]
              [(equal? (hash-ref attributes 'list-start "") "continue") (hash-set shown 'list-start 'continue)]
              [else (hash-set shown 'list-start number)])
        #f (css-length (hash-ref attributes 'indent-start "")) (context-seen c) #f))
(define (level-of attributes [otherwise #f])
  (define level (small-number (hash-ref attributes 'list-level "")))
  (if (and level (<= 1 level 100)) level otherwise))

;; What a paragraph in the element says without its CSS: only the alignment, the item it is in and what is drawn around it are taken from
;; around it.
(define (attributes-for name attributes around)
  (cond
    [(equal? name "table") plain-style]
    [(or (block? name) (member name '("td" "th")))
     (define kept (for/hasheq ([(key value) (in-hash around)] #:when (or (eq? key 'align) (and (block? name) (memq key inherited)))) (values key value)))
     (define aligned (cond [(equal? name "center") (hash-set kept 'align 'center)] [else (with-align kept (hash-ref attributes 'align ""))]))
     (define level (level-of attributes))
     (cond [(not level) aligned]
           [else
            (define more (if (equal? (hash-ref attributes 'list-marker "") "none") (hash-set aligned 'list-marker 'none) aligned))
            (define indent (css-length (hash-ref attributes 'indent-start "")))
            (hash-set (hash-remove (if (and indent (>= indent 0)) (hash-set more 'indent-start indent) more) 'item) 'list-level level)])]
    [else around]))
(define inherited '(item border-top border-end border-bottom border-start background))
(define (with-align attributes value)
  (case (string-downcase value)
    [("left" "start") (hash-remove attributes 'align)]
    [("right" "end" "-webkit-right") (hash-set attributes 'align 'end)]
    [("center" "-webkit-center") (hash-set attributes 'align 'center)]
    [("justify") (hash-set attributes 'align 'justify)]
    [else attributes]))
(define (with-length attributes key value [negative? #f])
  (define n (css-length value))
  (cond [(not n) attributes]
        [(and (not (zero? n)) (or negative? (> n 0))) (hash-set attributes key n)]
        [else (hash-remove attributes key)]))
;; A length in logical pixels, 96 to the inch, or #f. A percentage is none.
(define (css-length s)
  (define m (regexp-match #px"^\\s*(-?)([0-9]{1,6})?(?:[.]([0-9]{1,6})[0-9]*)?(px|pt|pc|in|cm|mm|em|rem)?\\s*$" s))
  (and m (or (caddr m) (cadddr m))
       (let* ([digits (cadddr m)]
              [size (+ (if (caddr m) (string->number (caddr m) 10) 0) (if digits (/ (string->number digits 10) (expt 10 (string-length digits))) 0))]
              [unit (case (list-ref m 4) [("pt") 4/3] [("pc" "em" "rem") 16] [("in") 96] [("cm") 4800/127] [("mm") 480/127] [else 1])])
         (length-value (* size unit (if (string=? (cadr m) "-") -1 1))))))
;; A colour as "#rrggbb", or #f: also for one that is seen through.
(define (css-color s)
  (cond
    [(regexp-match? #px"^#[0-9a-f]{6}$" s) s]
    [(regexp-match #px"^#([0-9a-f])([0-9a-f])([0-9a-f])$" s) => (lambda (m) (apply string-append "#" (for/list ([d (in-list (cdr m))]) (string-append d d))))]
    [(regexp-match #px"^rgb\\(\\s*([0-9]{1,3})[\\s,]+([0-9]{1,3})[\\s,]+([0-9]{1,3})\\s*\\)$" s)
     => (lambda (m) (rgb->string (map (lambda (d) (string->number d 10)) (cdr m))))]
    [else (hash-ref color-names s #f)]))
(define color-names
  (hash "black" "#000000" "silver" "#c0c0c0" "gray" "#808080" "white" "#ffffff" "maroon" "#800000" "red" "#ff0000" "purple" "#800080"
        "fuchsia" "#ff00ff" "green" "#008000" "lime" "#00ff00" "olive" "#808000" "yellow" "#ffff00" "navy" "#000080" "blue" "#0000ff"
        "teal" "#008080" "aqua" "#00ffff"))
;; Digits only: string->number would also read "#e1e999999999", and make that number.
(define (small-number s) (and (regexp-match? #px"^[0-9]{1,6}$" s) (string->number s 10)))
(define (declared c property value name outer)
  (define style (context-style c))
  (define (with key on?) (struct-copy context c [style (if on? (hash-set style key #t) (hash-remove style key))]))
  (define (has? word) (string-contains? value word))
  (case property
    [("font-weight") (with 'bold (let ([n (small-number value)]) (if n (>= n 600) (has? "bold"))))]
    [("font-style") (with 'italic (or (has? "italic") (has? "oblique")))]
    [("text-decoration" "text-decoration-line")
     (cond
       ;; it takes away what the element itself had, never what the text around it has
       [(has? "none")
        (define around (context-style outer))
        (struct-copy context c [style (for/fold ([s style]) ([key (in-list '(underline strike))])
                                        (if (hash-ref around key #f) s (hash-remove s key)))])]
       [else
        (define struck (if (has? "line-through") (hash-set style 'strike #t) style))
        ;; a link is underlined as links are
        (struct-copy context c [style (if (and (has? "underline") (not (equal? name "a"))) (hash-set struck 'underline #t) struck)])])]
    [("font-family") (if (fixed-family? value) (with 'code #t) c)]
    [("white-space") (struct-copy context c [pre? (and (member value '("pre" "pre-wrap" "break-spaces")) #t)])]
    [("display") (if (has? "none") (struct-copy context c [hidden? #t]) c)]
    [("visibility") (if (has? "hidden") (struct-copy context c [hidden? #t]) c)]
    [("text-align") (struct-copy context c [attributes (if (paragraph? name) (with-align (context-attributes c) value) (context-attributes c))])]
    [("margin")
     (define sides (string-split value))
     (define (side . places) (for/or ([i (in-list places)]) (and (< i (length sides)) (list-ref sides i))))
     (if (and (paragraph? name) (<= 1 (length sides) 4))
         (for/fold ([c c]) ([property (in-list '("margin-top" "margin-right" "margin-bottom" "margin-left"))]
                            [value (in-list (list (side 0) (side 1 0) (side 2 0) (side 3 1 0)))])
           (declared c property value name outer))
         c)]
    [("margin-left" "margin-right" "margin-top" "margin-bottom" "text-indent")
     (define key (case property
                   [("margin-left") 'indent-start] [("margin-right") 'indent-end] [("margin-top") 'space-before] [("margin-bottom") 'space-after]
                   [else 'indent-first]))
     (if (paragraph? name)
         (struct-copy context c [attributes (with-length (context-attributes c) key value (eq? key 'indent-first))])
         c)]
    [("background" "background-color")
     (define color (for/or ([word (in-list (if (string-prefix? value "rgb(") (list value) (string-split value)))]) (css-color word)))
     (define ground (and color (block-name? name) (paragraph-ground color)))
     (cond [(not color) c]
           [ground (struct-copy context c [fill color] [attributes (hash-set (context-attributes c) 'background ground)])]
           [else (struct-copy context c [fill color])])]
    [("border" "border-top" "border-right" "border-bottom" "border-left")
     (define border (css-border value))
     (define keys (for/list ([key+name (in-list border-names)] #:when (member property (list "border" (cdr key+name)))) (car key+name)))
     (if (and border (block-name? name))
         (struct-copy context c [attributes (for/fold ([a (context-attributes c)]) ([key (in-list keys)]) (hash-set a key border))])
         c)]
    [("line-height")
     (define spacing (css-spacing value))
     (if (paragraph? name)
         (struct-copy context c [attributes (if spacing (hash-set (context-attributes c) 'line-spacing spacing) (hash-remove (context-attributes c) 'line-spacing))])
         c)]
    [("tab-stops")
     (define stops (css-stops value))
     (if (and (paragraph? name) (pair? stops)) (struct-copy context c [attributes (hash-set (context-attributes c) 'tab-stops stops)]) c)]
    [("list-style-type" "list-style")
     (define marker (for/or ([word (in-list (string-split value))]) (hash-ref css-markers word #f)))
     (if marker (struct-copy context c [marker marker]) c)]
    [("mso-list")
     (define level (regexp-match #px"\\blevel([1-9])\\b" value))
     (define around (hash-ref (context-attributes c) 'item #f))
     (cond [(not (context-seen c)) c]
           [(and level (paragraph? name))
            (define i (item (string->number (cadr level)) (hasheq) (open-output-string) #f (context-seen c) #f))
            (struct-copy context c [attributes (hash-set (context-attributes c) 'item i)])]
           [(and (has? "ignore") around (item-label around)) (struct-copy context c [label (item-label around)])]
           [else c])]
    [("width") (struct-copy context c [width (css-length value)])]
    [("mso-hide") (if (has? "all") (struct-copy context c [hidden? #t]) c)]
    [else c]))
;; What the paragraphs of an element of this name are in.
(define (block-name? name) (and (block? name) (not (member name '("table" "tr" "caption")))))
;; "1.0pt solid windowtext" as a border, or #f for none. A line of another kind is one all the same.
(define (css-border value)
  (define words (string-split value))
  (define width (or (for/or ([word (in-list words)]) (case word [("thin") 1] [("medium") 3] [("thick") 5] [else (css-length word)])) 3))
  (define color (for/or ([word (in-list words)]) (css-color word)))
  (and (ormap (lambda (word) (member word '("solid" "double" "dashed" "dotted" "groove" "ridge" "inset" "outset"))) words)
       (> width 0)
       ;; black is what most programs write for the colour of the text, which on a dark window is another
       (if (and color (not (string=? color "#000000"))) (list width color) width)))
;; A line's height as many times what its letters need, or #f. That is about 1.2 times a font's size, which a plain number is of; the per
;; cent that word processors write are of the need.
(define (css-spacing value)
  (define m (regexp-match #px"^([0-9]{1,4}(?:[.][0-9]{1,6})?)(%?)$" value))
  (define spacing (and m (length-value (/ (string->number (cadr m) 10 'read 'decimal-as-exact) (if (string=? (caddr m) "%") 100 6/5)))))
  (and spacing (> spacing 1) (<= spacing 10) spacing))
;; "center 72pt right dotted 200pt": what is said of a stop stands before its place.
(define (css-stops value)
  (define-values (stops _align _leader)
    (for/fold ([stops '()] [align 'start] [leader #f]) ([word (in-list (string-split value))])
      (define at (css-length word))
      (cond [at (values (if (and (> at 0) (< (length stops) 50)) (cons (list at align leader) stops) stops) 'start #f)]
            [else (case word
                    [("center") (values stops 'center leader)] [("right") (values stops 'end leader)] [("decimal") (values stops 'decimal leader)]
                    [("dotted") (values stops align 'dots)] [("lined") (values stops align 'line)]
                    [else (values stops align leader)])])))
  (remove-duplicates (sort stops < #:key car) = #:key car))
(define (paragraph? name) (and (or (block? name) (member name '("td" "th"))) (not (member name '("table" "tr" "ul" "ol")))))

;; ---- a table ----------------------------------------------------------------------------------------------------------

;; The table that is read as one. rows: its rows so far, the last one first, each its cells, the last one first.
;; cells: how many tags for cells and columns it has had. cell: what the open cell is given, a procedure of its text, or #f. widths: of columns, the last one first.
(struct open-table ([rows #:mutable] [cell #:mutable] [widths #:mutable] [cells #:mutable]))
(define (span-of attributes key) (min cell-limit (let ([n (or (small-number (hash-ref attributes key "1")) 1)]) (if (= n 0) (if (eq? key 'rowspan) cell-limit 1) n))))
(define (width-of c) (let ([w (context-width c)]) (and w (> w 0) w)))
(define (add-row! t) (set-open-table-rows! t (cons '() (open-table-rows t))))
(define (add-widths! t attributes c)
  (define n (span-of attributes 'span))
  (set-open-table-cells! t (add1 (open-table-cells t)))
  ;; past the limit the next cell ends the table, so its widths no longer matter
  (when (and (<= (open-table-cells t) cell-limit) (<= (+ n (length (open-table-widths t))) column-limit))
    (set-open-table-widths! t (append (for/list ([_ (in-range n)]) (width-of c)) (open-table-widths t)))))

;; ---- reading --------------------------------------------------------------------------------------------------------

(define (html->styled-text s #:rich? [rich? #f]) (read-html s rich?))
(define (read-html s rich?)
  (unless (string? s) (raise-argument-error 'html->styled-text "string?" s))
  (and (<= (string-length s) input-limit)
       (or (and rich? (let ([st (let/ec stop (read-page s (lambda () (stop #f))))]) (and st (without-needless-starts st))))
           (read-page s #f))))

;; too-large: #f to read tables as lines, else what to call when there is more in them than may be. It does not return.
(define (read-page s too-large)
  (define n (string-length s))
  (define p (make-page))       ; what is read goes here: a page for the text between two tables, and one for each cell
  (define pieces '())          ; the styled texts before it, the last one first
  (define table #f)            ; the table that is read, or #f
  (define outside #f)          ; the page around the cell that is read, or #f
  (define (piece! st) (set! pieces (cons (or st (too-large)) pieces)))
  (define (open-cell! attributes c)
    (when (null? (open-table-rows table)) (add-row! table))
    (set-open-table-cells! table (add1 (open-table-cells table)))
    (when (> (open-table-cells table) cell-limit) (too-large))
    (define-values (rows columns) (values (span-of attributes 'rowspan) (span-of attributes 'colspan)))
    (set-open-table-cell! table (lambda (st) (cell-text st rows columns (context-fill c) (and (= columns 1) (width-of c)))))
    (set! outside p)
    (set! p (make-page)))
  (define (close-cell!)
    (define cell ((open-table-cell table) (or (page-paragraphs p 1) (too-large))))
    (define rows (open-table-rows table))
    (set-open-table-rows! table (cons (cons cell (car rows)) (cdr rows)))
    (set-open-table-cell! table #f)
    (set! p outside)
    (set! outside #f))
  (define (close-table!)
    (when outside (close-cell!))
    (define rows (reverse (map reverse (open-table-rows table))))
    (when (ormap pair? rows)
      (piece! (page-paragraphs p 0))
      (piece! (cells->table rows (reverse (open-table-widths table))))
      (set! p (make-page)))
    (set! table #f))
  (define (finish)
    (when table (close-table!))
    (define last-piece (page-result p))
    (if (null? pieces) last-piece (and last-piece (pieces-result (reverse (cons last-piece pieces))))))
  (define (put! ch c)
    (define label (and (not (context-hidden? c)) (context-label c)))
    (when label (write-char ch label))
    (unless (or label (context-hidden? c))
      (when too-large (set-page-now! p (context-attributes c)))
      (define pre? (context-pre? c))
      (case ch
        [(#\u00A0) (hard-space! p (context-style c))]
        [(#\newline #\u2028 #\u2029) (if (or pre? (not (char=? ch #\newline))) (end-line! p) (soft-space! p (context-style c)))]
        [(#\space #\page) ((if pre? hard-space! soft-space!) p (context-style c))]
        [(#\tab) ((if pre? (lambda (p style) (put-char! p ch style)) soft-space!) p (context-style c))]
        [(#\return) (unless pre? (soft-space! p (context-style c)))]
        [(#\uFEFF) (void)]
        [else (unless (char-iso-control? ch) (put-char! p ch (context-style c)))])))
  ;; at: the index in s. open: the open elements, the innermost first, depth of them. c: the context there
  (let loop ([at 0] [open '()] [depth 0] [c (context plain-style #f #f #f plain-style #f #f 'bullet #f (and too-large (make-hasheqv)))])
    (define (close-to name more) ; ends the open elements up to the innermost called name, and goes on with (more open depth c)
      (let pop ([open open] [depth depth])
        (define e (car open))
        (when (block? (opened-name e)) (block-edge! p (opened-name e)))
        (when (equal? (opened-name e) "li") (set-page-prefix! p #f))
        (case (opened-part e) [(cell) (close-cell!)] [(table) (close-table!)] [else (void)])
        (if (equal? (opened-name e) name) (more (cdr open) (sub1 depth) (opened-outside e)) (pop (cdr open) (sub1 depth)))))
    (cond
      [(> depth depth-limit) #f]
      [(>= at n) (finish)]
      [else
       (define ch (string-ref s at))
       (define next (if (< (add1 at) n) (string-ref s (add1 at)) #\nul))
       (cond
         [(char=? ch #\&)
          (define-values (decoded after) (read-entity s at n))
          (put! decoded c)
          (loop after open depth c)]
         [(not (char=? ch #\<)) (put! ch c) (loop (add1 at) open depth c)]
         [(starts? s at n "<!--") (loop (after-string s (+ at 4) n "-->") open depth c)]
         [(memv next '(#\! #\?)) (loop (after-string s at n ">") open depth c)]
         [(and (char=? next #\/) (< (+ at 2) n) (letter? (string-ref s (+ at 2))))
          (define-values (name after-name) (read-name s (+ at 2) n))
          (define after (after-string s after-name n ">"))
          (define found (find-open name open (lambda (e) (and (not (block? name)) (block? (opened-name e))))))
          (if found
              (close-to name (lambda (open depth c) (loop after open depth c)))
              (loop after open depth c))]
         [(letter? next)
          (define-values (name after-name) (read-name s (add1 at) n))
          (define-values (attributes closed? after) (read-attributes s after-name n))
          (cond
            [(member name skipped-names) (loop (if closed? after (after-element s after n name)) open depth c)]
            [(equal? name "br") (unless (context-hidden? c)
                                   (when too-large (set-page-now! p (context-attributes c)))
                                   (end-line! p))
                                 (loop after open depth c)]
            [(and (equal? name "col") table (not outside))
             (add-widths! table attributes (context-inside name attributes c))
             (when (> (open-table-cells table) cell-limit) (too-large))
             (loop after open depth c)]
            [(member name empty-names) (when (equal? name "hr") (block-edge! p name)) (loop after open depth c)]
            [(and closed? (string-contains? name ":")) (loop after open depth c)]   ; Word's <o:p/>
            [else
             (define-values (ends barriers) (ended-by name))
             (define ended (for/or ([end (in-list ends)])
                             (and (find-open end open (lambda (e) (if barriers
                                                                      (member (opened-name e) barriers)
                                                                      (or (block? (opened-name e)) (member (opened-name e) '("td" "th"))))))
                                  end)))
             (define (start open depth c)
               (define named (context-inside name attributes c))
               (define item? (and too-large (equal? name "li") (not (context-hidden? named))))
               (define inside (if item? (struct-copy context named [attributes (hash-set (context-attributes named) 'item (item-of attributes named))]) named))
               (define part
                 (cond [(and too-large (not table) (equal? name "table") (not (context-hidden? inside))) 'table]
                       [(and table (not outside) (equal? name "tr")) 'row]
                       [(and table (not outside) (member name '("td" "th"))) (if (context-hidden? inside) 'none 'cell)]
                       [else #f]))
               (case part
                 [(table) (block-edge! p name) (set! table (open-table '() #f '() 0))]
                 [(row) (unless (context-hidden? inside) (add-row! table))]
                 [(cell) (open-cell! attributes inside)]
                 [(none) (void)]
                 [else
                  (cond [(equal? name "tr") (start-row! p)]
                        [(member name '("td" "th")) (start-cell! p)]
                        [(block? name) (block-edge! p name)])])
               (when (equal? name "li") (set-page-prefix! p (and (not (or item? (context-hidden? inside))) (item-prefix (context-numbering inside)))))
               ;; a line break right after <pre> is the source's own
               (define from (if (and (equal? name "pre") (< after n) (char=? (string-ref s after) #\newline)) (add1 after) after))
               (loop from (cons (opened name c part) open) (add1 depth) inside))
             (if ended (close-to ended start) (start open depth c))])]
         [else (put! ch c) (loop (add1 at) open depth c)])])))

;; Whether an element called name is open, with none for which stop? holds further in.
(define (find-open name open stop?)
  (let loop ([open open])
    (cond [(null? open) #f]
          [(equal? (opened-name (car open)) name) #t]
          [(stop? (car open)) #f]
          [else (loop (cdr open))])))

(define (item-prefix list-of)
  (define indent (make-string (if list-of (min 8 (numbering-depth list-of)) 0) #\tab))
  (cond [(and list-of (numbering-ordered? list-of))
         (define i (numbering-next list-of))
         (set-numbering-next! list-of (add1 i))
         (format "~a~a. " indent i)]
        [else (string-append indent "\u2022 ")]))

;; ---- the source's characters ----------------------------------------------------------------------------------------

(define (letter? ch) (or (char<=? #\a ch #\z) (char<=? #\A ch #\Z)))
(define (blank? ch) (memv ch '(#\space #\tab #\newline #\return #\page)))
(define (starts? s at n what)
  (define end (+ at (string-length what)))
  (and (<= end n) (for/and ([a (in-string s at end)] [b (in-string what)]) (char=? (char-downcase a) b))))
;; The index after the next `what` from at on, or the end.
(define (after-string s at n what)
  (define first-char (string-ref what 0))
  (let loop ([i at])
    (cond [(>= i n) n]
          [(and (char=? (string-ref s i) first-char) (starts? s i n what)) (+ i (string-length what))]
          [else (loop (add1 i))])))
(define (after-element s at n name) (after-string s (after-string s at n (string-append "</" name)) n ">"))

(define (read-name s at n)
  (define end (let loop ([i at]) (if (and (< i n) (not (blank? (string-ref s i))) (not (memv (string-ref s i) '(#\> #\/)))) (loop (add1 i)) i)))
  (values (string-downcase (substring s at end)) end))

;; The attributes that matter, by name; whether the tag closes itself; and the index after it.
(define (read-attributes s at n)
  (let loop ([at at] [found (hasheq)] [slash? #f])
    (cond
      [(>= at n) (values found slash? n)]
      [else
       (define ch (string-ref s at))
       (cond
         [(char=? ch #\>) (values found slash? (add1 at))]
         [(char=? ch #\/) (loop (add1 at) found #t)]
         [(blank? ch) (loop (add1 at) found slash?)]
         [else
          (define name-end
            (let name ([i (add1 at)]) (if (and (< i n) (not (blank? (string-ref s i))) (not (memv (string-ref s i) '(#\= #\> #\/)))) (name (add1 i)) i)))
          (define (skip i) (if (and (< i n) (blank? (string-ref s i))) (skip (add1 i)) i))
          (define equals (skip name-end))
          (define key (for/first ([key (in-list '(href style start value type colspan rowspan span width align bgcolor
                                                  list-level list-marker list-format list-start indent-start))]
                                  [word (in-list '("href" "style" "start" "value" "type" "colspan" "rowspan" "span" "width" "align" "bgcolor"
                                                   "data-list-level" "data-list-marker" "data-list-format" "data-list-start" "data-indent-start"))]
                                  #:when (and (= (- name-end at) (string-length word)) (starts? s at n word)))
                        key))
          (define (keep from to) (if (and key (not (hash-has-key? found key))) (hash-set found key (decoded s from to)) found))
          (cond
            [(and (< equals n) (char=? (string-ref s equals) #\=))
             (define start (skip (add1 equals)))
             (define quote-char (and (< start n) (memv (string-ref s start) '(#\" #\')) (string-ref s start)))
             (define from (if quote-char (add1 start) start))
             (define to (let value ([i from])
                          (cond [(>= i n) n]
                                [(if quote-char (char=? (string-ref s i) quote-char) (or (blank? (string-ref s i)) (char=? (string-ref s i) #\>))) i]
                                [else (value (add1 i))])))
             (loop (if quote-char (min n (add1 to)) to) (keep from to) #f)]
            [else (loop name-end found #f)])])])))
;; s from from to to, with its entities replaced.
(define (decoded s from to)
  (define out (open-output-string))
  (let loop ([at from])
    (when (< at to)
      (define ch (string-ref s at))
      (cond [(char=? ch #\&) (define-values (ch after) (read-entity s at to)) (write-char ch out) (loop after)]
            [else (write-char ch out) (loop (add1 at))])))
  (get-output-string out))

;; The character that the & at `at` starts, and the index after it. An & that starts none stands for itself.
(define (read-entity s at n)
  (define (literal) (values #\& (add1 at)))
  (define (digits from radix)
    (define end (let loop ([i from]) (if (and (< i n) (< i (+ from 8)) (string->number (string (string-ref s i)) radix)) (loop (add1 i)) i)))
    (if (= end from)
        (literal)
        (values (code->char (string->number (substring s from end) radix)) (after-semicolon s end n))))
  (define from (add1 at))
  (cond
    [(starts? s from n "#x") (digits (+ from 2) 16)]
    [(starts? s from n "#") (digits (add1 from) 10)]
    [else
     (define end (let loop ([i from]) (if (and (< i n) (< i (+ from 8)) (let ([ch (string-ref s i)]) (or (letter? ch) (char<=? #\0 ch #\9)))) (loop (add1 i)) i)))
     (define code (hash-ref entities (substring s from end) #f))
     (if code (values (integer->char code) (after-semicolon s end n)) (literal))]))
(define (after-semicolon s at n) (if (and (< at n) (char=? (string-ref s at) #\;)) (add1 at) at))
(define (code->char code)
  (cond [(<= 128 code 159) (windows-1252 code)]
        [(or (= code 0) (<= #xD800 code #xDFFF) (> code #x10FFFF)) #\uFFFD]
        [else (integer->char code)]))

;; Those of Latin-1, from 160 on, and the ones that word processors write besides. Any other stays as it is written.
(define latin-1-names
  (string-split
   (string-append
    "nbsp iexcl cent pound curren yen brvbar sect uml copy ordf laquo not shy reg macr deg plusmn sup2 sup3 acute micro para middot cedil "
    "sup1 ordm raquo frac14 frac12 frac34 iquest Agrave Aacute Acirc Atilde Auml Aring AElig Ccedil Egrave Eacute Ecirc Euml Igrave Iacute "
    "Icirc Iuml ETH Ntilde Ograve Oacute Ocirc Otilde Ouml times Oslash Ugrave Uacute Ucirc Uuml Yacute THORN szlig agrave aacute acirc "
    "atilde auml aring aelig ccedil egrave eacute ecirc euml igrave iacute icirc iuml eth ntilde ograve oacute ocirc otilde ouml divide "
    "oslash ugrave uacute ucirc uuml yacute thorn yuml")))
(define entities
  (for/fold ([table (hash "amp" 38 "lt" 60 "gt" 62 "quot" 34 "apos" 39
                          "OElig" 338 "oelig" 339 "Scaron" 352 "scaron" 353 "Yuml" 376 "fnof" 402 "circ" 710 "tilde" 732
                          "ensp" 8194 "emsp" 8195 "thinsp" 8201 "zwnj" 8204 "zwj" 8205 "lrm" 8206 "rlm" 8207 "ndash" 8211 "mdash" 8212
                          "lsquo" 8216 "rsquo" 8217 "sbquo" 8218 "ldquo" 8220 "rdquo" 8221 "bdquo" 8222 "dagger" 8224 "Dagger" 8225
                          "bull" 8226 "hellip" 8230 "permil" 8240 "prime" 8242 "Prime" 8243 "lsaquo" 8249 "rsaquo" 8250 "euro" 8364
                          "trade" 8482 "larr" 8592 "uarr" 8593 "rarr" 8594 "darr" 8595 "harr" 8596 "minus" 8722 "infin" 8734
                          "ne" 8800 "le" 8804 "ge" 8805)])
            ([name (in-list latin-1-names)] [code (in-naturals 160)])
    (hash-set table name code)))
