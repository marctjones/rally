#lang racket/base
;; What holds inside an element: the styles, the attributes of paragraphs, the list and the marker that its name, its attributes and its inline CSS
;; give it. A CSS property that Rally's text has something for is a procedure in css-properties.
(require racket/list racket/string "../text-runs.rkt" "../number-words.rkt" (only-in "../table-look.rkt" make-line)
         "words.rkt" "page.rkt")
(provide (struct-out context) (struct-out numbering) (struct-out opened) block? empty-names skipped-names ended-by context-inside item-of
         small-number)

;; ---- elements -------------------------------------------------------------------------------------------------------

;; What holds inside an element. numbering: the list it is in, or #f. attributes: of a paragraph there. fill: of a cell there, or #f.
;; width: what the element itself says of its width, or #f. marker: how an item there is marked. label: where its characters go when they are
;; an item's number, or #f. seen: see item; #f where items are lines with their number as text. look: of a cell, what its own CSS says of the lines
;; around it, the margins in it and where its words stand (table-text.rkt's cell-text); of a row 'height and 'exactly?, of a cell too; and of a table
;; 'indent-left, 'indent-right and 'align, 'left, 'center or 'right, which an element around it may say.
(struct context (style pre? hidden? numbering attributes fill width marker label seen look))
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
             (context-label outer) (context-seen outer) (look-for name attributes outer)))
  (define css (hash-ref attributes 'style ""))
  (if (or (string=? css "") (> (string-length css) css-limit))
      named
      (for/fold ([c named]) ([declaration (in-list (string-split (string-downcase css) ";"))])
        (define parts (string-split declaration ":" #:trim? #f))
        (if (= (length parts) 2) (declared c (string-trim (car parts)) (string-trim (cadr parts)) name outer) c))))
(define css-limit 10000)
;; What an element's attributes say of how a table, its rows or its cells look.
(define (look-for name attributes outer)
  (define (said key) (string-downcase (hash-ref attributes key "")))
  (define (with look key value) (if value (hash-set look key value) look))
  (cond
    [(member name '("table" "div" "center"))
     (define own (cond [(equal? name "center") 'center] [else (case (said 'align) [("center") 'center] [("right") 'right] [("left") 'left] [else #f])]))
     (with (hasheq) 'align (or own (and (equal? name "table") (hash-ref (context-look outer) 'align #f))))]
    [(equal? name "tr") (with (with (hasheq) 'height (above-zero (css-length (said 'height)))) 'vertical-align (place-named (said 'valign)))]
    [(member name '("td" "th"))
     (define row (hash-ref (context-look outer) 'vertical-align #f))
     (with (with (hasheq) 'height (above-zero (css-length (said 'height)))) 'vertical-align (or (place-named (said 'valign)) row))]
    [else (hasheq)]))
(define (above-zero n) (and n (> n 0) n))
(define (place-named word) (case word [("middle" "center") 'center] [("bottom") 'bottom] [else #f]))
(define (with-look c key value) (struct-copy context c [look (if value (hash-set (context-look c) key value) (hash-remove (context-look c) key))]))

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
;; ---- inline CSS -----------------------------------------------------------------------------------------------------
;; c with what a declaration says: the property's own procedure in css-properties, at the end, makes it. name: the element's; outer: the context
;; around it. What Rally's text has nothing for leaves c as it is.
(define (declared c property value name outer)
  (define says (hash-ref css-properties property #f))
  (if says (says c value name outer) c))

(define (has? value word) (string-contains? value word))
(define (with-style c key on?) (struct-copy context c [style (if on? (hash-set (context-style c) key #t) (hash-remove (context-style c) key))]))
(define (with-attributes c attributes) (struct-copy context c [attributes attributes]))

;; letters
(define (font-weight c value name outer) (with-style c 'bold (let ([n (small-number value)]) (if n (>= n 600) (has? value "bold")))))
(define (font-style c value name outer) (with-style c 'italic (or (has? value "italic") (has? value "oblique"))))
(define (text-decoration c value name outer)
  (define style (context-style c))
  (cond
    ;; it takes away what the element itself had, never what the text around it has
    [(has? value "none")
     (define around (context-style outer))
     (struct-copy context c [style (for/fold ([s style]) ([key (in-list '(underline strike))])
                                     (if (hash-ref around key #f) s (hash-remove s key)))])]
    [else
     (define struck (if (has? value "line-through") (hash-set style 'strike #t) style))
     ;; a link is underlined as links are
     (struct-copy context c [style (if (and (has? value "underline") (not (equal? name "a"))) (hash-set struck 'underline #t) struck)])]))
(define (font-family c value name outer) (if (fixed-family? value) (with-style c 'code #t) c))
(define (white-space c value name outer) (struct-copy context c [pre? (and (member value '("pre" "pre-wrap" "break-spaces")) #t)]))
;; a property that hides the element when it says word
(define ((hides word) c value name outer) (if (has? value word) (struct-copy context c [hidden? #t]) c))

;; paragraphs
(define (text-align c value name outer) (if (paragraph? name) (with-attributes c (with-align (context-attributes c) value)) c))
;; a property that is the length of an attribute
(define ((length-of key) c value name outer)
  (cond [(paragraph? name) (with-attributes c (with-length (context-attributes c) key value (eq? key 'indent-first)))]
        [(and (equal? name "table") (memq key '(indent-start indent-end))) (table-margin c (if (eq? key 'indent-start) 'indent-left 'indent-right) value)]
        [else c]))
;; Room beside a table; where what is left goes to both sides it is in the middle, and where to its left at the right.
(define (table-margin c side value)
  (define with (with-look c side (if (string=? value "auto") 'auto (css-length value))))
  (define (auto? side) (eq? (hash-ref (context-look with) side #f) 'auto))
  (if (auto? 'indent-left) (with-look with 'align (if (auto? 'indent-right) 'center 'right)) with))
(define (margin c value name outer)
  (define sides (string-split value))
  (define (side . places) (for/or ([i (in-list places)]) (and (< i (length sides)) (list-ref sides i))))
  (if (and (or (paragraph? name) (equal? name "table")) (<= 1 (length sides) 4))
      (for/fold ([c c]) ([property (in-list '("margin-top" "margin-right" "margin-bottom" "margin-left"))]
                         [value (in-list (list (side 0) (side 1 0) (side 2 0) (side 3 1 0)))])
        (declared c property value name outer))
      c))
(define (line-height c value name outer)
  (define spacing (css-spacing value))
  (define a (context-attributes c))
  (if (paragraph? name) (with-attributes c (if spacing (hash-set a 'line-spacing spacing) (hash-remove a 'line-spacing))) c))
(define (tab-stops c value name outer)
  (define stops (css-stops value))
  (if (and (paragraph? name) (pair? stops)) (with-attributes c (hash-set (context-attributes c) 'tab-stops stops)) c))

;; boxes
(define (background c value name outer)
  (define color (for/or ([word (in-list (if (string-prefix? value "rgb(") (list value) (string-split value)))]) (css-color word)))
  (define ground (and color (block-name? name) (paragraph-ground color)))
  (cond [(not color) c]
        [ground (struct-copy context c [fill color] [attributes (hash-set (context-attributes c) 'background ground)])]
        [else (struct-copy context c [fill color])]))
;; a border on the sides that have these attributes
(define ((border-on keys) c value name outer)
  (define border (css-border value (and (member name '("td" "th")) #t)))
  (cond [(member name '("td" "th"))
         (struct-copy context c [look (for/fold ([look (context-look c)]) ([key (in-list keys)]) (hash-set look (cdr (assq key cell-lines)) (or border 'none)))])]
        [(and border (block-name? name)) (with-attributes c (for/fold ([a (context-attributes c)]) ([key (in-list keys)]) (hash-set a key border)))]
        [else c]))
(define cell-lines '((border-top . cell-top) (border-end . cell-end) (border-bottom . cell-bottom) (border-start . cell-start)))
;; the margins in a cell, of which sides says which value has which: (list top end bottom start), each a place among the values
(define (padding c value name outer)
  (define lengths (map css-length (string-split value)))
  (define n (length lengths))
  (cond [(and (member name '("td" "th")) (<= 1 n 4) (andmap (lambda (v) (and v (>= v 0))) lengths))
         (with-margins c (for/list ([places (in-list '((0) (1 0) (2 0) (3 1 0)))]) (for/or ([i (in-list places)]) (and (< i n) (list-ref lengths i)))))]
        [else c]))
(define ((padding-at i) c value name outer)
  (define v (css-length value))
  (if (and v (>= v 0) (member name '("td" "th"))) (with-margins c (list-set (hash-ref (context-look c) 'margins '(3 6 3 6)) i v)) c))
(define (with-margins c margins) (struct-copy context c [look (hash-set (context-look c) 'margins margins)]))
(define (width c value name outer) (struct-copy context c [width (css-length value)]))

;; how high a row is, and where words stand in a cell
(define (height c value name outer) (if (member name '("tr" "td" "th")) (with-look c 'height (above-zero (css-length value))) c))
(define (height-rule c value name outer) (if (member name '("tr" "td" "th")) (with-look c 'exactly? (string=? value "exactly")) c))
(define (vertical-align c value name outer) (if (member name '("tr" "td" "th")) (with-look c 'vertical-align (place-named value)) c))

;; lists
(define (list-style c value name outer)
  (define marker (for/or ([word (in-list (string-split value))]) (hash-ref css-markers word #f)))
  (if marker (struct-copy context c [marker marker]) c))
(define (mso-list c value name outer)
  (define level (regexp-match #px"\\blevel([1-9])\\b" value))
  (define around (hash-ref (context-attributes c) 'item #f))
  (cond [(not (context-seen c)) c]
        [(and level (paragraph? name))
         (define i (item (string->number (cadr level)) (hasheq) (open-output-string) #f (context-seen c) #f))
         (with-attributes c (hash-set (context-attributes c) 'item i))]
        [(and (has? value "ignore") around (item-label around)) (struct-copy context c [label (item-label around)])]
        [else c]))

;; What the paragraphs of an element of this name are in.
(define (block-name? name) (and (block? name) (not (member name '("table" "tr" "caption")))))
;; "1.0pt solid windowtext" as a border, or #f for none. A line of a kind that a table's have none of is a plain one, and so is a paragraph's of any.
(define (css-border value kinds?)
  (define words (string-split value))
  (define width (or (for/or ([word (in-list words)]) (case word [("thin") 1] [("medium") 3] [("thick") 5] [else (css-length word)])) 3))
  (define color (for/or ([word (in-list words)]) (css-color word)))
  (define kind (for/or ([word (in-list words)]) (case word [("double") 'double] [("dashed") 'dashed] [("dotted") 'dotted] [("solid" "groove" "ridge" "inset" "outset") 'solid] [else #f])))
  (and kind
       (> width 0)
       ;; black is what most programs write for the colour of the text, which on a dark window is another
       (make-line width (and color (not (string=? color "#000000")) color) (if kinds? kind 'solid))))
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

;; A property's name -> the procedure of the context, the value, the element's name and the context around it that gives the context with it.
(define css-properties
  (hash "font-weight" font-weight "font-style" font-style "font-family" font-family
        "text-decoration" text-decoration "text-decoration-line" text-decoration
        "white-space" white-space "display" (hides "none") "visibility" (hides "hidden") "mso-hide" (hides "all")
        "text-align" text-align "line-height" line-height "tab-stops" tab-stops
        "margin" margin "margin-left" (length-of 'indent-start) "margin-right" (length-of 'indent-end)
        "margin-top" (length-of 'space-before) "margin-bottom" (length-of 'space-after) "text-indent" (length-of 'indent-first)
        "padding" padding "padding-top" (padding-at 0) "padding-right" (padding-at 1) "padding-bottom" (padding-at 2) "padding-left" (padding-at 3)
        "background" background "background-color" background "width" width
        "height" height "mso-height-rule" height-rule "vertical-align" vertical-align
        "border" (border-on (map car border-names)) "border-top" (border-on '(border-top)) "border-right" (border-on '(border-end))
        "border-bottom" (border-on '(border-bottom)) "border-left" (border-on '(border-start))
        "list-style-type" list-style "list-style" list-style "mso-list" mso-list))
