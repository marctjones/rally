#lang racket/base
;; Styled text to HTML and back (rally #380), as programs put it on the clipboard. HTML has no other use here: this is no
;; browser's parser. It reads the text and the few styles of styled-text.rkt, from elements and from the inline CSS that
;; word processors and browsers write.
;;
;;   (styled-text->html st)    a fragment: one line is inline text, several are a paragraph each
;;   (html->styled-text html)  a styled-text, or #f past the limits of text-runs.rkt
;;
;; What it makes of the rest: a paragraph, a list item and a table's row are a line each, an item starts with a bullet or
;; its number, and the cells of a row are apart by tabs. Pictures, scripts, style sheets, frames and what the page hides
;; are left out, and nothing is loaded.
;;
;; The text is looked at one character at a time, from an index: a regexp matched from the middle of a string costs as much
;; as the rest of the string is long, which a page of a million tags would make felt.
(require racket/string "styled-text.rkt" "text-runs.rkt")
(provide styled-text->html html->styled-text)

;; ---- writing --------------------------------------------------------------------------------------------------------

(define (styled-text->html st)
  (define out (open-output-string))
  (write-string "<meta charset=\"utf-8\">" out)
  (define lines (styled-text-lines st))
  (define several? (pair? (cdr lines)))
  (for ([line (in-list lines)])
    (define level (and (pair? line) (hash-ref (cdar line) 'heading #f)))
    (define tag (cond [level (format "h~a" level)] [several? "p"] [else #f]))
    (when tag (fprintf out "<~a>" tag))
    (if (null? line) (write-string "<br>" out) (write-line-html line out))
    (when tag (fprintf out "</~a>" tag)))
  (get-output-string out))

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

;; breaks: line breaks before the next text. line?: the line has text. gap: the style of each space since the last text, the
;; newest first. kept: those that count at a line's end too, up to the last no-break space, as the same list or a tail of it.
;; soft?: the last is one that others run into.
;; prefix: what the next text's line starts with, a list item's bullet, or #f.
;; cell: how many cells the row has so far; row-breaks, row-length: breaks, and the length of the text, where it began.
;; cell-start: the length of the text where the cell began, after its tab, or #f.
(struct page (runs [breaks #:mutable] [line? #:mutable] [gap #:mutable] [kept #:mutable] [soft? #:mutable]
                   [prefix #:mutable] [cell #:mutable] [row-breaks #:mutable] [row-length #:mutable] [cell-start #:mutable]))
(define (make-page) (page (make-runs) 0 #f '() '() #f #f 0 0 0 #f))

(define (no-gap! p)
  (set-page-gap! p '())
  (set-page-kept! p '())
  (set-page-soft?! p #f))
(define (hard-space! p style)
  (set-page-gap! p (cons style (page-gap p)))
  (set-page-kept! p (page-gap p))
  (set-page-soft?! p #f))
(define (soft-space! p style)
  (unless (or (page-soft? p) (and (not (page-line? p)) (null? (page-gap p))))
    (set-page-gap! p (cons style (page-gap p)))
    (set-page-soft?! p #t)))
(define (put-spaces! p styles) (for ([style (in-list (reverse styles))]) (runs-char! (page-runs p) #\space style)))
(define (end-line! p)
  (when (page-line? p) (put-spaces! p (page-kept p)))
  (no-gap! p)
  (set-page-line?! p #f)
  (set-page-breaks! p (add1 (page-breaks p))))
;; Where a block starts or ends: a new line, if there is anything on this one. A no-break space alone makes an empty line, as
;; word processors write one. What starts or ends right after a cell's tab stays on the row's line, but for the row itself.
(define (block-edge! p name)
  (define in-cell? (and (eqv? (page-cell-start p) (runs-length (page-runs p))) (not (member name '("tr" "table")))))
  (if (and (not in-cell?) (or (page-line? p) (pair? (page-kept p)))) (end-line! p) (no-gap! p)))
(define (put-char! p ch style)
  (define r (page-runs p))
  (unless (page-line? p)
    (runs-string! r (make-string (page-breaks p) #\newline) plain-style)
    (set-page-breaks! p 0)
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
      (set-page-breaks! p (if (= (runs-length (page-runs p)) (page-row-length p)) (page-row-breaks p) 0)))
    (put-char! p #\tab plain-style)
    (set-page-cell-start! p (runs-length (page-runs p))))
  (set-page-cell! p (add1 (page-cell p))))
;; The last line needs no line break after it.
(define (page-result p)
  (define r (page-runs p))
  (when (page-line? p) (end-line! p))
  (runs-string! r (make-string (max 0 (sub1 (page-breaks p))) #\newline) plain-style)
  (runs-result r))

;; ---- elements -------------------------------------------------------------------------------------------------------

;; What holds inside an element. numbering: the list it is in, or #f
(struct context (style pre? hidden? numbering))
(struct numbering (ordered? [next #:mutable] depth))
;; An open element, and the context around it.
(struct opened (name outside))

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
                 (context-numbering outer))))
  (define css (hash-ref attributes 'style ""))
  (if (or (string=? css "") (> (string-length css) css-limit))
      named
      (for/fold ([c named]) ([declaration (in-list (string-split (string-downcase css) ";"))])
        (define parts (string-split declaration ":" #:trim? #f))
        (if (= (length parts) 2) (declared c (string-trim (car parts)) (string-trim (cadr parts)) name outer) c))))
(define css-limit 10000)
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
    [("mso-hide") (if (has? "all") (struct-copy context c [hidden? #t]) c)]
    [else c]))

;; ---- reading --------------------------------------------------------------------------------------------------------

(define (html->styled-text s)
  (unless (string? s) (raise-argument-error 'html->styled-text "string?" s))
  (and (<= (string-length s) input-limit) (read-page s)))

(define (read-page s)
  (define n (string-length s))
  (define p (make-page))
  (define (put! ch c)
    (unless (context-hidden? c)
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
  (let loop ([at 0] [open '()] [depth 0] [c (context plain-style #f #f #f)])
    (define (close-to name more) ; ends the open elements up to the innermost called name, and goes on with (more open depth c)
      (let pop ([open open] [depth depth])
        (define e (car open))
        (when (block? (opened-name e)) (block-edge! p (opened-name e)))
        (when (equal? (opened-name e) "li") (set-page-prefix! p #f))
        (if (equal? (opened-name e) name) (more (cdr open) (sub1 depth) (opened-outside e)) (pop (cdr open) (sub1 depth)))))
    (cond
      [(> depth depth-limit) #f]
      [(>= at n) (page-result p)]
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
            [(equal? name "br") (unless (context-hidden? c) (end-line! p)) (loop after open depth c)]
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
               (define inside (context-inside name attributes c))
               (cond [(equal? name "tr") (start-row! p)]
                     [(member name '("td" "th")) (start-cell! p)]
                     [(block? name) (block-edge! p name)])
               (when (equal? name "li") (set-page-prefix! p (and (not (context-hidden? inside)) (item-prefix (context-numbering inside)))))
               ;; a line break right after <pre> is the source's own
               (define from (if (and (equal? name "pre") (< after n) (char=? (string-ref s after) #\newline)) (add1 after) after))
               (loop from (cons (opened name c) open) (add1 depth) inside))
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
          (define key (for/first ([key (in-list '(href style start))] [word (in-list '("href" "style" "start"))]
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
