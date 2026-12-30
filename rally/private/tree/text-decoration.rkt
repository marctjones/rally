#lang racket/base
;; What a decoration of a text may say (layer 1; design section 11, C2, #148). A decoration is the text package's
;; (rally-text's decoration: a range, or a position, that moves with every edit); this module gives the values one
;; carries, under contract, and a constructor for each kind. A text view reads them; nothing here draws.
;;
;;   (style-range from to style #:priority 0)       a named style or a text-style over a range
;;   (hide-range from to)                           the range is not shown: a fold
;;   (replace-range from to "…" #:style 'dim)       the range is shown as other text
;;   (virtual-text pos ": int" #:style 'hint)       text that is not in the text: an inlay hint
;;       in place of the text of these two, (inline-image picture) or (inline-view (inputs text-field-type #:key 'name))
;;   (line-decoration pos #:prefix #:wrap-prefix #:gutter #:style #:align #:space-before #:space-after
;;                        #:indent-start #:indent-end #:line-spacing #:tab-stops #:borders #:background #:prefix-style)   for the line that holds pos; of a line longer than a piece of text-flow.rkt, all of it has the look only when pos is its start
;;       #:wrap-prefix (wrap-under 4): the line's other rows start under its fifth character
;;   (gutter-mark 'numbers "12")                    what a line shows in one column of the gutter
;;
;;   (styled-text-source properties)      shows a property set's bold, italic, links and so on (rally-text's styled-text.rkt)
;;   (paragraph-source properties)        shows what a rich text's line breaks say of its paragraphs (rally #363)
;;
;; A view takes them in decoration sets, or as a source: a procedure (text from to) -> decorations, asked only about
;; the lines in view, for what follows from the text itself (line-number-source, and search-source, which marks what a
;; search finds).
(require "../base/contract.rkt" "../drawing/color.rkt" "../drawing/picture.rkt" "element.rkt" "../base/text-lib.rkt" "../drawing/text-style.rkt"
         (only-in "../base/rich-text.rkt" rich-text text-paragraphs text-paragraph-from text-paragraph-break text-paragraph-ends text-paragraph-attributes
                  list-items list-item-label list-item-number))
(define shown/c (flat-named-contract 'text-without-line-breaks
                                     (lambda (s) (and (string? s) (not (regexp-match? #rx"[\r\n\u2028\u2029]" s))))))
(define content/c (or/c shown/c (lambda (v) (or (inline-image? v) (inline-view? v)))))
(define style/c (or/c symbol? text-style?))
(define position/c exact-nonnegative-integer?)
(define wrap-prefix/c (or/c shown/c (>=/c 0) (lambda (v) (wrap-under? v))))
(define align/c (or/c 'start 'center 'end 'justify))
(define width/c (and/c rational? (>/c 0)))
(define tab-stop/c (list/c width/c (or/c 'start 'center 'end 'decimal) (or/c #f 'dots 'line)))
(define border/c (or/c #f width/c (list/c width/c (or/c symbol? color/c))))
(define borders/c (or/c #f (list/c border/c border/c border/c border/c)))
(define spacing/c (or/c #f (>=/c 1)))
(define background/c (or/c #f symbol? color/c))
(define source/c (or/c decoration-set? (procedure-arity-includes/c 3)))
(provide
 (contract-out
  [struct styled ([style style/c] [priority real?])]
  [inline-image (->* (picture?) (#:width (or/c #f (>/c 0)) #:height (or/c #f (>/c 0)) #:description (or/c #f string?)) inline-image?)]
  [inline-image? (-> any/c boolean?)]
  [inline-image-picture (-> inline-image? picture?)]
  [inline-image-width (-> inline-image? (>/c 0))]
  [inline-image-height (-> inline-image? (>/c 0))]
  [inline-image-description (-> inline-image? (or/c #f string?))]
  [struct inline-view ([inputs (and/c inputs? inputs-key)])]
  [recognized-range (-> position/c position/c any/c string? decoration?)]
  [recognized-value (-> decoration? any/c)]
  [recognized-name (-> decoration? string?)]
  [struct shown-as ([content content/c] [style (or/c #f style/c)])]
  [struct wrap-under ([count position/c])]
  [struct line-look ([prefix (or/c shown/c (>=/c 0))] [wrap-prefix wrap-prefix/c] [gutter (listof gutter-mark?)]
                     [style (or/c #f style/c)] [align align/c] [space-before (>=/c 0)] [space-after (>=/c 0)]
                     [indent-start (>=/c 0)] [indent-end (>=/c 0)] [line-spacing spacing/c] [tab-stops (listof tab-stop/c)] [borders borders/c]
                     [background background/c] [prefix-style style/c])]
  [gutter-mark? (-> any/c boolean?)]
  [gutter-mark-column (-> gutter-mark? symbol?)]
  [gutter-mark-text (-> gutter-mark? string?)]
  [gutter-mark-style (-> gutter-mark? (or/c #f style/c))]
  [gutter-mark (->* (symbol? shown/c) (#:style (or/c #f style/c)) gutter-mark?)]
  [style-range (->* (position/c position/c style/c) (#:priority real?) decoration?)]
  [hide-range (-> position/c position/c decoration?)]
  [replace-range (->* (position/c position/c content/c) (#:style (or/c #f style/c)) decoration?)]
  [virtual-text (->* (position/c content/c) (#:style (or/c #f style/c) #:joins (or/c 'before 'after)) decoration?)]
  [line-decoration (->* (position/c) (#:prefix (or/c shown/c (>=/c 0)) #:wrap-prefix wrap-prefix/c
                                      #:gutter (listof gutter-mark?) #:style (or/c #f style/c)
                                      #:align align/c #:space-before (>=/c 0) #:space-after (>=/c 0)
                                      #:indent-start (>=/c 0) #:indent-end (>=/c 0) #:line-spacing spacing/c #:tab-stops (listof tab-stop/c)
                                      #:borders borders/c #:background background/c #:prefix-style style/c)
                        decoration?)]
  [line-number-source (->* () (#:column symbol? #:style style/c) source/c)]
  [search-source (->* (text-search?) (#:style style/c #:priority real?) source/c)]
  [styled-text-source (-> property-set? source/c)]
  [paragraph-source (->* (property-set?) (#:zoom (>/c 0)) source/c)]
  [decoration-source/c contract?]
  [decoration-source-key (-> source/c any/c)]))
(define decoration-source/c source/c)
;; A source made here says what it goes by, so that a text's layout knows what it kept still holds when a program makes the same source again
;; (flow-heights.rkt): (list* 'text style more ...) for one that goes by the text alone and gives that style, or #f for no style, and (cons 'properties set). For
;; any other procedure decoration-source-key gives #f.
(struct keyed-source (say key) #:property prop:procedure (struct-field-index say))
(define (decoration-source-key s) (and (keyed-source? s) (keyed-source-key s)))

(struct styled (style priority) #:transparent)
(struct shown-as (content style) #:transparent)
;; A picture in the line, standing on its baseline. Given one of width and height, the other keeps its proportion.
(struct inline-image (picture width height description) #:transparent #:constructor-name image-of #:omit-define-syntaxes)
;; description is what assistive technology says of it; "" is for one that only decorates, which is passed over.
(define (inline-image p #:width [w #f] #:height [h #f] #:description [description #f])
  (define-values (bw bh) (picture-size p))
  (image-of p (or w (if h (* bw (/ h bh)) bw)) (or h (if w (* bh (/ w bw)) bh)) description))
;; An element in the line, centred on it. A source makes its decorations anew each time it is asked, so the element is
;; given as inputs (element.rkt), and their key, one in a view, says which element it was.
(struct inline-view (inputs) #:transparent)
;; align: 'start is where the line's direction starts. 'justify is too, with the spaces of each row but the line's last
;; made wider until it fills the width (rally #405). space-before, space-after: room above the line's first row and below its last. indent-start,
;; indent-end: room beside all of its rows, outside the prefixes, at the side the line starts on and at the other.
;; line-spacing: how many times its own height a row is, or #f for the view's. tab-stops, each (list place align leader): where the text after a tab
;; goes, from where rows without an indent start (rally-text/paragraphs.rkt). borders: (list top end bottom start), or #f for none, each #f, a width or
;; (list width colour). background: a colour, one of a theme by its name, or #f. Lines that follow one another with the same borders, background and
;; indents are in one box. prefix-style: that of a prefix that is a string.
(struct line-look (prefix wrap-prefix gutter style align space-before space-after indent-start indent-end line-spacing tab-stops borders background prefix-style)
  #:transparent)
;; A place in the line, count characters from its start, that its rows after the first start under: where the first word of a list item is, after marks
;; that are part of the text (rally #571). It is measured as the characters before it are shown.
(struct wrap-under (count) #:transparent)
(struct gutter-mark (column text style) #:transparent #:constructor-name mark-of #:omit-define-syntaxes)
(define (gutter-mark column text #:style [style #f]) (mark-of column text style))

(define (style-range from to style #:priority [priority 0]) (decoration-mark from to (styled style priority)))
;; A range that a recognizer found (rally #698). Its value is the program's: a struct that is no transparent one, so that nothing compares by it.
(struct recognized-spec styled (value name))
(define (recognized-range from to value name) (decoration-mark from to (recognized-spec 'recognized -1/2 value name)))
(define (recognized-value d) (recognized-spec-value (decoration-spec d)))
(define (recognized-name d) (recognized-spec-name (decoration-spec d)))
(define (hide-range from to) (decoration-replace from to #f))
(define (replace-range from to text #:style [style #f]) (decoration-replace from to (shown-as text style)))
;; joins: the character it belongs to, the one before pos or the one after. It stays with that one when text is typed
;; between them.
(define (virtual-text pos text #:style [style #f] #:joins [joins 'before])
  (decoration-widget pos (shown-as text style) #:side joins))
(define (line-decoration pos #:prefix [prefix 0] #:wrap-prefix [wrap-prefix 0] #:gutter [gutter '()] #:style [style #f]
                         #:align [align 'start] #:space-before [space-before 0] #:space-after [space-after 0]
                         #:indent-start [indent-start 0] #:indent-end [indent-end 0]
                         #:line-spacing [line-spacing #f] #:tab-stops [tab-stops '()] #:borders [borders #f] #:background [background #f]
                         #:prefix-style [prefix-style 'dim])
  (decoration-line pos (line-look prefix wrap-prefix gutter style align space-before space-after indent-start indent-end
                                  line-spacing tab-stops borders background prefix-style)))

(define (line-number-source #:column [column 'numbers] #:style [style 'line-number])
  (keyed-source (lambda (t from to)
                  (for/list ([line (in-list (rope-lines-in t from to))])
                    (line-decoration (vector-ref line 1) #:gutter (list (gutter-mark column (number->string (vector-ref line 0)) #:style style)))))
                '(text #f . #f)))

;; The matches that meet [from, to]. They are told apart from the start of the line, as search-matches does it from the
;; start of the text, unless that is further back than a view should read.
(define far 10000)
(define (search-source s #:style [style 'match] #:priority [priority 1])
  (keyed-source (lambda (t from to) (matches-in s style priority t from to)) (list* 'text style s)))
(define (matches-in s style priority t from to)
  (define n (string-length (text-search-query s)))
  (define line-start (rope-line->offset t (rope-offset->line t from)))
  (define line-end (rope-line-end t (rope-offset->line t to)))
  (define start (max 0 (- (max line-start (- from far)) n)))
  (define end (min (rope-length t) (max (+ to n) (min line-end (+ to far)))))
  (for/list ([m (in-list (search-matches s t #:from start #:to end))] #:when (and (<= (car m) to) (>= (cdr m) from)))
    (style-range (car m) (cdr m) style #:priority priority)))

;; The names of styled text (rally #380) as styles, under what other decorations say.
(define (styled-text-source properties)
  (keyed-source (lambda (t from to) (styles-in properties t from to)) (cons 'properties properties)))
(define (styles-in properties _t from to)
  (for*/list ([r (in-list (property-set-in properties from to))]
              [style (in-value (and (styled-text-property? (caddr r) (cadddr r)) (property-style (caddr r) (cadddr r))))]
              #:when style)
    (style-range (car r) (cadr r) style #:priority -1)))
(define (property-style key value)
  (case key
    [(bold) 'strong] [(italic) 'emphasis] [(code) 'code] [(link) 'link]
    [(underline) underlined] [(strike) struck]
    [(heading) (case value [(1) first-heading] [(2) second-heading] [else 'heading])]
    [else #f]))
(define underlined (text-style #:underline 'line))
(define struck (text-style #:strike 'line))
(define first-heading (text-style #:weight 'bold #:size 1.6))
(define second-heading (text-style #:weight 'bold #:size 1.4))

;; The attributes of a rich text's paragraphs (rally-text/paragraphs.rkt) as line looks: this is the one place that says how
;; they are shown. Their numbers are logical pixels, as a font's size is, times zoom.
;;   'indent-first above 0 moves the first row in, and below 0 the others, inside 'indent-start.
;;   'list-level     what the item shows (rally-text/lists.rkt) hangs out, a step further in for each level, in the style of a heading where the item
;;                   is one. An indent of the paragraph's own goes before the level's. A prefix that a program's decoration gives the line takes the
;;                   marker's place.
(define list-step 24)
(define bullet-hang 18)
(define number-hang 24)      ; room for two digits and a period
(define (paragraph-source properties #:zoom [zoom 1])
  (keyed-source (lambda (t from to) (paragraph-looks properties zoom t from to)) (cons 'properties properties)))
(define (paragraph-looks properties zoom t from to)
  (define d (rich-text t properties))
  (for*/list ([p (in-list (text-paragraphs d from to))]
              #:unless (memq (text-paragraph-ends p) '(row table))
              [said (in-value (text-paragraph-attributes p))]
              #:unless (hash-empty? said))
    (define level (hash-ref said 'list-level #f))
    (define item (and level (hash-ref (list-items d) (text-paragraph-break p) #f)))
    (define marker (and item (not (equal? (list-item-label item) "")) (list-item-label item)))
    (define hang (cond [(not marker) 0] [(list-item-number item) number-hang] [else bullet-hang]))
    (define start (hash-ref said 'indent-start (if level (* list-step level) 0)))
    (define first-row (max (- start) (hash-ref said 'indent-first (- hang))))
    (define (size key) (* zoom (hash-ref said key 0)))
    (define (border key)
      (define b (hash-ref said key #f))
      (cond [(number? b) (* zoom b)] [(not b) #f] [(color/c (cadr b)) (list (* zoom (car b)) (cadr b))] [else (* zoom (car b))]))
    (define borders (map border '(border-top border-end border-bottom border-start)))
    (define background (hash-ref said 'background #f))
    (line-decoration (text-paragraph-from p)
                     ;; the space is what stands between a number that is wider than its room and the text
                     #:prefix (cond [(not marker) (* zoom (max 0 first-row))] [(list-item-number item) (string-append marker " ")] [else marker])
                     #:wrap-prefix (* zoom (max 0 (- first-row)))
                     #:prefix-style (if marker (heading-style properties t p) 'dim)
                     #:indent-start (* zoom (+ start (min 0 first-row))) #:indent-end (size 'indent-end)
                     #:align (hash-ref said 'align 'start)
                     #:space-before (size 'space-before) #:space-after (size 'space-after)
                     #:line-spacing (hash-ref said 'line-spacing #f)
                     #:tab-stops (for/list ([stop (in-list (hash-ref said 'tab-stops '()))]) (cons (* zoom (car stop)) (cdr stop)))
                     #:borders (and (ormap values borders) borders)
                     #:background (and (or (symbol? background) (color/c background)) background))))
(define (heading-style properties t p)
  (define at (text-paragraph-from p))
  (define level (and (< at (rope-length t)) (hash-ref (property-set-at properties at) 'heading #f)))
  (if (styled-text-property? 'heading level) (property-style 'heading level) plain-text-style))
