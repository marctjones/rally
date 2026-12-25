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
;;                        #:indent-start #:indent-end)   for the line that holds pos; of a line longer than a piece of text-flow.rkt, all of it has the look only when pos is its start
;;   (gutter-mark 'numbers "12")                    what a line shows in one column of the gutter
;;
;;   (styled-text-source properties)      shows a property set's bold, italic, links and so on (rally-text's styled-text.rkt)
;;   (paragraph-source properties)        shows what a rich text's line breaks say of its paragraphs (rally #363)
;;
;; A view takes them in decoration sets, or as a source: a procedure (text from to) -> decorations, asked only about
;; the lines in view, for what follows from the text itself (line-number-source, and search-source, which marks what a
;; search finds).
(require racket/contract/base "../drawing/picture.rkt" "element.rkt" "../base/text-lib.rkt" "../drawing/text-style.rkt"
         (only-in "../base/rich-text.rkt" rich-text text-paragraphs text-paragraph-from text-paragraph-ends text-paragraph-attributes))
(define shown/c (flat-named-contract 'text-without-line-breaks
                                     (lambda (s) (and (string? s) (not (regexp-match? #rx"[\r\n\u2028\u2029]" s))))))
(define content/c (or/c shown/c (lambda (v) (or (inline-image? v) (inline-view? v)))))
(define style/c (or/c symbol? text-style?))
(define position/c exact-nonnegative-integer?)
(define align/c (or/c 'start 'center 'end 'justify))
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
  [struct shown-as ([content content/c] [style (or/c #f style/c)])]
  [struct line-look ([prefix (or/c shown/c (>=/c 0))] [wrap-prefix (or/c shown/c (>=/c 0))] [gutter (listof gutter-mark?)]
                     [style (or/c #f style/c)] [align align/c] [space-before (>=/c 0)] [space-after (>=/c 0)]
                     [indent-start (>=/c 0)] [indent-end (>=/c 0)])]
  [gutter-mark? (-> any/c boolean?)]
  [gutter-mark-column (-> gutter-mark? symbol?)]
  [gutter-mark-text (-> gutter-mark? string?)]
  [gutter-mark-style (-> gutter-mark? (or/c #f style/c))]
  [gutter-mark (->* (symbol? shown/c) (#:style (or/c #f style/c)) gutter-mark?)]
  [style-range (->* (position/c position/c style/c) (#:priority real?) decoration?)]
  [hide-range (-> position/c position/c decoration?)]
  [replace-range (->* (position/c position/c content/c) (#:style (or/c #f style/c)) decoration?)]
  [virtual-text (->* (position/c content/c) (#:style (or/c #f style/c) #:joins (or/c 'before 'after)) decoration?)]
  [line-decoration (->* (position/c) (#:prefix (or/c shown/c (>=/c 0)) #:wrap-prefix (or/c shown/c (>=/c 0))
                                      #:gutter (listof gutter-mark?) #:style (or/c #f style/c)
                                      #:align align/c #:space-before (>=/c 0) #:space-after (>=/c 0)
                                      #:indent-start (>=/c 0) #:indent-end (>=/c 0))
                        decoration?)]
  [line-number-source (->* () (#:column symbol? #:style style/c) source/c)]
  [search-source (->* (text-search?) (#:style style/c #:priority real?) source/c)]
  [styled-text-source (-> property-set? source/c)]
  [paragraph-source (-> property-set? source/c)]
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
(struct line-look (prefix wrap-prefix gutter style align space-before space-after indent-start indent-end) #:transparent)
(struct gutter-mark (column text style) #:transparent #:constructor-name mark-of #:omit-define-syntaxes)
(define (gutter-mark column text #:style [style #f]) (mark-of column text style))

(define (style-range from to style #:priority [priority 0]) (decoration-mark from to (styled style priority)))
(define (hide-range from to) (decoration-replace from to #f))
(define (replace-range from to text #:style [style #f]) (decoration-replace from to (shown-as text style)))
;; joins: the character it belongs to, the one before pos or the one after. It stays with that one when text is typed
;; between them.
(define (virtual-text pos text #:style [style #f] #:joins [joins 'before])
  (decoration-widget pos (shown-as text style) #:side joins))
(define (line-decoration pos #:prefix [prefix 0] #:wrap-prefix [wrap-prefix 0] #:gutter [gutter '()] #:style [style #f]
                         #:align [align 'start] #:space-before [space-before 0] #:space-after [space-after 0]
                         #:indent-start [indent-start 0] #:indent-end [indent-end 0])
  (decoration-line pos (line-look prefix wrap-prefix gutter style align space-before space-after indent-start indent-end)))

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
;; they are shown. Their numbers are logical pixels, as a font's size is; a program that keeps points or a zoom of its own
;; gives a text whose numbers it has changed.
;;   'indent-first above 0 moves the first row in, and below 0 the others, inside 'indent-start.
;;   'list-level     a bullet that hangs out, a step further in for each level. An indent of the paragraph's own goes before
;;                   the level's. A prefix that a program's decoration gives the line, its number for one, takes the
;;                   bullet's place.
(define list-step 24)
(define list-hang 18)
(define (paragraph-source properties)
  (keyed-source (lambda (t from to) (paragraph-looks properties t from to)) (cons 'properties properties)))
(define (paragraph-looks properties t from to)
  (for*/list ([p (in-list (text-paragraphs (rich-text t properties) from to))]
              #:unless (memq (text-paragraph-ends p) '(row table))
              [said (in-value (text-paragraph-attributes p))]
              #:unless (hash-empty? said))
    (define level (hash-ref said 'list-level #f))
    (define start (hash-ref said 'indent-start (if level (* list-step level) 0)))
    (define first-row (max (- start) (hash-ref said 'indent-first (if level (- list-hang) 0))))
    (line-decoration (text-paragraph-from p)
                     #:prefix (if level "\u2022" (max 0 first-row)) #:wrap-prefix (max 0 (- first-row))
                     #:indent-start (+ start (min 0 first-row)) #:indent-end (hash-ref said 'indent-end 0)
                     #:align (hash-ref said 'align 'start)
                     #:space-before (hash-ref said 'space-before 0) #:space-after (hash-ref said 'space-after 0))))
