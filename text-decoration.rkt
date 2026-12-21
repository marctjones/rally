#lang racket/base
;; What a decoration of a text may say (layer 0; design section 11, C2, #148). A decoration is the text package's
;; (rally-text's decoration: a range, or a position, that moves with every edit); this module gives the values one
;; carries, under contract, and a constructor for each kind. A text view reads them; nothing here draws.
;;
;;   (style-range from to style #:priority 0)       a named style or a text-style over a range
;;   (hide-range from to)                           the range is not shown: a fold
;;   (replace-range from to "…" #:style 'dim)       the range is shown as other text
;;   (virtual-text pos ": int" #:style 'hint)       text that is not in the text: an inlay hint
;;   (line-decoration pos #:prefix #:wrap-prefix #:gutter #:style)   for the line that holds pos
;;   (gutter-mark 'numbers "12")                    what a line shows in one column of the gutter
;;
;; A view takes them in decoration sets, or as a source: a procedure (text from to) -> decorations, asked only about
;; the lines in view, for what follows from the text itself (line-number-source).
(require racket/contract/base racket/string "text-lib.rkt" "text-style.rkt")
(define shown/c (flat-named-contract 'text-without-line-breaks
                                     (lambda (s) (and (string? s) (not (regexp-match? #rx"[\r\n\u2028\u2029]" s))))))
(define style/c (or/c symbol? text-style?))
(define position/c exact-nonnegative-integer?)
(define source/c (or/c decoration-set? (procedure-arity-includes/c 3)))
(provide
 (contract-out
  [struct styled ([style style/c] [priority real?])]
  [struct shown-as ([text shown/c] [style (or/c #f style/c)])]
  [struct line-look ([prefix (or/c shown/c (>=/c 0))] [wrap-prefix (or/c shown/c (>=/c 0))] [gutter (listof gutter-mark?)]
                     [style (or/c #f style/c)])]
  [struct mark ([column symbol?] [text shown/c] [style (or/c #f style/c)])]
  [rename mark? gutter-mark? (-> any/c boolean?)]
  [gutter-mark (->* (symbol? shown/c) (#:style (or/c #f style/c)) mark?)]
  [style-range (->* (position/c position/c style/c) (#:priority real?) decoration?)]
  [hide-range (-> position/c position/c decoration?)]
  [replace-range (->* (position/c position/c shown/c) (#:style (or/c #f style/c)) decoration?)]
  [virtual-text (->* (position/c shown/c) (#:style (or/c #f style/c) #:joins (or/c 'before 'after)) decoration?)]
  [line-decoration (->* (position/c) (#:prefix (or/c shown/c (>=/c 0)) #:wrap-prefix (or/c shown/c (>=/c 0))
                                      #:gutter (listof mark?) #:style (or/c #f style/c))
                        decoration?)]
  [line-number-source (->* () (#:column symbol? #:style style/c) source/c)]
  [decoration-source/c contract?]))
(define decoration-source/c source/c)

(struct styled (style priority) #:transparent)
(struct shown-as (text style) #:transparent)
(struct line-look (prefix wrap-prefix gutter style) #:transparent)
(struct mark (column text style) #:transparent)
(define gutter-mark? mark?)
(define (gutter-mark column text #:style [style #f]) (mark column text style))

(define (style-range from to style #:priority [priority 0]) (decoration-mark from to (styled style priority)))
(define (hide-range from to) (decoration-replace from to #f))
(define (replace-range from to text #:style [style #f]) (decoration-replace from to (shown-as text style)))
;; joins: the character it belongs to, the one before pos or the one after. It stays with that one when text is typed
;; between them.
(define (virtual-text pos text #:style [style #f] #:joins [joins 'before])
  (decoration-widget pos (shown-as text style) #:side joins))
(define (line-decoration pos #:prefix [prefix 0] #:wrap-prefix [wrap-prefix 0] #:gutter [gutter '()] #:style [style #f])
  (decoration-line pos (line-look prefix wrap-prefix gutter style)))

(define ((line-number-source #:column [column 'numbers] #:style [style 'line-number]) t from to)
  (for/list ([n (in-range (text-offset->line t from) (add1 (text-offset->line t to)))])
    (line-decoration (text-line->offset t n) #:gutter (list (gutter-mark column (number->string n) #:style style)))))
