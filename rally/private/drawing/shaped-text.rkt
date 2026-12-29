#lang racket/base
;; What a paragraph is between text-layout.rkt, which lays it out, and a drawing backend, which shapes it (layer 0;
;; docs/DESIGN.md §6 "Text layout"): the runs that go in, the lines and clusters that come out, and the shaped text a
;; display list holds. Immutable data; a program gets the first three from text-layout.rkt.
;;
;;   (styled-run text font ink #:underline #f #:underline-ink #f #:strike? #f #:baseline 'normal)   a piece of the paragraph
;;   (run-with-text run text font)                the same run with other text, in that font
;;   (styled-run-place run)                       how large its font is drawn, and how far above the baseline
;;   (make-box-run font ink width ascent descent) room for something else
;;   (make-layout-line from to x top width height baseline clusters), (cluster from to x w rtl?)
;;   (held-weakly read #:lately? [lately? #f])   a function that reads a vector once for as long as anything holds it, or with lately? it was asked for lately
;;   (shaped-text runs width direction indent justify? engine handle)
(require "../base/contract.rkt" "color.rkt" "font.rkt")
(define paragraph/c (flat-named-contract 'text-without-line-breaks
                                         (lambda (s) (and (string? s) (not (for/or ([c (in-string s)]) (memv c '(#\newline #\return #\u2028 #\u2029))))))))
(define underline/c (or/c #f 'line 'wavy))
(define baseline/c (or/c 'normal 'raised 'lowered rational?))
(provide
 (struct-out cluster)   ; checks its fields itself: a paragraph has one for each character
 struct:layout-line
 (contract-out
  [rename make-styled-run styled-run (->* (paragraph/c font? color/c)
                                               (#:underline? boolean? #:underline underline/c #:underline-ink (or/c #f color/c) #:strike? boolean? #:baseline baseline/c)
                                               styled-run?)]
  [styled-run? (-> any/c boolean?)]
  [styled-run-text (-> styled-run? paragraph/c)]
  [styled-run-font (-> styled-run? font?)]
  [styled-run-ink (-> styled-run? (or/c #f color/c))]
  [styled-run-underline (-> styled-run? underline/c)]
  [styled-run-underline? (-> styled-run? boolean?)]
  [styled-run-underline-ink (-> styled-run? (or/c #f color/c))]
  [styled-run-strike? (-> styled-run? boolean?)]
  [styled-run-baseline (-> styled-run? baseline/c)]
  [styled-run-place (-> styled-run? (values real? real?))]
  [run-with-text (-> styled-run? paragraph/c font? styled-run?)]
  [run-in-ink (-> styled-run? (or/c #f color/c) styled-run?)]
  [box-run? (-> any/c boolean?)]
  [make-box-run (->i ([font font?] [ink color/c] [width (>=/c 0)] [ascent real?] [descent (ascent) (>=/c (- ascent))]) [r box-run?])]
  [box-run-width (-> box-run? (>=/c 0))]
  [box-run-ascent (-> box-run? real?)]
  [box-run-descent (-> box-run? real?)]
  [layout-line? (-> any/c boolean?)]
  [make-layout-line (-> exact-nonnegative-integer? exact-nonnegative-integer? real? real? (>=/c 0) (>=/c 0) real?
                        (or/c vector? (-> vector?)) layout-line?)]
  [layout-line-from (-> layout-line? exact-nonnegative-integer?)]
  [layout-line-to (-> layout-line? exact-nonnegative-integer?)]
  [layout-line-x (-> layout-line? real?)]
  [layout-line-top (-> layout-line? real?)]
  [layout-line-width (-> layout-line? (>=/c 0))]
  [layout-line-height (-> layout-line? (>=/c 0))]
  [layout-line-baseline (-> layout-line? real?)]
  [layout-line-clusters (-> layout-line? vector?)]
  [held-weakly (->* ((-> vector?)) (#:lately? boolean?) (-> vector?))]
  [struct shaped-text ([runs (listof styled-run?)] [width (or/c #f real?)] [direction symbol?] [indent real?] [justify? boolean?] [engine symbol?] [handle any/c])]
  [shaped-text-source (-> shaped-text? list?)]))

;; ink: a color, or #f in the runs a backend is given that share one: each drawing names it.
;; underline: #f, 'line or 'wavy, in underline-ink or, when that is #f, in the run's own. baseline: 'normal, 'raised or 'lowered, which
;; are smaller too, or how far above the baseline the run stands, in units.
(struct styled-run (text font ink underline underline-ink strike? baseline) #:transparent)
(define (make-styled-run text font ink #:underline? [underline? #f] #:underline [underline (and underline? 'line)] #:underline-ink [underline-ink #f]
                         #:strike? [strike? #f] #:baseline [baseline 'normal])
  (styled-run text font ink underline underline-ink strike? baseline))
(define (styled-run-underline? r) (and (styled-run-underline r) #t))
;; A raised run reaches no higher than the text beside it in most fonts, so that it makes no line higher; a lowered one reaches a little lower.
(define small 5/8)
(define raise 3/10) (define lower 3/20)     ; of the size of the text beside it
(define (styled-run-place r)
  (define size (font-size (styled-run-font r)))
  (case (styled-run-baseline r)
    [(normal) (values size 0)]
    [(raised) (values (* small size) (* raise size))]
    [(lowered) (values (* small size) (- (* lower size)))]
    [else (values size (styled-run-baseline r))]))
(define (run-with-text r text font) (struct-copy styled-run r [text text] [font font]))
;; A run that is room for something else, an image or an element: one character, U+FFFC, that takes this much place and
;; draws nothing. Its font and ink are those of the text around it.
(struct box-run styled-run (width ascent descent) #:transparent)
(define (make-box-run font ink width ascent descent) (box-run "\uFFFC" font ink #f #f #f 'normal width ascent descent))
(define (run-in-ink r ink)
  (if (box-run? r)
      (make-box-run (styled-run-font r) ink (box-run-width r) (box-run-ascent r) (box-run-descent r))
      (struct-copy styled-run r [ink ink])))

;; One character as the reader sees it (a grapheme cluster), at x from the paragraph's left edge.
(struct cluster (from to x w rtl?) #:transparent
  #:guard (lambda (from to x w rtl? who)
            (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to) (real? x) (real? w) (>= w 0) (boolean? rtl?))
              (raise-argument-error who "two positions, a real x, a width of 0 or more and a boolean" (list from to x w rtl?)))
            (values from to x w rtl?)))
;; x: where the line's text starts. clusters: a vector in the order they are drawn, left to right, or a function that reads one:
;; a label is measured and drawn without them, and reading them costs as much again as the shaping (#173).
(struct layout-line (from to x top width height baseline clusters*) #:constructor-name make-layout-line #:omit-define-syntaxes)
(define (layout-line-clusters ln)
  (define clusters (layout-line-clusters* ln))
  (if (procedure? clusters) (clusters) clusters))
;; read, but what it read last is given again while something still holds it. For clusters: a struct and three numbers for each letter, in every
;; layout that a cache keeps, came to 24 MB after a few thousand keys, and only the text that has the caret or the pointer is asked for them.
;; lately?: the vectors asked for lately are held here, or every key would read the rows in sight again: those of the last most-held items, and those of as
;; many before them. That is some 2 MB at most, or two vectors that are longer.
(define most-held 10000)
(define lately '()) (define before '())     ; lists of vectors
(define count 0)                            ; the items in lately, and one for each vector
(define turn 0)                             ; how often before was let go of: a reader puts its vector in lately once a turn
(define (hold! v)
  (when (> count most-held)
    (set! before lately) (set! lately '()) (set! count 0) (set! turn (add1 turn)))
  (set! lately (cons v lately))
  (set! count (+ count 1 (vector-length v))))
(define (held-weakly read #:lately? [lately? #f])
  (define held (make-weak-box #f))
  (define put #f)     ; the turn it was last held in
  (lambda ()
    (define v (or (weak-box-value held)
                  (let ([v (read)]) (set! held (make-weak-box v)) (set! put #f) v)))
    (unless (or (not lately?) (eqv? put turn)) (hold! v) (set! put turn))
    v))

;; Text a backend has shaped. runs, width, direction, indent, justify?: what it was made from. engine: the backend's name; only it
;; can draw the handle. Two are equal when one backend made them from equal things, so display lists are compared without a
;; look at the handle. A run whose ink is #f takes the ink of the drawing: one shaped text serves a label in every colour.
(struct shaped-text (runs width direction indent justify? engine handle)
  #:property prop:equal+hash
  (list (lambda (a b same?) (same? (shaped-text-source a) (shaped-text-source b)))
        (lambda (t hash-of) (hash-of (shaped-text-source t)))
        (lambda (t hash-of) (hash-of (cdr (shaped-text-source t))))))
(define (shaped-text-source t)
  (list (shaped-text-runs t) (shaped-text-width t) (shaped-text-direction t) (shaped-text-indent t) (shaped-text-justify? t) (shaped-text-engine t)))
