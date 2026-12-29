#lang racket/base
;; What a paragraph is between text-layout.rkt, which lays it out, and a drawing backend, which shapes it (layer 0;
;; docs/DESIGN.md §6 "Text layout"): the runs that go in, the lines and clusters that come out, and the shaped text a
;; display list holds. Immutable data; a program gets the first three from text-layout.rkt.
;;
;;   (styled-run text font ink #:underline? #f)   a piece of the paragraph
;;   (make-box-run font ink width ascent descent) room for something else
;;   (make-layout-line from to x top width height baseline clusters), (cluster from to x w rtl?)
;;   (shaped-text runs width direction indent justify? engine handle)
(require "../base/contract.rkt" racket/promise "color.rkt" "font.rkt")
(define paragraph/c (flat-named-contract 'text-without-line-breaks
                                         (lambda (s) (and (string? s) (not (for/or ([c (in-string s)]) (memv c '(#\newline #\return #\u2028 #\u2029))))))))
(provide
 (struct-out cluster)   ; checks its fields itself: a paragraph has one for each character
 struct:layout-line
 (contract-out
  [rename make-styled-run styled-run (->* (paragraph/c font? color/c) (#:underline? boolean?) styled-run?)]
  [styled-run? (-> any/c boolean?)]
  [styled-run-text (-> styled-run? paragraph/c)]
  [styled-run-font (-> styled-run? font?)]
  [styled-run-ink (-> styled-run? (or/c #f color/c))]
  [styled-run-underline? (-> styled-run? boolean?)]
  [run-in-ink (-> styled-run? (or/c #f color/c) styled-run?)]
  [box-run? (-> any/c boolean?)]
  [make-box-run (->i ([font font?] [ink color/c] [width (>=/c 0)] [ascent real?] [descent (ascent) (>=/c (- ascent))]) [r box-run?])]
  [box-run-width (-> box-run? (>=/c 0))]
  [box-run-ascent (-> box-run? real?)]
  [box-run-descent (-> box-run? real?)]
  [layout-line? (-> any/c boolean?)]
  [make-layout-line (-> exact-nonnegative-integer? exact-nonnegative-integer? real? real? (>=/c 0) (>=/c 0) real?
                        (or/c vector? (promise/c vector?)) layout-line?)]
  [layout-line-from (-> layout-line? exact-nonnegative-integer?)]
  [layout-line-to (-> layout-line? exact-nonnegative-integer?)]
  [layout-line-x (-> layout-line? real?)]
  [layout-line-top (-> layout-line? real?)]
  [layout-line-width (-> layout-line? (>=/c 0))]
  [layout-line-height (-> layout-line? (>=/c 0))]
  [layout-line-baseline (-> layout-line? real?)]
  [layout-line-clusters (-> layout-line? vector?)]
  [struct shaped-text ([runs (listof styled-run?)] [width (or/c #f real?)] [direction symbol?] [indent real?] [justify? boolean?] [engine symbol?] [handle any/c])]
  [shaped-text-source (-> shaped-text? list?)]))

;; ink: a color, or #f in the runs a backend is given that share one: each drawing names it.
(struct styled-run (text font ink underline?) #:transparent)
(define (make-styled-run text font ink #:underline? [underline? #f]) (styled-run text font ink underline?))
;; A run that is room for something else, an image or an element: one character, U+FFFC, that takes this much place and
;; draws nothing. Its font and ink are those of the text around it.
(struct box-run styled-run (width ascent descent) #:transparent)
(define (make-box-run font ink width ascent descent) (box-run "\uFFFC" font ink #f width ascent descent))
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
;; x: where the line's text starts. clusters: a vector in the order they are drawn, left to right, or a promise of one:
;; a label is measured and drawn without them, and reading them costs as much again as the shaping (#173).
(struct layout-line (from to x top width height baseline clusters*) #:constructor-name make-layout-line #:omit-define-syntaxes)
(define (layout-line-clusters ln) (let ([c (layout-line-clusters* ln)]) (if (procedure? c) (c) (force c))))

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
