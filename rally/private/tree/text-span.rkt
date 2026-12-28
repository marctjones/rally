#lang racket/base
;; A label's content in several styles (layer 1; rally #345): what elements/text.rkt shows, as plain data.
;;
;;   (text (list "Read " (text-span "this" (text-style #:weight 'bold)) " in " (text-link "the manual" open-manual!) "."))
;;
;;   (text-span "this" style)       a stretch of it in a style: a text-style, or the name of one in the theme
;;   (text-link "the manual" run)   one that is pressed: run is an action (action.rkt) or a procedure of no arguments
;;   (text-content-string content)  the words alone
(require "../base/contract.rkt" racket/string "action.rkt" "../drawing/text-style.rkt" (only-in "property.rkt" takes/c))
(define style/c (or/c symbol? text-style?))
(define run/c (or/c action? (takes/c (-> any))))
(provide
 (contract-out
  [text-span (->* (string?) (style/c) text-span?)]
  [text-link (->* (string? run/c) (style/c) text-span?)]
  [text-span? (-> any/c boolean?)]
  [text-span-text (-> text-span? string?)]
  [text-span-style (-> text-span? style/c)]
  [text-span-action (-> text-span? (or/c #f run/c))]
  [text-content/c flat-contract?]
  [text-content-string (-> text-content/c string?)]))

(struct span (text style action) #:transparent #:reflection-name 'text-span)
(define (text-span text [style plain-text-style]) (span text style #f))
(define (text-link text run [style plain-text-style]) (span text style run))
(define text-span? span?)
(define text-span-text span-text)
(define text-span-style span-style)
(define text-span-action span-action)

(define text-content/c (flat-named-contract 'text-content/c (or/c string? text-span? (listof (or/c string? text-span?)))))
(define (text-content-string content)
  (cond [(string? content) content]
        [(text-span? content) (span-text content)]
        [else (string-append* (map text-content-string content))]))
