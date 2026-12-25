#lang racket/base
;; Styled text to and from what other programs copy: html.rkt and rtf.rkt, loaded when a text is first read or written so. They are the
;; largest part of the model after its history, and a program that copies no styled text, or hasn't yet, does without (rally #367).
(require racket/lazy-require)
(provide html->styled-text styled-text->html rtf->styled-text styled-text->rtf)

;; read-html and read-rtf take no keywords: a function with keywords is syntax, and asking for one by name would load Racket's expander
(lazy-require ["html.rkt" (read-html styled-text->html)]
              ["rtf.rkt" (read-rtf styled-text->rtf)])
(define (html->styled-text s #:rich? [rich? #f]) (read-html s rich?))
(define (rtf->styled-text s #:rich? [rich? #f]) (read-rtf s rich?))

;; so that `raco make` of a program compiles them too (#506)
(module compiled-too racket/base
  (require (for-label (only-in "html.rkt") (only-in "rtf.rkt"))))
