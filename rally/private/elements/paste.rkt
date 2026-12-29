#lang racket/base
;; A paste for an element that edits text. It does not wait for the clipboard: a system may give its
;; text only later (rally #61). Nor does it ask for that where the program's check says no (tree/paste-check.rkt).
(require "../base/contract.rkt" "../tree/element.rkt" "../mechanisms/input.rkt" (only-in "../tree/clipboard.rkt" request-clipboard clip-form/c) (only-in "../tree/paste-check.rkt" may-paste?) "../base/text-lib.rkt")
;; (paste-clipboard! el insert!) calls (insert! text) with the clipboard's text, at once or once the
;; system answers, unless it has none or el has left its tree by then. insert! edits what is there when
;; the answer comes, which may be after later keys.
;; (paste-styled-clipboard! el insert!) the same with a styled text, from HTML or RTF (rally #380), or with a string where
;; the clipboard has neither, or neither can be read. rich?: with tables and the attributes of paragraphs (rally #363).
;; (request-styled ask on-text) asks a clipboard, or what is dropped, in that way: (ask forms on-answer) is request-clipboard
;; or like it. on-text gets a styled text, a string or #f.
(provide (contract-out [paste-clipboard! (-> element? (-> string? any) void?)]
                       [paste-styled-clipboard! (->* (element? (-> (or/c string? styled-text?) any)) (#:rich? boolean?) void?)]
                       [request-styled (->* ((-> (listof clip-form/c) (-> (or/c #f clip-form/c) any/c any) any)
                                             (-> (or/c #f string? styled-text?) any))
                                            (#:rich? boolean?)
                                            any)]))

(define (paste-clipboard! el insert!) (paste! el (lambda (on-text) (request-clipboard '(text) (lambda (form s) (on-text s)))) insert!))
(define (paste-styled-clipboard! el insert! #:rich? [rich? #f])
  (paste! el (lambda (on-text) (request-styled request-clipboard on-text #:rich? rich?)) insert!))
(define (paste! el ask insert!)
  (define root (element-root el))
  (when (may-paste? el)
    (ask (lambda (text)
           (when (and text (not (equal? text "")) (eq? (element-root el) root))
             (insert! text)))))
  (void))

(define (request-styled ask on-text #:rich? [rich? #f])
  (let ask-for ([forms '(html rtf text)])
    (ask forms
         (lambda (form value)
           (define styled (case form [(html) (html->styled-text value #:rich? rich?)] [(rtf) (rtf->styled-text value #:rich? rich?)] [else #f]))
           (cond [(or (not form) (eq? form 'text)) (on-text value)]
                 [(and styled (not (string=? (styled-text-string styled) ""))) (on-text styled)]
                 [else (ask-for (cdr (memq form forms)))])))))
