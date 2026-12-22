#lang racket/base
;; A paste for an element that edits text. It does not wait for the clipboard: a system may give its
;; text only later (rally #61).
(require racket/contract/base "element.rkt" "../input.rkt")
;; (paste-clipboard! el insert!) calls (insert! text) with the clipboard's text, at once or once the
;; system answers, unless it has none or el has left its tree by then. insert! edits what is there when
;; the answer comes, which may be after later keys.
(provide (contract-out [paste-clipboard! (-> element? (-> string? any) void?)]))

(define (paste-clipboard! el insert!)
  (define root (element-root el))
  (call-with-clipboard-text
   (lambda (s)
     (when (and s (positive? (string-length s)) (eq? (element-root el) root))
       (insert! s))))
  (void))
