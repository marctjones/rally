#lang racket/base
;; A fact that follows, as a text: the rule in words, and under it what the rule needed, down to what somebody wrote.
(require racket/contract/base racket/list racket/string file/sha1 "../rules/derive.rkt")
(provide (contract-out [reasons-text (-> derived? list? (-> list? string?) string? string?)]
                       [fact-key (-> list? string?)]))
;; say: a fact in words. written: what is said of a fact that no rule gave.
(define (reasons-text d f say written)
  (string-join
   (let loop ([f f] [deep 0])
     (define w (why d f))
     (define room (make-string (* 3 deep) #\space))
     (cons (string-append room (say f) (if w "" (format "   (~a)" written)))
           (if w (cons (format "~a   because: ~a" room (rule-words (reason-rule w))) (append-map (lambda (g) (loop g (add1 deep))) (reason-from w))) '())))
   "\n"))
;; A short name for a fact in an address, the same as long as the fact is
(define (fact-key f) (substring (sha1 (open-input-string (format "~s" f))) 0 16))
