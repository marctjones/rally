#lang racket/base
;; The little language of a card's buttons, after HyperTalk. A script is text that a person can read and change:
;;
;;   write line "Call {name} tomorrow"       writes a line, which files itself
;;   set status to "Closed"                  changes a field of this card
;;   go to card "Dana Reyes"                 or: go back, go next, go to day today
;;   show message "Done with {name}"
;;
;; {name}, or any other field in braces, is what this card has there. A line that begins with -- is a remark.
;; A script can do these four things and no others, so it can be read before it runs and there is nothing to be afraid of in it.
(require racket/contract/base racket/match racket/string)
(provide (contract-out [struct problem ([line exact-positive-integer?] [what string?])]
                       [parse-script (-> string? (or/c problem? (listof list?)))]
                       [fill-in (-> string? (-> symbol? string?) string?)]))
(struct problem (line what) #:transparent)

(define (parse-script text)
  (let/ec return
    (for/list ([l (in-list (regexp-split #rx"\n" text))] [n (in-naturals 1)]
               #:do [(define s (string-trim l))]
               #:unless (or (string=? s "") (string-prefix? s "--")))
      (match s
        [(pregexp #px"^write line \"([^\"]*)\"$" (list _ t)) (list 'write t)]
        [(pregexp #px"^set ([a-z]+) to \"([^\"]*)\"$" (list _ f t)) (list 'set (string->symbol f) t)]
        [(pregexp #px"^go to card \"([^\"]*)\"$" (list _ t)) (list 'card t)]
        [(pregexp #px"^go to day (.+)$" (list _ t)) (list 'day t)]
        [(pregexp #px"^go (back|next)$" (list _ w)) (list 'go (string->symbol w))]
        [(pregexp #px"^show message \"([^\"]*)\"$" (list _ t)) (list 'message t)]
        [_ (return (problem n (format "“~a” is not something a button can do." s)))]))))

(define (fill-in text field) (regexp-replace* #px"\\{([a-z]+)\\}" text (lambda (_ name) (field (string->symbol name)))))
