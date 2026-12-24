#lang racket/base
;; An example that is shown with the code that makes it: what is read is what runs.
;;
;;   (define panel (example (define n (signal 0)) (text (signal-map number->string n))))
;;   ((example-make panel))     the element, a new one each time
;;   (example-code panel)       "(define n (signal 0))\n(text (signal-map number->string n))"
(require racket/contract/base (for-syntax racket/base racket/file racket/list racket/string))
(provide example (contract-out [example? (-> any/c boolean?)] [example-make (-> example? (-> any))] [example-code (-> example? string?)]))

(struct example* (make code))
(define example? example*?)
(define example-make example*-make)
(define example-code example*-code)

;; A macro because the code is the text between the parentheses, comments and line breaks included, read from the file as it is
;; compiled.
(define-syntax (example stx)
  (syntax-case stx ()
    [(_ body0 body ...)
     (let* ([forms (syntax->list #'(body0 body ...))]
            [from (sub1 (syntax-position (first forms)))]
            [end (let ([s (last forms)]) (+ (sub1 (syntax-position s)) (syntax-span s)))]
            [indent (syntax-column (first forms))]
            [lines (string-split (substring (file->string (syntax-source stx)) from end) "\n" #:trim? #f)]
            ;; the first line starts at its form; the others lose the indentation it had
            [flush (lambda (l) (regexp-replace (pregexp (format "^ {0,~a}" indent)) l ""))])
       (with-syntax ([code (string-join (cons (first lines) (map flush (rest lines))) "\n")])
         #'(example* (lambda () body0 body ...) code)))]))
