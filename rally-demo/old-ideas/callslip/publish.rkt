#lang racket/base
;; Puts a text on a site as the next version of its path, with the fields that a program can fill in.
(require racket/contract/base racket/list racket/string "item.rkt" "library.rkt" "sign.rkt")
(provide
 (contract-out
  [put (->* (library? secret? path/c string? string? string? string? #:date string? #:author string? #:license string?)      ; type title abstract body
            (#:origin string? #:usage string? #:readers (or/c #f string?) #:source (or/c #f string?) #:correction (or/c #f string?) #:more (listof (cons/c string? string?)))
            library?)]
  [menu-of (->* () #:rest (listof (or/c path/c (listof path/c) (cons/c 'note string?) (cons/c 'head string?) (cons/c 'out string?))) string?)]
  [record-of (->* () #:rest (listof (list/c string? string? string?)) string?)]))

(define (put lib secret path type title abstract body #:date date #:author author #:license license #:origin [origin "operator"] #:usage [usage "train-ai=n, search=y"]
             #:readers [readers #f] #:source [source #f] #:correction [correction #f] #:more [more '()])
  (define before (library-newest lib path))
  (define (maybe name v) (if v (list (cons name v)) '()))
  (publish lib secret
           (write-item (append (list (cons "Item" (string-append (library-site lib) path)) (cons "Version" (number->string (if before (add1 (item-version (edition-item before))) 1))))
                               (maybe "Previous" (and before (item-digest (edition-item before))))
                               (list (cons "Date" date) (cons "Type" type) (cons "Title" title) (cons "Abstract" abstract) (cons "Author" author) (cons "Origin" origin)
                                     (cons "License" license) (cons "Usage" usage) (cons "State" "current"))
                               (maybe "Readers" readers) (maybe "Source" source) (maybe "Correction" correction) more)
                       (if (string-suffix? body "\n") body (string-append body "\n")))))
(define (menu-of . lines)
  (string-append* (for/list ([l (in-list lines)])
    (cond [(string? l) (format "=> ~a\n" l)] [(or (null? l) (string? (car l))) (string-append* (map (lambda (p) (format "=> ~a\n" p)) l))]
          [else (case (car l) [(note) (format "~a\n" (cdr l))] [(head) (format "# ~a\n" (cdr l))] [else (format "=> ~a\n" (cdr l))])]))))
(define (record-of . lines) (string-append* (for/list ([l (in-list lines)]) (format "~a (~a): ~a\n" (first l) (second l) (third l)))))
