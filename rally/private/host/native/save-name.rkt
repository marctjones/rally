#lang racket/base
;; The ending of a file that is saved, when the person typed a name without one (layer 3; rally #620). It is that of the name
;; the dialog offered, else that of the first pattern of the filters, as "docx" of "*.docx".
;;
;;   (save-ending name filters) -> without its dot, or #f when neither has one
;;   (filter-with-ending ending filters) -> the 0-based index of the filter whose patterns have it, or #f
;;   (with-ending path name filters) -> path with the ending, or #f when it stays as it is: it has an ending or begins with a
;;       dot, or there is none to add. So does a path in the folder where a sandboxed program on Linux is lent the one file
;;       that the person named
(require racket/contract/base racket/list racket/string)
(define filters/c (listof (list/c string? (listof string?))))
(provide
 (contract-out
  [save-ending (-> (or/c #f string?) filters/c (or/c #f string?))]
  [filter-with-ending (-> (or/c #f string?) filters/c (or/c #f exact-nonnegative-integer?))]
  [with-ending (-> path? (or/c #f string?) filters/c (or/c #f path?))]))

(define (ending-of name)
  (define m (regexp-match #px"^.+\\.([^.\\s/\\\\]+)$" name))
  (and m (second m)))
(define (pattern-ending glob)
  (define m (regexp-match #px"^\\*\\.([^*?]+)$" glob))
  (and m (second m)))

(define (save-ending name filters)
  (or (and name (ending-of name)) (for*/first ([f (in-list filters)] [glob (in-list (second f))] #:when (pattern-ending glob)) (pattern-ending glob))))

(define (filter-with-ending ending filters)
  (and ending
       (index-where filters (lambda (f) (for/or ([glob (in-list (second f))]) (string-ci=? (or (pattern-ending glob) "") ending))))))

(define (with-ending path name filters)
  (define-values (folder file _directory?) (split-path path))
  (define ending (save-ending name filters))
  (and ending (path? file)
       (let ([typed (path->string file)])
         (and (not (ending-of typed)) (not (string-prefix? typed "."))
              (not (regexp-match? #px"^/run/(user/[0-9]+|flatpak)/doc/" (path->string path)))
              (let ([named (string-append (string-trim typed "." #:left? #f #:repeat? #t) "." ending)])
                (if (path? folder) (build-path folder named) (string->path named)))))))
