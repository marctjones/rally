#lang racket/base
;; Rally's public surface (rally #29): rally-tools/surface.rktd lists every public name, and what it does not list is
;; internal. No public name means two things.
(require rackunit racket/list racket/file "../rally-tools/surface.rkt")

(define t (read-table))
(define-values (publics problems) (surface t))

(test-case "the table fits the modules: every name it lists is there, and none means two things"
  (check-equal? problems '()))

(test-case "a name with two meanings is seen: were the text model's rope? named text?, it would meet the label's"
  (define-values (ps problems) (surface (table-with-rename t "rally/private/base/text-lib.rkt" 'rope? 'text?)))
  (check-equal? (length problems) 1)
  (check-regexp-match #rx"^text[?] means 2 things" (car problems)))

(test-case "a name is in a public module once, and with one status"
  (check-false (check-duplicates publics #:key (lambda (p) (cons (public-facade p) (public-name p)))))
  (for ([group (in-list (group-by public-name publics))])
    (check-equal? (length (remove-duplicates (map public-status group))) 1 (format "~a" (public-name (car group))))))

(test-case "the public modules, once written, are what the table gives today"
  (for ([f (in-list (facade-names t))])
    (check-equal? (file->string (build-path rally-root (facade-file t f))) (facade-source t publics f)
                  (format "~a is out of date: run racket rally-tools/surface.rkt facades" f))))
