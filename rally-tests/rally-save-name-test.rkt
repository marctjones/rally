#lang racket/base
;; The ending a saved file gets (host/native/save-name.rkt, #620).
(require rackunit "../rally/private/host/native/save-name.rkt")

(define word '(("Word" ("*.docx")) ("Text" ("*.txt" "*.TEXT")) ("All files" ("*.*"))))

(test-case "the ending is the offered name's, else the first a filter has"
  (for ([given (in-list '(("a.md" . "md") ("a.b.tar" . "tar") ("Untitled" . "docx") (#f . "docx") (".profile" . "docx") ("Dr. No" . "docx")))])
    (check-equal? (save-ending (car given) word) (cdr given)))
  (check-equal? (save-ending #f '(("All files" ("*")) ("Pictures" ("a*.png" "*.jpg")))) "jpg")
  (check-equal? (save-ending #f '(("Archives" ("*.tar.gz")))) "tar.gz")
  (check-false (save-ending "Makefile" '()))
  (check-false (save-ending "Makefile" '(("All files" ("*" "*.*"))))))

(test-case "the dialog begins with the filter that has it"
  (check-equal? (filter-with-ending "txt" word) 1)
  (check-equal? (filter-with-ending "text" word) 1)
  (check-false (filter-with-ending "md" word))
  (check-false (filter-with-ending #f word)))

(test-case "it is added to a name without one, and to no other"
  (define (named typed [offered "a.docx"]) (let ([p (with-ending (string->path typed) offered word)]) (and p (path->string p))))
  (check-equal? (named "Report") "Report.docx")
  (check-equal? (named "Mr. Smith") "Mr. Smith.docx")
  (check-equal? (named "Report.") "Report.docx")
  (check-equal? (with-ending (build-path "folder.d" "Report") #f word) (build-path "folder.d" "Report.docx"))
  (for ([typed (in-list '("Report.docx" "Report.md" ".profile"))]) (check-false (named typed) typed))
  (check-false (with-ending (string->path "Makefile") "Makefile" '()))
  (unless (eq? (system-type) 'windows)
    (check-false (named "/run/user/1000/doc/3f2a/Report"))))
