#lang racket/base
;; A file of the manual as a subsection (rally #370):
;;
;;   @include-subsection["motion.scrbl"]
;;
;; include-section always adds to the document's top level: after an @subsection it ends the section around that, and the
;; next @subsection has no section to be in, which Scribble refuses when the manual is run. This gives the file's parts as
;; if they were written here, its title as an @subsection and its sections one level below.
(require (for-syntax racket/base) racket/list scribble/core scribble/decode)
(provide include-subsection)

(define-syntax (include-subsection stx)
  (syntax-case stx ()
    [(_ file)
     (with-syntax ([(its-doc) (generate-temporaries '(doc))])
       #'(begin (require (only-in file [doc its-doc]))
                (splice (part->content its-doc 1))))]))

;; depth: an @section's is 0
(define (part->content p depth)
  (define tags (part-tags p))
  ;; the title's own entry in the index is made again, from the title
  (define (title-entry? e) (and (index-element? e) (pair? tags) (equal? (index-element-tag e) (first tags))))
  (append (list (part-start depth (part-tag-prefix p) tags (part-style p) (part-title-content p)))
          (map part-collect-decl (filter (lambda (e) (not (title-entry? e))) (part-to-collect p)))
          (part-blocks p)
          (append-map (lambda (q) (part->content q (add1 depth))) (part-parts p))))
