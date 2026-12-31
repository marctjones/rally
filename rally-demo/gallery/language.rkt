#lang racket/base
;; The gallery's page of the language for interfaces (docs/LANGUAGE.md, rally #597): a part written in it, beside its text in both notations
(require racket/contract/base racket/file racket/runtime-path "page.rkt" "language-loan.rkt" (prefix-in matters: (only-in "../language/matters.rkt" open-main-window)) "../../rally/main.rkt" (only-in "../../rally/editor.rkt" text-view text-document text-style))
(provide (contract-out [language-pages (listof page?)]))
(define-runtime-path racket-text "language-loan.rkt")
(define-runtime-path matters-text "../language/matters.rkt")
(define-runtime-path rhombus-text "../rhombus/loan.rhm")

(define code-font (text-style #:family 'code #:size 6/7))
(define (code file name) (text-view (text-document (file->string file)) #:name name #:read-only? #t #:font code-font #:grow 1))
(define (view)
  (column #:gap 10 #:grow 1 #:padding 4
    (text "A program keeps state and says what is shown for it. Fields write to their state, and what reads it follows." #:style-class 'secondary)
    (row #:gap 16 #:grow 1
      (column #:width 230 (loan))
      (tabs #:name "Notation" #:grow 1
        (list (tab 'rally "#lang rally" (code racket-text "The program in s-expressions"))
              (tab 'rhombus "#lang rally/rhombus" (code rhombus-text "The program in Rhombus's notation"))
              (tab 'files "With undo and files"
                   (column #:gap 8 #:grow 1
                     (row #:gap 10 #:align 'center
                       (button "Open this program" #:key 'open #:action matters:open-main-window)
                       (text "What is kept has undo and is saved. A command is in the menus." #:style-class 'secondary))
                     (code matters-text "A whole application"))))))))

(define language-pages
  (list
   (page 'language "The language" #:icon 'document
         #:about "Windows described in a language of their own, in two notations, and a whole application in it."
         #:view view
         #:checks
         (list (check "what is shown follows the fields"
                 (lambda (hl el)
                   (expect "the cost" (said el 'cost) "189.0 a month")
                   (click! hl (part el 'fixed))
                   (expect "the cost at another rate" (said el 'cost) "184.0 a month")
                   (click! hl (part el 'clear))
                   (expect "the cost of nothing" (said el 'cost) "Type a number")
                   (focus-on! hl (part el 'amount))
                   (type! hl "2000")
                   (expect "the cost of a small loan" (said el 'cost) "37.0 a month")))))))
