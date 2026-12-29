#lang racket/base
;; The programs of rally-demo/tutorial/ as the manual shows them: read from the files that the tests run, so that what a person
;; copies is what works. A program requires Rally's modules by a relative path, as all of this repository does; a reader
;; requires them from the collection, and shown-path is the one place that says how the first is written as the second.
;;
;;   @program["step-1.rkt"]                         the whole file, without the comment under its #lang line
;;   @excerpt["step-3.rkt" task-row remove!]        its definitions of those names, or its first uses of a name it does
;;                                                  not define, such as set-menu-bar!
;;
;;   @rhombus-program["../rhombus/tutorial.rhm"]    a whole file in Rhombus's notation, as plain text: the manual is made without Rhombus
;;
;; Names are linked as the page's for-label requires say. The manual is compiled again when a program changes.
(require (for-syntax racket/base racket/file racket/list racket/runtime-path compiler/cm-accomplice)
         scribble/manual)
(provide program excerpt rhombus-program)

(begin-for-syntax
  (define-runtime-path programs "../../rally-demo/tutorial")

  (define (program-text name)
    (define path (simplify-path (build-path programs name)))
    (register-external-file path)
    (shown-path (regexp-replace* "\r\n" (file->string path) "\n")))   ; a checkout on Windows may have both
  (define (shown-path text)
    (define (public-name _whole path) (if (equal? path "rally/main") "rally" path))   ; each folder of the repository is a collection
    (regexp-replace* #rx"\"(?:[.][.]/)+([^\"]+)[.]rkt\"" text public-name))
  (define (without-comment text) (regexp-replace #rx"^(#lang [^\n]*\n)(?:;;[^\n]*\n)+" text "\\1"))

  ;; The forms of the program in the order they are written, each before those in it.
  (define (forms text)
    (define in (open-input-string text))
    (port-count-lines! in)
    (read-line in 'any)                        ; the #lang line
    (define (within stx)
      (define e (if (syntax? stx) (syntax-e stx) stx))
      (cond [(pair? e) (append (if (syntax? stx) (list stx) '()) (within (car e)) (within (cdr e)))]
            [else '()]))
    (for*/list ([top (in-port (lambda (in) (read-syntax 'program in)) in)] [f (in-list (within top))]) f))
  (define (defines? form name)
    (define d (syntax->datum form))
    (and (list? d) (>= (length d) 3) (memq (car d) '(define struct))
         (let loop ([head (cadr d)]) (if (pair? head) (loop (car head)) (eq? head name)))))
  (define (uses? form name) (eq? (car (syntax->datum form)) name))

  (define (excerpt-text text name stx)
    (define all (forms text))
    (define form
      (or (findf (lambda (f) (defines? f name)) all) (findf (lambda (f) (uses? f name)) all)
          (raise-syntax-error 'excerpt "the program has no such definition or use" stx)))
    (define from (sub1 (syntax-position form)))
    ;; every line but the first starts with the blanks the form itself has before it
    (regexp-replace* (string-append "\n" (make-string (syntax-column form) #\space))
                     (substring text from (+ from (syntax-span form))) "\n")))

(define-syntax (program stx)
  (syntax-case stx ()
    [(_ name) #`(typeset-code #:context #'name #,(without-comment (program-text (syntax-e #'name))))]))

(define-syntax (rhombus-program stx)
  (syntax-case stx ()
    [(_ name) #`(verbatim #,(regexp-replace #rx"^(#lang [^\n]*\n)(?://[^\n]*\n)+" (program-text (syntax-e #'name)) "\\1"))]))

(define-syntax (excerpt stx)
  (syntax-case stx ()
    [(_ file name ...)
     (let ([text (program-text (syntax-e #'file))])
       (define parts (for/list ([n (in-list (syntax->list #'(name ...)))]) (excerpt-text text (syntax-e n) n)))
       #`(typeset-code #:context #'file #:keep-lang-line? #f
                       #,(apply string-append "#lang racket/base\n" (add-between parts "\n"))))]))
