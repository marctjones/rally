#lang racket/base
;; What the manual says of the stable names (rally #699), from the table that has them, rally-tools/surface.rktd:
;;
;;   @stable[signal signal? signal-ref]    in the section with their entries: a note that these names are stable
;;   @stable-names-by-area[]               all of them, with the options that are promised
;;   @stable-options-of-all[]              the options that every element takes
;;
;; rally-tests/rally-manual-test.rkt holds the notes against the table. The manual is compiled again when the table changes.
(require (for-syntax racket/base racket/list compiler/cm-accomplice)
         scribble/manual scribble/base scribble/core racket/list)
(provide stable stable-names-by-area stable-options-of-all)

(define-for-syntax (table-part key)
  (define file (simplify-path (build-path (collection-path "rally") 'up "rally-tools" "surface.rktd")))
  (register-external-file file)
  (cdr (assq key (call-with-input-file file read))))
(define-for-syntax (name->keyword name) (string->keyword (symbol->string name)))

(define (with-commas elements) (add-between elements ", "))

(define-syntax-rule (stable name ...)
  (margin-note (secref "stable-names") ": " (with-commas (list (racket name) ...)) "."))

(define-syntax (stable-options-of-all stx)
  (with-syntax ([(option ...) (datum->syntax stx (map name->keyword (table-part 'stable-options)))])
    #'(with-commas (list (racket option) ...))))

(define-syntax (stable-names-by-area stx)
  (define (own name) (datum->syntax stx name))      ; linked as if the manual's text named it
  (define areas
    (for/list ([area (in-list (table-part 'stable))])
      (define-values (with-options plain) (partition pair? (cddr area)))
      (with-syntax ([title (car area)] [module (own (cadr area))] [(name ...) (map own plain)]
                    [((name+ option ...) ...) (for/list ([n (in-list with-options)]) (cons (own (car n)) (map (lambda (o) (own (name->keyword o))) (cdr n))))])
        #'(area-of title (racketmodname module) (list (racket name) ...) (list (cons (racket name+) (list (racket option) ...)) ...)))))
  (with-syntax ([(area ...) areas]) #'(list area ...)))

(define (area-of title module plain with-options)
  (list (para (bold title) ", from " module)
        (if (null? plain) '() (para (with-commas plain)))
        (if (null? with-options)
            '()
            (tabular #:sep (hspace 2) #:column-properties '(top top)
                     (for/list ([n (in-list with-options)]) (list (car n) (para (with-commas (cdr n)))))))))
