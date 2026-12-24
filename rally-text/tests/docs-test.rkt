#lang racket/base
;; Documentation coverage: every name that main.rkt, edits.rkt and rich-text.rkt export has a documented definition
;; (defproc, defthing, defform, defidform or defstruct*) in scribblings/rally-text.scrbl. It reads the
;; manual's source text, so it needs neither Scribble nor a build of the manual.
(require rackunit racket/port racket/list racket/runtime-path)

(define-runtime-path here ".")
(define (here-path . parts) (apply build-path here 'up parts))

(define (exports path)
  (dynamic-require path #f)
  (define-values (vars stxs) (module->exports path))
  (for*/list ([phase+names (in-list (append vars stxs))]
              [name+origins (in-list (cdr phase+names))])
    (car name+origins)))

;; struct:NAME is the structure type descriptor, which defstruct* does not list separately.
(define (needs-entry? name) (not (regexp-match? #rx"^struct:" (symbol->string name))))

;; Reads the datum that follows each occurrence of `opener` in the source.
(define (datums-after src opener)
  (for/list ([m (in-list (regexp-match-positions* (regexp (regexp-quote opener)) src))])
    (define in (open-input-string (substring src (cdr m))))
    (port-count-lines! in)
    (list in (read in))))

(define (documented-names src)
  (define (names-of opener proc)
    (append* (for/list ([d (in-list (datums-after src opener))]) (proc d))))
  (append
   ;; (defproc (name arg ...) ...)
   (names-of "@defproc[" (lambda (d) (let ([h (cadr d)]) (if (pair? h) (list (car h)) '()))))
   (names-of "@defthing[" (lambda (d) (list (cadr d))))
   (names-of "@defidform[" (lambda (d) (list (cadr d))))
   (names-of "@defform[" (lambda (d) (let ([h (cadr d)]) (if (pair? h) (list (car h)) '()))))
   ;; (defstruct* name ([field contract] ...) option ...) documents name, name?, and name-field.
   (names-of "@defstruct*["
             (lambda (d)
               (define in (car d))
               (define name (cadr d))
               (define fields (read in))
               (define (sym . parts) (string->symbol (apply string-append (map (lambda (p) (if (symbol? p) (symbol->string p) p)) parts))))
               (list* name (sym name "?")
                      (for/list ([f (in-list fields)]) (sym name "-" (car f))))))))

(define scrbl (call-with-input-file (here-path "scribblings" "rally-text.scrbl") port->string))
(define documented (documented-names scrbl))

(define (missing from-module)
  (for/list ([n (in-list (sort (exports (here-path from-module)) symbol<? ))]
             #:when (and (needs-entry? n) (not (memq n documented))))
    n))

(test-case "every name main.rkt exports is documented"
  (check-equal? (missing "main.rkt") '()))
(test-case "every name edits.rkt exports is documented"
  (check-equal? (missing "edits.rkt") '()))
(test-case "every name rich-text.rkt exports is documented"
  (check-equal? (missing "rich-text.rkt") '()))
(test-case "the check finds the entries it should (guards against a reader that matches nothing)"
  (check-true (and (memq 'rope-replace documented) #t))
  (check-true (and (memq 'marker-side documented) #t))
  (check-true (and (memq 'edit-text documented) #t))
  (check-true (> (length documented) 200)))
