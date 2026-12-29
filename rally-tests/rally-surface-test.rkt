#lang racket/base
;; Rally's public surface (rally #29): rally-tools/surface.rktd lists every public name, and what it does not list is
;; internal. No public name means two things.
(require rackunit racket/list racket/file (only-in racket/contract/base has-contract?) "../rally-tools/surface.rkt")

(define t (read-table))
(define-values (publics problems) (surface t))

(test-case "the table fits the modules: every name it lists is there, and none means two things"
  (check-equal? problems '()))

(test-case "a name with two meanings is seen: were the text model's rope? named text?, it would meet the label's"
  (define-values (ps problems) (surface (table-with-rename t "rally-text/main.rkt" 'rope? 'text?)))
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

;; A program's text, rewritten. The file is in a folder of the repository, since the paths in it are relative.
(define (rewritten . lines)
  (define dir (make-temporary-file "surface-~a" 'directory rally-root))
  (define file (build-path dir "program.rkt"))
  (dynamic-wind void
                (lambda ()
                  (display-lines-to-file (cons "#lang racket/base" lines) file)
                  (define notes (rewrite-program! t publics file))
                  (values (cdr (file->lines file)) notes))
                (lambda () (delete-directory/files dir))))
(define-check (check-rewritten lines expected)
  (define-values (now _notes) (apply rewritten lines))
  (unless (equal? now expected) (with-check-info (['now now] ['expected expected]) (fail-check))))
(test-case "a program's requires go to the public modules and keep their form (rally #501)"
  (check-rewritten '("(require \"../host/window.rkt\")" "(window-content w)")
                   '("(require \"../rally/main.rkt\")" "(window-content w)"))
  (check-rewritten '("(require (only-in \"../host/window.rkt\" window-content [window-width wide]))" "(window-content (wide w))")
                   '("(require (only-in \"../rally/main.rkt\" [window-width wide] window-content))" "(window-content (wide w))"))
  (check-rewritten '("(require \"../host/window.rkt\" (only-in \"../host/window.rkt\" [window-width wide]))" "(window-content (wide w))")
                   '("(require \"../rally/main.rkt\" (only-in \"../rally/main.rkt\" [window-width wide]))" "(window-content (wide w))"))
  (check-rewritten '("(require (except-in \"../describe.rkt\" description?) (prefix-in d: (only-in \"../describe.rkt\" description?)))" "(d:description? (description-kind v))")
                   '("(require (except-in \"../rally/describe.rkt\" description?) (prefix-in d: (only-in \"../rally/describe.rkt\" description?)))" "(d:description? (description-kind v))"))
  (check-rewritten '("(require (rename-in \"../describe.rkt\" [description? mine?]))" "(mine? (description-kind v))")
                   '("(require (rename-in \"../rally/describe.rkt\" [description? mine?]))" "(mine? (description-kind v))")))
(test-case "a module of which a program uses no name stays, and a person is told"
  (define line "(require (only-in \"../rally/private/base/geom.rkt\"))")
  (define-values (now notes) (rewritten line))
  (check-equal? now (list line))
  (check-regexp-match #rx"uses none of its names" (car notes)))

;; Rally's own modules call each other without contracts, and a program's calls are checked (rally #490, private/base/contract.rkt). So a
;; name that reaches a public module by a way that leaves its contract behind would be checked by nothing. The procedures that have none here
;; check their arguments themselves (an element's constructor, a struct's). A new one belongs under a contract, or the number goes up with it.
(define without-contract
  (hash 'main 31 'grid 23 'dock 12 'documents 5 'print 1 'forms 5 'records 4 'transfer 9 'system 3 'owners 5 'editor 51 'element 118 'draw 50 'text 34 'pictures 1 'test 80 'description 16 'describe 16 'door 3 'door-tools 2 'prompt 1 'dev 1))
(test-case "a public name keeps its contract"
  (define checked
    (for/sum ([(f most) (in-hash without-contract)])
      (define at (build-path rally-root (format "rally/~a.rkt" f)))
      (dynamic-require at (void))
      (define-values (variables syntaxes) (module->exports at))
      (define values-of
        (for*/list ([phase (in-list (append variables syntaxes))] #:when (eqv? 0 (car phase)) [e (in-list (cdr phase))])
          (cons (car e) (with-handlers ([exn:fail? (lambda (_) 'macro)]) (dynamic-require at (car e))))))
      (define bare (for/list ([v (in-list values-of)] #:when (and (procedure? (cdr v)) (not (has-contract? (cdr v))))) (car v)))
      (check-true (<= (length bare) most) (format "rally/~a has ~a procedures without a contract, not ~a: ~s" f (length bare) most bare))
      (count (lambda (v) (has-contract? (cdr v))) values-of)))
  (check-true (>= checked 2281) (format "only ~a public names have a contract" checked)))
