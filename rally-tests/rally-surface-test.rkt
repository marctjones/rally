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

;; Rally's own modules call each other without contracts, and a program's calls are checked (rally #490, private/base/contract.rkt). So a
;; name that reaches a public module by a way that leaves its contract behind would be checked by nothing. The procedures that have none here
;; check their arguments themselves (an element's constructor, a struct's). A new one belongs under a contract, or the number goes up with it.
(define without-contract
  (hash 'main 91 'editor 48 'element 116 'draw 50 'text 34 'pictures 1 'test 80 'description 16 'describe 16 'door 1 'dev 1))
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
  (check-true (>= checked 2267) (format "only ~a public names have a contract" checked)))
