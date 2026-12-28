#lang racket/base
;; racket/contract/base for Rally's own modules (layer 0), with a contract-out that keeps the contracts for programs (rally #490, #612).
;;
;;   (provide (contract-out [name contract] ...))   gives each name twice: the module gives it as it is, for the rest of Rally, and the
;;       module's submodule `checked` gives it with its contract. Rally's public modules take their names from there (rally-tools/surface.rkt)
;;
;; So a call from a program is checked, and a call from one part of Rally to another costs nothing. A module that passes on to native code, or
;; reads what comes from outside the program, looks at it with a check of its own (docs/DESIGN.md, "Contracts").
;;
;; Compiled with RALLY_CHECKS=on in the environment, a module gives the names with their contracts to the rest of Rally too: the tests run that
;; way in each full round. Use a checkout of its own for it, or PLTCOMPILEDROOTS, since what is compiled does not say which way it was.
(require (rename-in racket/contract/base [contract-out contract-out/checked]) (for-syntax racket/base racket/provide-transform))
(provide (except-out (all-from-out racket/contract/base) contract-out/checked) contract-out)

(define-for-syntax checks-inside? (equal? (getenv "RALLY_CHECKS") "on"))

(define-syntax contract-out
  (make-provide-pre-transformer
   (lambda (stx modes)
     (define items (cdr (syntax->list stx)))
     ;; contract-out's items as provide's own
     (define plain
       (let loop ([items items])
         (cond [(null? items) '()]
               [(keyword? (syntax-e (car items))) (loop (cddr items))]      ; #:unprotected-submodule and its name
               [else (cons (syntax-case (car items) (rename struct)
                             [(rename from to _) #'(rename-out [from to])]
                             [(struct (name _) . _) #'(struct-out name)]
                             [(struct name . _) #'(struct-out name)]
                             [(name . _) #'name])
                           (loop (cdr items)))])))
     (define (as-here form) (datum->syntax stx form stx))
     (syntax-local-lift-module-end-declaration
      (as-here (list #'module+ (as-here 'checked) (list #'provide (as-here (cons #'contract-out/checked items))))))
     (pre-expand-export (as-here (if checks-inside? (cons #'contract-out/checked items) (cons #'combine-out plain))) modes))))
