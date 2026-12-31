#lang racket/base
;; What a constructor's options are called, while a module compiles (layer 0, for syntax alone; rally #346), so that a misspelt one is an
;; error there and not when its line runs.
;;
;;   (known-options variable names)       what a list of properties, or an element type, is bound to: the variable, whose
;;                                        names, a list of symbols, are known
;;   (known-constructor variable names)   what a constructor is bound to. Applied, its literal keywords are checked, and it is a call
;;                                        of the variable, marked with its place where that is a program's (base/site.rkt); anywhere
;;                                        else it is the variable
;;   (known-procedure variable names)     the same for a procedure that makes no element (base/called.rkt): it has no #:key
;;   (known-names id)                     the names of what id is bound to, or #f: they are not known
(require (for-template racket/base "site.rkt") "nearest-name.rkt")
(provide known-options known-constructor known-procedure known-constructor? known-names)

(struct known (variable its)
  #:property prop:procedure
  (lambda (self stx)
    (define variable (known-variable self))
    (cond
      [(identifier? stx) variable]
      ;; the caller's own application, so that what it means there holds
      [else
       (define checked? (or (constructor? self) (called? self)))
       (when checked? (check-keywords! stx (if (constructor? self) (cons 'key (known-its self)) (known-its self))))
       (define plain-call (datum->syntax stx (cons variable (cdr (syntax-e stx))) stx stx))
       ;; for a language whose own application makes the arguments of a constructor follow state (private/language/syntax.rkt, rally #597)
       (define call (if (constructor? self) (syntax-property plain-call 'rally-constructor (cons (car (syntax-e stx)) (known-its self))) plain-call))
       (cond
         [(and checked? (syntax-line stx) (syntax-column stx) (not (rally-own? (syntax-source stx))))
          (with-syntax ([line (syntax-line stx)] [column (syntax-column stx)] [call call]) #'(at-site line column call))]
         [else call])])))
(struct constructor known ())
(struct called known ())
(define known-procedure called)
(define known-options known)
(define (known-constructor? v) (constructor? v))
;; Whether a source is a part of Rally itself: a control that is made of others is called at one place by the program, and that is the one to tell.
(define own-folders
  (let-values ([(base _name _dir?) (split-path (resolved-module-path-name (variable-reference->resolved-module-path (#%variable-reference))))])
    (for/list ([f '("rally" "rally-kit" "rally-text")]) (path->bytes (path->directory-path (simplify-path (build-path base 'up 'up 'up f)))))))
(define (rally-own? source)
  (and (path? source)
       (let ([file (path->bytes (simplify-path (path->complete-path source)))])
         (for/or ([f (in-list own-folders)])
           (and (< (bytes-length f) (bytes-length file)) (bytes=? f (subbytes file 0 (bytes-length f))))))))
(define known-constructor constructor)
(define (known-names id)
  (define v (syntax-local-value id (lambda () #f)))
  (and (known? v) (known-its v)))

(define (check-keywords! stx names)
  (define name (car (syntax-e stx)))
  (let loop ([rest (cdr (syntax-e stx))])
    (define parts (if (syntax? rest) (syntax-e rest) rest))
    (when (pair? parts)
      (define k (syntax-e (car parts)))
      (when (keyword? k)
        (define given (string->symbol (keyword->string k)))
        (unless (memq given names)
          (define meant (nearest-name given names))
          (raise-syntax-error (syntax-e name)
                              (if meant (format "no option ~s; did you mean #:~a?" k meant) (format "no option ~s" k))
                              stx (car parts))))
      (loop (cdr parts)))))
