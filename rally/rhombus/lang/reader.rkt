#lang racket/base
;; #lang rally/rhombus: the language for interfaces in Rhombus's notation (docs/LANGUAGE.md, rally #597). Rhombus is a package of its own,
;; which only a program in this notation needs
(provide read read-syntax get-info)
(require (prefix-in r: racket/base))
(define (rhombus what)
  (with-handlers ([exn:fail:filesystem? (lambda (e)
                    (raise (exn:fail (string-append "#lang rally/rhombus needs Rhombus, which is not installed; install it with\n  raco pkg install rhombus-lib\n" (exn-message e)) (exn-continuation-marks e))))])
    (dynamic-require '(submod rally/rhombus/reading reader) what)))
(define (read in) ((rhombus 'read) in))
(define (read-syntax name in module line column position) ((rhombus 'read-syntax) name in module line column position))
(define (get-info in module line column position) ((rhombus 'get-info) in module line column position))
