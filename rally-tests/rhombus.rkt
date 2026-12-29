#lang racket/base
;; Whether Rhombus is installed, which Rally does not need (rally #597). Where it is not, what needs it is left out; but with RALLY_RHOMBUS=1, as the
;; job `rhombus` of .github/workflows/test.yml has it, that is an error and not a test that passes
(provide rhombus?)
(define rhombus? (and (collection-path "rhombus" #:fail (lambda (_) #f)) #t))
(when (and (getenv "RALLY_RHOMBUS") (not rhombus?))
  (error "Rhombus is not installed, and RALLY_RHOMBUS says that it is to be tested"))
