#lang racket/base
;; Rally's version, for the titles of its manuals: without it Scribble shows Racket's (#578)
(require racket/runtime-path setup/getinfo)
(provide rally-version)
(define-runtime-path package "../..")
(define rally-version ((get-info/full package) 'version))
