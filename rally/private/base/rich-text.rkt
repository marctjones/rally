#lang racket/base
;; Rich text (rally-text/rich-text.rkt, rally #363), for Rally's own modules, as text-lib.rkt is for the rest of the text
;; package: by path, so there is one copy of its structs.
(require "../../../rally-text/rich-text.rkt")
(provide (all-from-out "../../../rally-text/rich-text.rkt"))
