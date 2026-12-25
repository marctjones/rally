#lang racket/base
;; The text model (rally-text/, #122), for Rally's own modules: without the contracts that rally-text/main.rkt adds for a program (#465).
(require "../../../rally-text/model.rkt" (only-in "../../../rally-text/rope.rkt" rope-for-each-chunk))
(provide (all-from-out "../../../rally-text/model.rkt") rope-for-each-chunk)
