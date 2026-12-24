#lang racket/base
;; The text model (rally-text/, #122), for Rally's own modules.
(require "../../../rally-text/main.rkt" (only-in "../../../rally-text/rope.rkt" rope-for-each-chunk))
(provide (all-from-out "../../../rally-text/main.rkt") rope-for-each-chunk)
