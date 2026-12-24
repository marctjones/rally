#lang racket/base
;; The text package (rally-text/, #122), for Rally's own modules: by path, so every way of installing this repository
;; gives one copy of its structs.
(require "../../../rally-text/main.rkt" (only-in "../../../rally-text/rope.rkt" rope-for-each-chunk))
(provide (all-from-out "../../../rally-text/main.rkt") rope-for-each-chunk)
