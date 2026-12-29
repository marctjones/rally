#lang racket/base
;; Opening an address in the person's browser, for Rally's own modules. Beside platform-lib.rkt, so that only a program that signs somebody in loads it.
(require (only-in "../../platform/files.rkt" open-url))
(provide open-url)
