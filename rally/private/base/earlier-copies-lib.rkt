#lang racket/base
;; rally/platform/earlier-copies, for Rally's own modules. Apart from platform-lib.rkt, since few programs keep such copies and every program loads that one.
(require "../../platform/earlier-copies.rkt")
(provide (all-from-out "../../platform/earlier-copies.rkt"))
