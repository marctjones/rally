#lang racket/base
;; The web page's program, for Rally's own modules. Beside platform-lib.rkt, so that only a program that shows a page loads it.
(require "../../platform/web-page.rkt")
(provide web-page-program start-web-page-program)
