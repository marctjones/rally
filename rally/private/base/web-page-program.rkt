#lang racket/base
;; The web page's program, for Rally's own modules, and how to install it (#737). Beside platform-lib.rkt, so that only a program that shows a page loads it.
(require "../../platform/web-page.rkt" "../../platform/private/optional-package.rkt")
(provide web-page-program start-web-page-program optional-package-command)
