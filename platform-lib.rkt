#lang racket/base
;; The platform services (rally-platform/, #46), for Rally's own modules: by path, as text-lib.rkt reaches the text
;; package, so every way of installing this repository gives them. Only what Rally itself uses is here; a program
;; requires rally/platform/files and the others.
(require "rally-platform/rally/platform/paths.rkt" "rally-platform/rally/platform/locale.rkt")
(provide app-paths app-dirs-config app-dirs-data app-name? ensure-directory!
         current-paths-backend make-test-paths-backend paths-backend?
         format-number parse-number current-format-locale locale-tag? plural
         current-locale-backend make-test-locale-backend locale-backend?)
