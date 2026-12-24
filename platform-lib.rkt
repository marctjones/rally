#lang racket/base
;; The platform services (rally-platform/, #46), for Rally's own modules: by path, as text-lib.rkt reaches the text
;; package, so every way of installing this repository gives them. Only what Rally itself uses, or gives a
;; program from its public modules (tools/surface.rktd), is here; for the rest a program requires rally/platform/files and
;; the others.
(require "rally-platform/rally/platform/paths.rkt" "rally-platform/rally/platform/locale.rkt"
         "rally-platform/rally/platform/paper.rkt" "rally-platform/rally/platform/disk.rkt"
         "rally-platform/rally/platform/recovery.rkt")
(provide (all-from-out "rally-platform/rally/platform/recovery.rkt")
         write-whole-file! put-in-place! flush-to-disk! current-disk-flush
         app-paths app-dirs-config app-dirs-data app-name? ensure-directory!
         current-paths-backend make-test-paths-backend paths-backend?
         format-number parse-number format-date date-style? first-day-of-week current-format-locale locale-tag? plural
         current-locale-backend make-test-locale-backend locale-backend?
         default-paper-size paper-size-by-name paper-size-from-points paper-size-name paper-size-width paper-size-height)
