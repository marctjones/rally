#lang racket/base
;; The platform services (rally/platform/, #46), for Rally's own modules, as text-lib.rkt is for the text
;; model. Only what Rally itself uses, or gives a
;; program from its public modules (rally-tools/surface.rktd), is here; for the rest a program requires rally/platform/files and
;; the others.
(require "../../platform/paths.rkt" "../../platform/locale.rkt"
         "../../platform/paper.rkt" "../../platform/disk.rkt"
         "../../platform/recovery.rkt" "../../platform/earlier-copies.rkt")
;; Each service loads its own system's part when it is first asked. This is so that `raco make` of a program compiles those parts too (#506).
;; It cannot be in the services, which their parts require. A submodule, since it is not loaded with the module: what is required for-label is.
(module compiled-too racket/base
  (require (for-label (only-in "../../platform/private/paths-macos.rkt") (only-in "../../platform/private/paths-windows.rkt") (only-in "../../platform/private/paths-unix.rkt")
                      (only-in "../../platform/private/locale-macos.rkt") (only-in "../../platform/private/locale-windows.rkt")
                      (only-in "../../platform/private/locale-unix.rkt") (only-in "../../platform/private/icu.rkt")
                      (only-in "../../platform/private/paper-macos.rkt") (only-in "../../platform/private/paper-windows.rkt")
                      (only-in "../../platform/private/paper-unix.rkt"))))
(provide (all-from-out "../../platform/recovery.rkt") (all-from-out "../../platform/earlier-copies.rkt")
         write-whole-file! read-kept-value put-in-place! flush-to-disk! current-disk-flush
         app-paths app-dirs-config app-dirs-data app-name? ensure-directory!
         current-paths-backend make-test-paths-backend paths-backend?
         format-number parse-number format-date format-time date-style? first-day-of-week current-format-locale locale-tag? plural
         current-locale-backend make-test-locale-backend locale-backend?
         default-paper-size paper-size-by-name paper-size-from-points paper-size-name paper-size-width paper-size-height)
