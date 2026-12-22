#lang racket/base
;; Loads the native libraries that are installed or built, and fails when one is not there: what the release
;; workflow runs on each system, after installing only that system's packages (rally #338, #90).
;; A Mac has no AccessKit library, and only a Mac has Skia's so far (#373).
(require "../host/native/accesskit.rkt" "../rally-platform/rally/platform/private/sqlite-ffi.rkt" "../skia/library.rkt")

(define sqlite (load-sqlite-api))
(printf "SQLite ~a from ~a\n" (sqlite-api-version sqlite) (sqlite-api-path sqlite))

(when (eq? (system-type 'os) 'macosx)
  (when library-problem (raise-user-error 'native-load-check library-problem))
  (printf "Skia loaded, with ~a font families\n" (length (regexp-split #rx#"\n" (rs-families)))))

(unless (eq? (system-type 'os) 'macosx)
  ;; a library that loads can still be unusable, for want of a session bus: that is not this check's business
  (define problem (accesskit-available?))
  (when (and (string? problem) (regexp-match? #rx"neither installed nor built" problem))
    (raise-user-error 'native-load-check problem))
  (printf "AccessKit loaded\n"))
