#lang info
(define scribblings '(("scribblings/platform.scrbl" (multi-page) ("Platform Libraries"))))
;; The native libraries the build tool makes (SQLite with FTS5) are not modules.
(define compile-omit-paths '("native"))
(define test-omit-paths '("native"))
