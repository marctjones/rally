#lang info
;; rally/platform (#46): the services that need no window. One contracted interface for each, a backend per OS chosen once at start-up,
;; and a test backend. It needs only Racket's base libraries and the foreign interface.
(define scribblings '(("scribblings/platform.scrbl" (multi-page) ("Platform Libraries"))))
;; The native libraries the build tool makes (SQLite with FTS5) are not modules, and an install needs no tests.
(define compile-omit-paths '("native" "tests"))
(define test-omit-paths '("native"))
