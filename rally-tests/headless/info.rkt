#lang info
;; macOS-only checks, each run in a process of its own by a test in rally-tests/ (AppKit and racket/gui
;; cannot share the process `raco test rally-tests` runs everything in).
(define test-omit-paths 'all)
