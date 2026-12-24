#lang info
;; Windows-only checks, each run by itself and with nothing beside it: raco test rally-tests/windows/win32-host-checks.rkt
;; They use the real pointer and keyboard and change the person's settings.
(define test-omit-paths 'all)
