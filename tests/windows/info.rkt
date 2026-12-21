#lang info
;; Windows-only checks, run in a process of their own by tests/rally-win32-host-test.rkt (the Win32
;; host owns the process's window procedure and message loop).
(define test-omit-paths 'all)
