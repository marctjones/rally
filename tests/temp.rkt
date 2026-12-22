#lang racket/base
;; Require this first in a test that makes temporary files or folders: they go into one folder, which is deleted when the
;; process ends (#331). It is the one that rally-platform's own tests use.
(require "../rally-platform/rally/platform/tests/temp.rkt")
(provide test-temp-dir)
