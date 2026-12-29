#lang racket/base
;; Workers in the system's sandbox (rally/platform/processes, #414), for Rally's own modules, as platform-lib.rkt is for the other
;; services. Apart from those, since few programs start one.
;;
;;   (racket-folders racket)   what a worker that is Racket reads to start: the folders of the program and of its collections and libraries
(require racket/path setup/dirs "../../platform/processes.rkt")
(provide launch-sandboxed-worker sandbox-problem worker-stdin worker-stdout worker-stderr worker-kill! worker-subprocess worker-memory-limited? racket-folders)

(define (racket-folders racket)
  (filter (lambda (p) (and p (directory-exists? p))) (list (path-only racket) (find-collects-dir) (find-config-dir) (find-lib-dir) (find-dll-dir))))
