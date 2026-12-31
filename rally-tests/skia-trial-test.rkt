#lang racket/base
;; Not for develop: runs native/skia-trial on each system and shows what it prints.
(require racket/runtime-path racket/system racket/port)
(define-runtime-path trial "../native/skia-trial")
(module+ test
  (define cargo (find-executable-path (if (eq? (system-type) 'windows) "cargo.exe" "cargo")))
  (define ok (parameterize ([current-directory trial]
                            [current-error-port (current-output-port)])
               (system* cargo "run" "--release" "--quiet")))
  (unless ok (error "the trial failed")))
