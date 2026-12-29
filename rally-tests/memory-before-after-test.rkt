#lang racket/base
;; For one run on GitHub, and then deleted: what real windows take in 0.41 and here, on this system.
(require "temp.rkt" rackunit racket/system racket/runtime-path racket/file racket/string compiler/find-exe)
(define-runtime-path here "..")
(define before "4159eaabd8aeade0be80d04698d238417bb75212")
(module config info (define timeout 1500))
(module+ test
  (module config info (define timeout 1500))
  (define tree (if (eq? (system-type) 'windows) (string->path "C:/b") (build-path (make-temporary-directory) "b")))   ; short, for cargo
  (define (run dir name . args)
    (define exe (find-executable-path (if (eq? (system-type) 'windows) (string-append name ".exe") name)))
    (parameterize ([current-directory dir]) (check-true (apply system* exe args) (format "~a ~a" name args))))
  (define racket (find-exe))
  (run here "git" "fetch" "--depth" "1" "origin" before)
  (run here "git" "worktree" "add" "--detach" (path->string tree) before)
  (run tree "cargo" "build" "--release" "--locked" "--manifest-path" "native/rally-skia/Cargo.toml")
  (define (compile dir) (parameterize ([current-directory dir])
    (check-true (system* racket "-l-" "raco" "make" "-j" "4" "rally/main.rkt" "rally-tests/memory-probe.rkt" "rally/private/drawing/skia/backend.rkt"
                         (format "rally/private/host/~a/backend.rkt" (case (system-type) [(windows) "win32"] [(macosx) "cocoa"] [else "gtk"]))))))
  (copy-file (build-path here "rally-tests" "memory-probe.rkt") (build-path tree "rally-tests" "memory-probe.rkt"))
  (compile tree) (compile here)
  (for* ([what '("small" "grid")] [_ 2] [t (list (cons "0.41" tree) (cons "here" (simplify-path (path->complete-path here))))])
    (printf "~a, ~a: " what (car t)) (flush-output)
    (check-true (system* racket (path->string (build-path (cdr t) "rally-tests" "memory-probe.rkt")) what))
    (flush-output))
  (run here "git" "worktree" "remove" "--force" (path->string tree)))
