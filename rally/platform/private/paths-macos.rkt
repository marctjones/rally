#lang racket/base
;; macOS paths: the folders of ~/Library that Apple's File System Programming Guide names. A
;; sandboxed app's home is its container, so the same rule lands inside it.
(require racket/contract/base "../paths.rkt")
(provide (contract-out [macos-paths-backend (-> paths-backend?)]))

(define (macos-paths-backend)
  (make-paths-backend
   #:name 'macos
   #:app-paths (lambda (name)
                 (define lib (build-path (find-system-path 'home-dir) "Library"))
                 (define support (build-path lib "Application Support" name))
                 (app-dirs support support (build-path lib "Caches" name) (build-path lib "Logs" name)))))
