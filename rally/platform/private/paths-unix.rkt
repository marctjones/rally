#lang racket/base
;; Linux and other Unix paths: the XDG Base Directory Specification 0.8. A variable that is unset,
;; empty or relative is ignored, as the spec requires, and its default used. Logs are state data
;; (XDG_STATE_HOME), in a logs folder of the program's state directory.
(require racket/contract/base "../paths.rkt")
(provide (contract-out [unix-paths-backend (-> paths-backend?)]
                       [xdg-directory (-> string? (listof path-string?) complete-path?)]))

(define (unix-paths-backend)
  (make-paths-backend
   #:name 'unix
   #:app-paths (lambda (name)
                 (app-dirs (build-path (xdg-directory "XDG_CONFIG_HOME" '(".config")) name)
                           (build-path (xdg-directory "XDG_DATA_HOME" '(".local" "share")) name)
                           (build-path (xdg-directory "XDG_CACHE_HOME" '(".cache")) name)
                           (build-path (xdg-directory "XDG_STATE_HOME" '(".local" "state")) name "logs")))))

;; The variable's value if it is an absolute path, else the default below the home folder.
(define (xdg-directory var default)
  (define v (getenv var))
  (if (and v (positive? (string-length v)) (absolute-path? v))
      (simplify-path (string->path v) #f)
      (apply build-path (find-system-path 'home-dir) default)))
