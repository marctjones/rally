#lang racket/base
;; The paths service on the system's backend, and the test backend. The same checks on every OS;
;; what each OS's convention is, is checked where it runs.
(require "temp.rkt" rackunit racket/file racket/list racket/string rally/platform/paths)

(define (under? p dir)
  (define (parts x) (explode-path (simplify-path (path->complete-path x))))
  (define-values (a b) (values (parts p) (parts dir)))
  (and (> (length a) (length b)) (equal? (take a (length b)) b)))

(test-case "the four folders are complete paths named after the program, created by nobody"
  (define d (app-paths "rally-platform-paths-test"))
  (for ([p (list (app-dirs-config d) (app-dirs-data d) (app-dirs-cache d) (app-dirs-log d))])
    (check-true (complete-path? p))
    (check-true (string-contains? (path->string p) "rally-platform-paths-test"))
    (check-false (directory-exists? p) "app-paths creates nothing")))

(test-case "each OS's convention"
  (define d (app-paths "Demo"))
  (define home (find-system-path 'home-dir))
  (case (system-type 'os*)
    [(macosx)
     (check-equal? (app-dirs-config d) (build-path home "Library" "Application Support" "Demo"))
     (check-equal? (app-dirs-cache d) (build-path home "Library" "Caches" "Demo"))
     (check-equal? (app-dirs-log d) (build-path home "Library" "Logs" "Demo"))]
    [(windows)
     ;; Roaming for configuration and data, Local for the cache and logs
     (check-equal? (app-dirs-config d) (build-path (getenv "APPDATA") "Demo"))
     (check-equal? (app-dirs-cache d) (build-path (getenv "LOCALAPPDATA") "Demo" "Cache"))
     (check-equal? (app-dirs-log d) (build-path (getenv "LOCALAPPDATA") "Demo" "Logs"))]
    [else
     (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
       (putenv "XDG_CONFIG_HOME" "/xdg/config")
       (putenv "XDG_CACHE_HOME" "relative/is/ignored")
       (environment-variables-set! (current-environment-variables) #"XDG_DATA_HOME" #f)
       (putenv "XDG_STATE_HOME" "")
       (define d (app-paths "Demo"))
       (check-equal? (app-dirs-config d) (string->path "/xdg/config/Demo"))
       (check-equal? (app-dirs-data d) (build-path home ".local" "share" "Demo"))
       (check-equal? (app-dirs-cache d) (build-path home ".cache" "Demo"))
       (check-equal? (app-dirs-log d) (build-path home ".local" "state" "Demo" "logs")))]))

(test-case "a name that is not one path element is refused"
  (check-exn exn:fail:contract? (lambda () (app-paths "a/b")))
  (check-exn exn:fail:contract? (lambda () (app-paths ""))))

(test-case "ensure-directory! makes the folder and its parents, once"
  (define root (make-temporary-directory))
  (parameterize ([current-paths-backend (make-test-paths-backend root)])
    (define d (app-paths "demo"))
    (check-true (under? (app-dirs-log d) root))
    (check-equal? (ensure-directory! (app-dirs-log d)) (app-dirs-log d))
    (check-true (directory-exists? (app-dirs-log d)))
    (ensure-directory! (app-dirs-log d))
    (unless (eq? (system-type) 'windows)
      (check-equal? (file-or-directory-permissions (app-dirs-log d) 'bits) #o700)))
  (delete-directory/files root))
