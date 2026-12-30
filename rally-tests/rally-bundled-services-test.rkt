#lang racket/base
;; What a packaged program reads from files of its own while it runs, tried where there is no Racket (rally #652): Skia and its fonts in a PDF, SQLite for
;; the search index, the system's spelling, and a module that is required late by its name. Its folder has been moved since it was made, as an installation does.
(require "temp.rkt" rackunit racket/file racket/port "packed.rkt" "missing.rkt" "start-folder.rkt" (only-in "../rally/platform/search.rkt" sqlite-library-path))

(write-program! "late.rkt" '(provide answer) '(define (answer) 42))
(write-program! "services.rkt"
  '(require racket/file racket/lazy-require racket/runtime-path rally rally/print rally/platform/search rally/platform/spelling)
  '(lazy-require ["late.rkt" (answer)])
  '(define-runtime-path own-file "own.txt")
  '(define-syntax-rule (tried e) (with-handlers ([void (lambda (x) (if (exn? x) (exn-message x) x))]) e))
  '(module+ main
     (define result (vector-ref (current-command-line-arguments) 0))
     (define said
       (list (tried (file->string own-file))
             (tried (regexp-match? #rx#"^%PDF.*%%EOF" (pages->pdf (paginate (column (text "Page"))))))
             (tried (list? (spelling-languages)))
             (tried (let ([c (sqlite-open 'memory)]) (begin0 (query-rows c "select 6 * 7") (sqlite-close c))))
             (tried (answer))))
     (write-to-file said (string-append result ".part")) (rename-file-or-directory (string-append result ".part") result)))
(display-to-file "its own" (build-path dir "own.txt"))

(test-case "a packaged program finds what it reads, wherever its folder is"
  (define made (packed (described "services.rkt")))
  (define-values (folder parts) (let ([parts (reverse (explode-path made))]) (if windows? (values (apply build-path (reverse (cdr parts))) (list (car parts))) (values (apply build-path (reverse (cddr parts))) (list (cadr parts) (car parts))))))
  (define moved (build-path dir "moved here"))
  (rename-file-or-directory folder moved)
  (define result (build-path dir "result"))
  (define env (make-environment-variables))
  (for ([(name value) (in-hash (hash #"RALLY_HOST" #"headless" #"PATH" #"" #"HOME" (path->bytes dir)))]) (environment-variables-set! env name value))
  (for ([name '(#"SystemRoot" #"LOCALAPPDATA" #"TEMP" #"USERPROFILE")])
    (define v (environment-variables-ref (current-environment-variables) name)) (when v (environment-variables-set! env name v)))
  (define-values (process out in _err)
    (parameterize ([current-environment-variables env] [current-directory dir]) (subprocess #f #f 'stdout (apply build-path moved parts) (path->string result))))
  (close-output-port in)
  (define said (port->string out))
  (subprocess-wait process)
  (define sqlite? (with-handlers ([exn:fail? (lambda (_) (missing! "SQLite") #f)]) (sqlite-library-path)))
  (define-values (answers expected) (values (if (file-exists? result) (file->value result) said) '("its own" #t #t (#(42)) 42)))
  (if (or sqlite? (string? answers)) (check-equal? answers expected) (check-equal? (remove (list-ref answers 3) answers) (remove '(#(42)) expected)))
  ;; from a folder that has a file for every library's name that the program asked for in vain
  (check-equal? (taken-from-start-folder (apply build-path moved parts) (list (path->string result)) env) '())
  (check-equal? (taken-from-start-folder (apply build-path moved parts) (list "--rally-picture-worker") env) '()))
