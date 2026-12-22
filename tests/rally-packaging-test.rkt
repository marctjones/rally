#lang racket/base
;; A small program that uses Rally, packaged with raco exe and raco distribute, starts (rally #169, #170). It
;; runs with this system's own host where asking for the appearance needs no display server (on a Mac only with
;; RALLY_ON_SCREEN=1: on-screen.rkt),
;; since choosing that host is where a packaged program failed; with the headless host elsewhere. The AccessKit
;; library is in the package when it has been built, and its absence does not stop the packaging.
(require "temp.rkt" rackunit racket/file racket/port racket/runtime-path racket/string racket/system compiler/find-exe setup/dirs "on-screen.rkt")
(define-runtime-path window-module "../host/window.rkt")
(define-runtime-path look-module "../system-look.rkt")
(define-runtime-path accesskit-module "../host/native/accesskit.rkt")
(define-runtime-path rally-dir "..")
(define (accesskit-libraries folder)
  (if (directory-exists? folder)
      (find-files (lambda (p) (regexp-match? #rx"rally_accesskit[.](so|dylib|dll)$" (path->string p))) folder)
      '()))

(define dir (make-temporary-file "rally-packaged-~a" 'directory))
(define windows? (eq? (system-type 'os) 'windows))
(define host (case (system-type 'os) [(macosx) (if (on-screen? "the packaged program on the Cocoa host; it runs on the headless one") 'cocoa 'headless)] [(windows) 'win32] [else 'headless]))

;; runs program with arguments; -> its exit code and what it wrote
(define (run program #:env [env (current-environment-variables)] . arguments)
  (define out (open-output-string))
  (define code
    (parameterize ([current-output-port out] [current-error-port out] [current-input-port (open-input-string "")]
                   [current-directory dir] [current-environment-variables env])
      (apply system*/exit-code program arguments)))
  (values code (get-output-string out)))
(define (raco . arguments)
  (define-values (code out) (apply run (find-exe) "-N" "raco" "-l-" "raco" arguments))
  (check-equal? code 0 (format "raco ~a: ~a" (string-join arguments) out)))

(test-case "a packaged program chooses its host"
  (dynamic-wind
   void
   (lambda ()
     (with-output-to-file (build-path dir "hello.rkt")
       (lambda ()
         (displayln "#lang racket/base")
         (writeln `(require (file ,(path->string (simplify-path window-module))) (file ,(path->string (simplify-path look-module)))
                            (file ,(path->string (simplify-path accesskit-module)))))
         (writeln '(printf "~a ~a\n" (current-host) (system-look? (system-appearance))))))
     (raco "exe" "-o" (if windows? "hello.exe" "hello") "hello.rkt")
     (raco "distribute" "dist" (if windows? "hello.exe" "hello"))
     (define built (accesskit-libraries (build-path rally-dir "native" "rally-accesskit" "target" "release")))
     ;; one that a package installed goes along too
     (define installed? (for/or ([d (get-lib-search-dirs)]) (pair? (accesskit-libraries d))))
     (check-equal? (pair? (accesskit-libraries (build-path dir "dist"))) (or (pair? built) installed?) "the library is carried when there is one")
     (define env (environment-variables-copy (current-environment-variables)))
     (environment-variables-set! env #"RALLY_HOST" (string->bytes/utf-8 (symbol->string host)))
     (environment-variables-set! env #"RALLY_NO_ACTIVATE" #"1")
     (define-values (code out)
       (run (if windows? (build-path dir "dist" "hello.exe") (build-path dir "dist" "bin" "hello")) #:env env))
     (check-equal? (string-trim out) (format "~a #t" host))
     (check-equal? code 0))
   (lambda () (delete-directory/files dir))))
