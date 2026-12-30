#lang racket/base
;; A packaged program takes Rally's native files from its own folder or from Racket's libraries, and never from the place where they would be
;; on the machine it was made on (rally/platform/private/built-file.rkt). Each module that has such a file is compiled from a copy of Rally's
;; sources with nothing built in it and packaged; then files are put where the copy was. With them built, the program carries that.
(require "temp.rkt" rackunit racket/file racket/path racket/port racket/runtime-path racket/string racket/system compiler/find-exe)
(define-runtime-path rally-dir "..")

(define dir (simplify-path (make-temporary-file "rally-carried-~a" 'directory)))
(define windows? (eq? (system-type 'os) 'windows))
(define copy (build-path dir "sources"))
(define exe (if windows? "carried.exe" "carried"))
(define library-prefix (if windows? "" "lib"))
(define ending (bytes->string/utf-8 (system-type 'so-suffix)))
(define (library-name name) (string-append library-prefix name ending))

;; what each module's file is called, from Rally's folder
(define places
  (list (build-path "native" "rally-skia" "target" "release" (library-name "rally_skia"))
        (build-path "native" "rally-accesskit" "target" "release" (library-name "rally_accesskit"))
        (build-path "native" "rally-sandbox" "target" "release" (if windows? "rally_sandbox.exe" "rally_sandbox"))
        (build-path "native" "rally-webpage" "target" "release" (if windows? "rally_webpage.exe" "rally_webpage"))
        (build-path "rally" "platform" "native" (system-library-subpath #f) (library-name "sqlite3-rally"))))

(define (run program . arguments)
  (define out (open-output-string))
  (define env (environment-variables-copy (current-environment-variables)))
  (for ([name (in-list (environment-variables-names env))] #:when (regexp-match? #rx#"^RALLY_" name)) (environment-variables-set! env name #f))
  (define code
    (parameterize ([current-output-port out] [current-error-port out] [current-input-port (open-input-string "")]
                   [current-directory dir] [current-environment-variables env])
      (apply system*/exit-code program arguments)))
  (values code (get-output-string out)))
(define (raco . arguments)
  (define-values (code out) (apply run (find-exe) "-N" "raco" "-l-" "raco" arguments))
  (check-equal? code 0 (format "raco ~a: ~a" (string-join arguments) out)))

(define (copy-sources!)
  (for ([folder (in-list '("rally/platform" "rally/private" "rally-text"))])
    (define from (build-path rally-dir folder))
    (for ([file (in-directory from (lambda (d) (not (regexp-match? #rx"(compiled|doc|tests|scribblings)$" (path->string d)))))]
          #:when (and (file-exists? file) (regexp-match? #rx"[.](rkt|rktd|ttf|otf|manifest)$" (path->string file))))
      (define to (build-path copy folder (find-relative-path (simplify-path (path->complete-path from)) (simplify-path (path->complete-path file)))))
      (make-directory* (path-only to))
      (copy-file file to)))
  (copy-file (build-path rally-dir "info.rkt") (build-path copy "info.rkt")))      ; it has the version


;; says which file each of the modules has built by itself, or #f
(define (write-program!)
  (define (module-at . parts) `(file ,(path->string (apply build-path copy "rally" parts))))
  (with-output-to-file (build-path dir "carried.rkt") #:exists 'truncate
    (lambda ()
      (displayln "#lang racket/base")
      (for ([m (in-list (list (list 'skia (module-at "private" "drawing" "skia" "library.rkt"))
                              (list 'accesskit (module-at "private" "host" "native" "accesskit.rkt"))
                              (list 'sandbox (module-at "platform" "private" "sandbox.rkt"))
                              (list 'webpage (module-at "platform" "web-page.rkt"))
                              (list 'sqlite (module-at "platform" "private" "sqlite-ffi.rkt"))))])
        (writeln `(require (only-in (submod ,(cadr m) built) [built ,(car m)]))))
      (writeln '(write (map (lambda (p) (and p (path->string (simplify-path p)))) (list skia accesskit sandbox webpage sqlite)))))))
(define (package!)
  (raco "make" "carried.rkt")
  (raco "exe" "-o" exe "carried.rkt")
  (delete-directory/files (build-path dir "dist") #:must-exist? #f)
  (raco "distribute" "dist" exe))
(define (said program)
  (define-values (code out) (run program))
  (check-equal? code 0 out)
  (with-handlers ([exn:fail:read? (lambda (_) out)]) (read (open-input-string out))))
(define (packaged) (if windows? (build-path dir "dist" exe) (build-path dir "dist" "bin" exe)))
(define (plant!)
  (for ([place (in-list places)])
    (define file (build-path copy place))
    (make-directory* (path-only file))
    (display-to-file "no library" file #:exists 'truncate)))

(test-case "a program that carries none of Rally's own files doesn't look where it was made"
  (copy-sources!)
  (write-program!)
  (package!)
  (plant!)
  (check-equal? (said (packaged)) '(#f #f #f #f #f))
  ;; nor does one that raco exe made and nothing else
  (check-equal? (said (build-path dir exe)) '(#f #f #f #f #f)))

(test-case "one that carries them takes them from its own folder"
  (package!)
  (define found (said (packaged)))
  (check-equal? (length found) 5)
  (for ([file (in-list found)] [place (in-list places)])
    (check-true (and (string? file) (string-prefix? file (path->string (build-path dir "dist")))) (format "~a: ~a" place file))
    (check-true (or (file-exists? file) (directory-exists? file)) (format "~a" file))))
