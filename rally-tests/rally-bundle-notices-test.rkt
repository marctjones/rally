#lang racket/base
;; The licence texts that a packaged program carries (rally #508): of every crate in a library that was built here, of the package that brought
;; one built, and of Rally and Racket. What cargo says is asked only where this machine has cargo.
(require "temp.rkt" rackunit racket/file racket/list racket/runtime-path racket/string "../rally-bundle/notices.rkt"
         (submod "../rally-bundle/notices.rkt" checks) "../rally-bundle/build.rkt" "../rally-bundle/description.rkt")
(define-runtime-path main "../rally/main.rkt")
(define dir (make-temporary-file "rally-notices-~a" 'directory))
(define windows? (eq? (system-type 'os) 'windows))
(define cargo? (and (find-executable-path (if windows? "cargo.exe" "cargo")) (find-executable-path (if windows? "rustc.exe" "rustc")) #t))
(define (names folder) (map path->string (directory-list folder)))

(when cargo?
  (test-case "each crate that is linked into a library has its texts, or its project has"
    (for ([library '(skia accesskit)] [shared '("skia" "accesskit")] [target '("x86_64-unknown-linux-gnu" "x86_64-unknown-linux-gnu")])
      (define folder (build-path dir shared))
      (write-library-notices! library folder #:target target)
      (define there (names folder))
      (define told (file->string (build-path folder "README.txt")))
      (check-true (> (length (linked-crates library target)) 3))
      (for ([crate (in-list (linked-crates library target))])
        (define-values (name version) (values (dependency-name crate) (dependency-version crate)))
        (check-true (string-contains? told (format "~a ~a\n" name version)) (format "~a is not told of" name))
        (check-true (or (string-prefix? name shared) (pair? (member (format "~a-~a" name version) there))) (format "~a has no text" name)))
      (check-not-false (member "rust-standard-library" there))
      (check-true (> (length (names (build-path folder shared))) 0)))))

(test-case "a packaged program has the texts of what went into it"
  (display-lines-to-file (list "#lang racket/base" (format "~s" `(require (file ,(path->string (simplify-path main)))))) (build-path dir "tried.rkt"))
  (define a (datum->app '((program "tried.rkt") (name "Tried") (identifier "org.example.tried") (version "1.0")) dir))
  (define-values (work made) (values (build-path dir "work") (build-path dir "made")))
  (make-directory work)
  (assemble-program! a (if windows? "tried.exe" "tried") work made #:gui? #f)
  (define carried
    (remove-duplicates
     (for*/list ([f (in-directory made)] [m (in-value (regexp-match #rx"rally_(skia|accesskit|sandbox)(-[0-9]+)?[.](so|dll|dylib)$" (path->string f)))] #:when m) (cadr m))))
  (check-not-false (member "skia" carried) "the program carries the library that draws")
  (for ([f (in-directory made)] #:when (regexp-match? #rx"(?i:licen|copying|copyright|notice|ofl)" (path->string f))) (printf "BEFORE ~a\n" f))
  (define folder (build-path dir "licenses"))
  (write-program-notices! made folder)
  (for* ([d (names folder)] #:when (directory-exists? (build-path folder d))) (printf "AFTER ~a: ~a files\n" d (for/sum ([f (in-directory (build-path folder d))]) (if (file-exists? f) 1 0))))
  (check-equal? (sort (names folder) string<?) (sort (list* "README.txt" "racket" "rally" carried) string<?))
  (check-equal? (sort (names (build-path folder "rally")) string<?) '("Inter-OFL.txt" "LICENSE" "THIRD-PARTY-NOTICES.md"))
  (check-true (> (length (names (build-path folder "racket"))) 0))
  (for ([library (in-list carried)])
    (check-true (file-exists? (build-path folder library "README.txt")))
    (check-true (> (length (names (build-path folder library))) 2) library))
  (check-true (file-exists? (build-path folder "skia" "skia" "LICENSE.skia")))
  (check-regexp-match #rx"skia  +the library that draws" (file->string (build-path folder "README.txt"))))
