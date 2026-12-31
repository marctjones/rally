#lang racket/base
;; The licence texts that a packaged program carries (rally #508): of every crate in a library that was built here, of the package that brought
;; one built, and of Rally and Racket. What cargo says is asked only where this machine has cargo.
(require "temp.rkt" rackunit pkg/lib racket/file racket/list racket/runtime-path racket/string "../rally-bundle/notices.rkt"
         (submod "../rally-bundle/notices.rkt" checks) "../rally-bundle/build.rkt" "../rally-bundle/description.rkt")
(define-runtime-path main "../rally/main.rkt")
(define dir (make-temporary-file "rally-notices-~a" 'directory))
(define windows? (eq? (system-type 'os) 'windows))
(define cargo? (and (find-executable-path (if windows? "cargo.exe" "cargo")) (find-executable-path (if windows? "rustc.exe" "rustc")) #t))
(define (names folder) (map path->string (directory-list folder)))

(when cargo?
  (test-case "each crate that is linked into a library has its texts, or its project has"
    (for ([library '(skia accesskit webpage webpage webpage)] [shared '("skia" "accesskit" "rally" "rally" "rally")]
          [target '("x86_64-unknown-linux-gnu" "x86_64-unknown-linux-gnu" "x86_64-unknown-linux-gnu" "aarch64-apple-darwin" "x86_64-pc-windows-msvc")])
      (define folder (build-path dir (format "~a-~a" library target)))
      (write-library-notices! library folder #:target target)
      (define there (names folder))
      (define told (file->string (build-path folder "README.txt")))
      (check-true (> (length (linked-crates library target)) 3))
      (for ([crate (in-list (linked-crates library target))])
        (define-values (name version) (values (dependency-name crate) (dependency-version crate)))
        (check-true (string-contains? told (format "~a ~a\n" name version)) (format "~a is not told of" name))
        (check-true (or (string-prefix? name shared) (regexp-match? #rx"^(objc2|block2|dispatch2|dlopen2|webview2)" name) (pair? (member (format "~a-~a" name version) there))) (format "~a has no text" name)))
      (check-not-false (member "rust-standard-library" there))
      (check-true (> (length (names (build-path folder shared))) 0))))
  (test-case "Skia's texts are those of what is in the library of that system"
    (define (skia-texts target)
      (define folder (build-path dir target))
      (write-library-notices! 'skia folder #:target target)
      (names (build-path folder "skia")))
    (define mac (skia-texts "aarch64-apple-darwin"))
    (define linux (skia-texts "aarch64-unknown-linux-gnu"))
    (define windows (skia-texts "x86_64-pc-windows-msvc"))
    (check-equal? (remove* linux mac) '("LICENSE.spider-symbol"))
    (check-equal? (remove* linux windows) '("LICENSE.d3d12-memory-allocator" "LICENSE.expat" "LICENSE.spirv-cross"))))

(test-case "a packaged program has the texts of what went into it"
  (display-lines-to-file (list "#lang racket/base" (format "~s" `(require (file ,(path->string (simplify-path main)))))) (build-path dir "tried.rkt"))
  (define a (datum->app '((program "tried.rkt") (name "Tried") (identifier "org.example.tried") (version "1.0")) dir))
  (define-values (work made) (values (build-path dir "work") (build-path dir "made")))
  (make-directory work)
  (assemble-program! a (if windows? "tried.exe" "tried") work made #:gui? #f)
  (define carried
    (remove-duplicates
     (for*/list ([f (in-directory made)] [m (in-value (regexp-match #rx"rally_(skia|accesskit|sandbox|webpage)(-[0-9]+)?([.](so|dll|dylib|exe))?$" (path->string f)))] #:when m) (cadr m))))
  (check-not-false (member "skia" carried) "the program carries the library that draws")
  (define folder (build-path dir "licenses"))
  (write-program-notices! made folder)
  (check-equal? (sort (names folder) string<?) (sort (list* "README.txt" "racket" "rally" carried) string<?))
  (check-equal? (sort (names (build-path folder "rally")) string<?) '("Inter-OFL.txt" "LICENSE" "THIRD-PARTY-NOTICES.md"))
  (check-true (> (length (names (build-path folder "racket"))) 0))
  ;; what is in Racket's program and not in its own licence files, whose LICENSE.txt this looks at too: once Racket has them, ours can go
  (when (eq? (system-type 'vm) 'chez-scheme)
    (define of-racket (apply string-append (for/list ([f (in-list (directory-list (build-path folder "racket") #:build? #t))] #:when (file-exists? f)) (file->string f))))
    (for ([(file said) (in-hash (hash "LICENSE.lz4" "Yann Collet" "LICENSE.nanopass" "Dipanwita Sarkar" "LICENSE.zlib" "Jean-loup Gailly"
                                      "NOTICE" "Cisco Systems" "LICENSE.decint" "Case Van Horsen" "LICENSE.unicode" "UNICODE LICENSE V3"
                                      "NOTICES-IN-FILES.txt" "Olin Shivers"))])
      (check-true (string-contains? (file->string (build-path folder "racket" "chez-scheme" file)) said) file))
    (check-false (string-contains? of-racket "Yann Collet") "Racket's own files have the notice of LZ4 now"))
  (for ([library (in-list carried)])
    (check-true (file-exists? (build-path folder library "README.txt")))
    (check-true (> (length (names (build-path folder library))) 2) library))
  (check-true (file-exists? (build-path folder "skia" "skia" "LICENSE.skia")))
  (check-regexp-match #rx"skia  +the library that draws" (file->string (build-path folder "README.txt"))))

(test-case "a copy of an installed library is known by its content, and the sandbox's program by its own name"
  (define installed   ; library, the package's file and its texts
    (for*/list ([scope (in-list '(user installation))]
                [package (in-list (parameterize ([current-pkg-scope scope]) (installed-pkg-names)))]
                [m (in-value (regexp-match #rx"^rally-(skia|accesskit|sandbox|webpage)-.*-[0-9]+$" package))] #:when m
                [folder (in-value (parameterize ([current-pkg-scope scope]) (pkg-directory package)))] #:when folder
                [f (in-list (directory-list folder #:build? #t))] #:when (regexp-match? #rx"-[0-9]+[.](so|dylib|dll)$" (path->string f)))
      (list (cadr m) f (build-path folder "licenses"))))
  (define program (build-path dir "copied"))
  (make-directory program)
  (for ([i (in-list installed)])
    (define-values (_folder file _directory?) (split-path (cadr i)))
    (copy-file (cadr i) (build-path program (if (member (car i) '("sandbox" "webpage"))
                                                (string-append "rally_" (car i) (if windows? ".exe" ""))
                                                (regexp-replace #rx"-[0-9]+[.]" (path->string file) ".")))
               #t))
  (define folder (build-path dir "copied-licenses"))
  ;; without cargo: the texts are the packages'
  (define path (getenv "PATH"))
  (dynamic-wind (lambda () (putenv "PATH" ""))
                (lambda () (write-program-notices! program folder))
                (lambda () (putenv "PATH" path)))
  (for ([i (in-list installed)])
    (check-equal? (sort (names (build-path folder (car i))) string<?) (sort (names (caddr i)) string<?) (car i))))
