#lang racket/base
;; The licence texts that a program has to carry: of Rally, of Racket, and of everything that is linked into Rally's native libraries
;; (rally #508). rally-tools/native-packages.rkt puts the same ones into the packages that bring those libraries built.
;;
;;   (write-program-notices! program folder)    finds Rally's libraries in the finished program, a folder, and writes the texts for them.
;;       A library that a package installed has its texts in that package, also under a name without the number of its set.
;;       For one built here cargo is asked what is in it
;;   (write-library-notices! 'skia folder)      those of one library of native/ alone, for a program put together in another way
;;
;; What else the program brings, such as another package's library or a picture, is its author's to add.
(require racket/contract/base racket/file racket/list racket/path racket/port racket/runtime-path racket/string racket/system json
         pkg/lib setup/dirs)
(provide
 (contract-out
  [write-program-notices! (-> path-string? path-string? void?)]
  [write-library-notices! (->* ((or/c 'skia 'accesskit 'sandbox 'webpage) path-string?) (#:target string? #:microsoft? boolean?) void?)]))
(module+ checks (provide linked-crates (struct-out dependency)))     ; rally-tests/rally-bundle-notices-test.rkt

(define-runtime-path rally-folder "..")
(define-runtime-path native-folder "../native")
(define-runtime-path chez-folder "licenses/chez-scheme")     ; what the licence files of Racket 9.3 and 9.4 leave out of what is in its program

(define (fail fmt . args) (raise-user-error 'notices "~a" (apply format fmt args)))
(define (output-of program . args)
  (define file (or (find-executable-path (if (eq? (system-type 'os) 'windows) (string-append program ".exe") program))
                   (fail "~a is not on PATH. It says what is linked into a library that was built here, whose licence texts go along" program)))
  (define out (open-output-string))
  (unless (parameterize ([current-output-port out]) (apply system* file args))
    (fail "failed: ~a" (string-join (cons program args))))
  (get-output-string out))

;; ---- what is linked into a library of Rust's, from cargo --------------------------------------------------

;; folder: its crate in native/. shared: the project whose texts are kept in the crate's licenses/, because its crates come
;; without them; theirs?: which crates those are, by name
(struct library (folder file shared theirs?))
(define libraries
  (hasheq 'skia (library "rally-skia" "librally_skia" "skia" (lambda (name) (string-prefix? name "skia-")))   ; rust-skia's crates, and in them Skia itself with the C libraries it is built with
          'accesskit (library "rally-accesskit" "librally_accesskit" "accesskit" (lambda (name) (string-prefix? name "accesskit")))
          'sandbox (library "rally-sandbox" "rally_sandbox" "rally" (lambda (_name) #f))
          'webpage (library "rally-webpage" "rally_webpage" "rally" (lambda (name) (regexp-match? #rx"^(objc2.*|block2|dispatch2|dlopen2|webview2-com.*)$" name)))))

(struct dependency (name version license authors folder))
;; The crates that go into the library for target: what runs, and not what builds.
(define (linked-crates which target)
  (define folder (library-folder (hash-ref libraries which)))
  (define (cargo . args)
    (parameterize ([current-directory (build-path native-folder folder)]) (apply output-of "cargo" args)))
  (define used   ; name and version
    (for/hash ([line (in-list (string-split (cargo "tree" "--locked" "--target" target "-e" "normal,no-proc-macro" "--prefix" "none" "-f" "{p}") "\n"))]
               #:when (non-empty-string? line))
      (define words (string-split line))
      (values (cons (car words) (substring (cadr words) 1)) #t)))
  (define found (hash-ref (string->jsexpr (cargo "metadata" "--locked" "--format-version" "1" "--filter-platform" target)) 'packages))
  (sort (for/list ([c (in-list found)]
                   #:when (hash-ref used (cons (hash-ref c 'name) (hash-ref c 'version)) #f)
                   #:unless (equal? (hash-ref c 'name) folder))
          (dependency (hash-ref c 'name) (hash-ref c 'version) (hash-ref c 'license)
                      (hash-ref c 'authors) (path-only (hash-ref c 'manifest_path))))
        string<? #:key dependency-name))

(define (notice-files folder)
  (for/list ([f (in-list (directory-list folder #:build? #t))]
             #:when (and (file-exists? f) (regexp-match? #rx"(?i:^(licen[cs]e|copying|copyright|notice|unlicense))" (path->string (file-name-from-path f)))))
    f))

;; cargo's name for this computer
(define (own-target) (cadr (or (regexp-match #rx"host: ([^\r\n]+)" (output-of "rustc" "-vV")) (fail "rustc does not name its host"))))

;; Writes a folder of the notices, one of its own for each crate that has any. Raises for a crate that has none and is not `theirs?`.
;; microsoft?: whether Microsoft's runtime is linked in
(define (write-library-notices! which folder #:target [target (own-target)] #:microsoft? [microsoft? #f])
  (define l (hash-ref libraries which))
  (define crates (linked-crates which target))
  (define (keep! files name)
    (make-directory* (build-path folder name))
    (for ([f (in-list files)]) (copy-file f (build-path folder name (file-name-from-path f)))))
  ;; Expat is built with every Skia, but only in Windows' library is any of it left (looked for in the six libraries of set 13; #574)
  ;; What Skia draws with Direct3D with is in Windows' alone
  ;; Spider Symbol is a font of a few hundred bytes in what Skia has for macOS alone (src/utils/mac/SkCTFont.cpp)
  (define (in-it? file)
    (define name (path->string (file-name-from-path file)))
    (cond [(regexp-match? #rx"(expat|spirv-cross|d3d12-memory-allocator)$" name) (regexp-match? #rx"windows" target)]
          [(regexp-match? #rx"(spider-symbol|objc2)$" name) (regexp-match? #rx"apple" target)]
          [(regexp-match? #rx"webview2" name) (regexp-match? #rx"windows" target)]     ; Microsoft's loader is linked in too, from its SDK
          [(regexp-match? #rx"dlopen2$" name) (regexp-match? #rx"linux" target)]
          [else #t]))
  (define shared (filter in-it? (notice-files (build-path native-folder (library-folder l) "licenses"))))
  (keep! shared (library-shared l))
  (for ([d (in-list crates)] #:unless ((library-theirs? l) (dependency-name d)))
    (define files (notice-files (dependency-folder d)))
    (when (null? files) (fail "~a ~a has no licence text; add it" (dependency-name d) (dependency-version d)))
    (keep! files (format "~a-~a" (dependency-name d) (dependency-version d))))
  ;; Rust's standard library is linked in as well
  (define rust (build-path (string-trim (output-of "rustc" "--print" "sysroot")) "share" "doc" "rust" "COPYRIGHT-library.html"))
  (unless (file-exists? rust) (fail "no ~a: rustup's toolchain has it" rust))
  (keep! (list rust) "rust-standard-library")
  (with-output-to-file (build-path folder "README.txt")
    (lambda ()
      (printf "~a is Rally's, under the MIT licence, and has these linked into it.\nEach one's own texts are in the folder of its name; those not there are in ~a.\n\n"
              (library-file l) (library-shared l))
      (for ([d (in-list crates)])
        (printf "~a ~a\n    ~a\n~a" (dependency-name d) (dependency-version d) (dependency-license d)
                (if (null? (dependency-authors d)) "" (format "    ~a\n" (string-join (dependency-authors d) ", "))))
        ;; that licence asks to say where the source is
        (when (regexp-match? #rx"MPL" (dependency-license d))
          (printf "    Its source, unchanged: https://crates.io/crates/~a/~a\n" (dependency-name d) (dependency-version d))))
      (when (eq? which 'skia)
        (printf "What Skia is built with\n    ~a\n"
                (string-join (for*/list ([f (in-list shared)] [name (in-value (cadr (regexp-match #rx"[.]([^.]+)$" (path->string f))))]
                                         #:unless (member name '("skia" "rust-skia" "libjpeg-turbo-ijg")))
                               name)
                             ", ")))
      (printf "Rust's standard library\n    MIT OR Apache-2.0, and others for parts of it\n")
      (when microsoft?
        (printf "Microsoft's C and C++ runtime libraries, from Visual Studio 2022\n    Microsoft's licence terms for Visual Studio, as redistributable code\n    Microsoft Corporation\n")))))

;; ---- a whole program --------------------------------------------------------------------------------------

(define library-names '(("rally_skia" . skia) ("rally_accesskit" . accesskit) ("rally_sandbox" . sandbox) ("rally_webpage" . webpage) ("sqlite3-rally" . sqlite)))
;; -> which of Rally's libraries the file is, by its name, with the number of its set, or #f without one; or #f
;; The sandbox and the web page are programs, which a package brings under a library's name and cargo builds under a program's
(define (named-library file)
  (define m (regexp-match #rx"^(?:lib)?(rally_skia|rally_accesskit|rally_sandbox|rally_webpage|sqlite3-rally)(?:-([0-9]+))?([.](?:so|dylib|dll|exe))?$"
                          (path->string (file-name-from-path file))))
  (define which (and m (cdr (assoc (cadr m) library-names))))
  (and which (or (memq which '(sandbox webpage)) (not (member (cadddr m) '(#f ".exe"))))
       (cons which (caddr m))))
;; A copy of a package's library under a name without the number is that package's
(define (native-library file)
  (define named (named-library file))
  (if (and named (not (cdr named)))
      (cons (car named) (installed-set (car named) file))
      named))

;; The folders of the installed packages that bring this library, with the number of each one's set
(define (library-packages which)
  (define name (regexp (format "^rally-~a-.*-([0-9]+)$" (if (eq? which 'sqlite) "platform-sqlite" which))))
  (for*/list ([scope (in-list '(user installation))]
              [package (in-list (parameterize ([current-pkg-scope scope]) (installed-pkg-names)))]
              [m (in-value (regexp-match name package))]
              #:when m
              [d (in-value (parameterize ([current-pkg-scope scope]) (pkg-directory package)))]
              #:when (and d (directory-exists? (build-path d "licenses"))))
    (cons (cadr m) d)))
;; -> the number of the set whose package has this very file, or #f
(define (installed-set which file)
  (for*/first ([p (in-list (library-packages which))]
               [f (in-list (directory-list (cdr p) #:build? #t))]
               #:when (and (file-exists? f) (equal? (named-library f) (cons which (car p))) (same-content? f file)))
    (car p)))
(define (same-content? a b)
  (and (= (file-size a) (file-size b))
       (call-with-input-file a (lambda (in-a) (call-with-input-file b (lambda (in-b) (equal? (sha256-bytes in-a) (sha256-bytes in-b))))))))

;; The folder of texts in the package that brought the library of that set
(define (package-notices which set)
  (define folder (for/first ([p (in-list (library-packages which))] #:when (equal? (car p) set)) (build-path (cdr p) "licenses")))
  (or folder (fail "the program carries Rally's ~a library, set ~a, and the package that has its licence texts is not installed" which set)))

(define (write-program-notices! program folder)
  (define found (remove-duplicates (filter values (for/list ([f (in-directory program)] #:when (file-exists? f)) (native-library f)))))
  (when (directory-exists? folder) (fail "~a is already there" folder))
  (define (put! from . to)
    (define file (apply build-path folder to))
    (make-parent-directory* file)
    (copy-file from file))
  (for ([name (in-list '("LICENSE" "THIRD-PARTY-NOTICES.md"))]) (put! (build-path rally-folder name) "rally" name))
  (put! (build-path rally-folder "rally" "private" "drawing" "fonts" "Inter-OFL.txt") "rally" "Inter-OFL.txt")
  (define share (find-share-dir))
  (for ([f (in-list (if share (directory-list share) '()))] #:when (regexp-match? #rx"^LICENSE" (path->string f)))
    (put! (build-path share f) "racket" f))
  (when (eq? (system-type 'vm) 'chez-scheme)
    (for ([f (in-list (directory-list chez-folder))]) (put! (build-path chez-folder f) "racket" "chez-scheme" f)))
  (for ([l (in-list found)])
    (define which (car l))
    (define to (build-path folder (symbol->string which)))
    (cond [(directory-exists? to) (void)]       ; both the one built here and the one installed went in: the same sources, but for a set in the making
          [(cdr l) (copy-directory/files (package-notices which (cdr l)) to)]
          [(eq? which 'sqlite)
           (make-directory* to)
           (display-to-file "SQLite is in the public domain: https://www.sqlite.org/copyright.html\n" (build-path to "README.txt"))]
          [else (write-library-notices! which to)]))
  (display-to-file
   (string-append
    "The licences of what this program is made with.\n\n"
    "racket      Racket, which runs the program, with Chez Scheme, which it is built on\n"
    "rally       Rally, which shows its windows, with the icons and the font it draws with\n"
    (string-append* (for/list ([which (in-list (remove-duplicates (map car found)))])
                      (format "~a~a\n" (substring (format "~a            " which) 0 12)
                              (case which
                                [(skia) "the library that draws, and what is linked into it"]
                                [(accesskit) "the library for screen readers, and what is linked into it"]
                                [(sandbox) "the program that holds a worker in a sandbox, and what is linked into it"]
                                [(webpage) "the program that shows a web page, and what is linked into it"]
                                [else "SQLite, which searches"])))))
   (build-path folder "README.txt")))
