#lang racket/base
;; The packages that bring Rally's two native libraries already built, one for each library and platform (rally #338, #90):
;;
;;   rally-accesskit-<platform>          screen readers on Linux and Windows (native/rally-accesskit)
;;   rally-platform-sqlite-<platform>    rally/platform/search
;;
;;   racket tools/native-packages.rkt --dest DIR [--sqlite-source DIR] [platform ...]
;;
;; Without a platform it makes every one that this machine can. Each package becomes a folder in DIR and a zip beside it with
;; its checksum, which is what a catalog takes. It holds the library, an info.rkt that has raco pkg install put the library
;; among Racket's own, and the notices of what is linked into it.
;;
;; Linux and Windows are built with zig as the C compiler and linker, from any system: a build for Linux then runs with an
;; older glibc (2.28, of 2018) and needs none of the building machine's libraries. That takes
;;   pip install ziglang cargo-zigbuild      and, for AccessKit, rustup target add <the Rust targets below>
;; A Mac's SQLite is built on a Mac, by its own cc. AccessKit is not used there.
(require racket/contract/base racket/cmdline racket/file racket/list racket/path racket/port racket/pretty racket/runtime-path
         racket/string racket/system file/sha1 json pkg/lib
         "../rally-platform/rally/platform/tools/build-sqlite.rkt" (only-in "../rally-platform/rally/platform/private/sqlite-ffi.rkt" sqlite-library-file-name))
(provide
 (contract-out
  [platforms (listof platform?)]
  [platform-name (-> platform? string?)]
  [package-info (-> string? platform? string? string? (or/c symbol? list?) list?)]))

(define-runtime-path crate "../native/rally-accesskit")
(define version "0.1")

;; spec: as Racket names it, for #:platform and install-platform. rust: cargo's target, or #f for no AccessKit; glibc: the
;; oldest that will do, or #f; cc: zig's target or the arguments of a Mac's cc.
(struct platform (name spec os rust glibc cc))
(define platforms
  (list (platform "x86_64-linux" "x86_64-linux" 'unix "x86_64-unknown-linux-gnu" "2.28" "x86_64-linux-gnu.2.28")
        (platform "aarch64-linux" "aarch64-linux" 'unix "aarch64-unknown-linux-gnu" "2.28" "aarch64-linux-gnu.2.28")
        (platform "win32-x86_64" "win32\\x86_64" 'windows "x86_64-pc-windows-gnu" #f "x86_64-windows-gnu")
        (platform "win32-arm64" "win32\\arm64" 'windows "aarch64-pc-windows-gnullvm" #f "aarch64-windows-gnu")
        (platform "aarch64-macosx" "aarch64-macosx" 'macosx #f #f '("-arch" "arm64" "-mmacosx-version-min=11.0"))
        (platform "x86_64-macosx" "x86_64-macosx" 'macosx #f #f '("-arch" "x86_64" "-mmacosx-version-min=10.13"))))
(define (here? p) (eq? (eq? (platform-os p) 'macosx) (eq? (system-type) 'macosx)))

(define (fail fmt . args) (raise-user-error 'native-packages (apply format fmt args)))
(define (program name) (or (find-executable-path name) (fail "~a is not on PATH" name)))
(define (run! . command)
  (unless (apply system* command) (fail "failed: ~a" (string-join (map (lambda (x) (format "~a" x)) command)))))

;; ---- the libraries -------------------------------------------------------------------------------------

(define (build-accesskit p work)
  (define target (platform-rust p))
  (define out (build-path work "cargo"))
  (parameterize ([current-directory crate])
    (run! (program "cargo") "zigbuild" "--release" "--locked" "--target-dir" out
          "--target" (if (platform-glibc p) (string-append target "." (platform-glibc p)) target)))
  (build-path out target "release" (if (eq? (platform-os p) 'windows) "rally_accesskit.dll" "librally_accesskit.so")))

(define (build-sqlite-for p source work)
  (define os (platform-os p))
  (define out (build-path work (platform-name p) (sqlite-library-file-name os)))
  (make-directory* (path-only out))
  (define compiler (if (eq? os 'macosx)
                       (cons (program "cc") (platform-cc p))
                       (list (program "python3") "-m" "ziglang" "cc" "-target" (platform-cc p) "-s")))
  (parameterize ([current-directory (path-only out)])
    (apply run! (compile-command (check-source! source) out compiler #:os os)))
  out)

;; ---- what is linked into AccessKit's, from cargo --------------------------------------------------------

(struct dependency (name version license authors folder))
;; The crates that go into the library for target: what runs, and not what builds.
(define (dependencies target)
  (define (cargo . args)
    (define out (open-output-string))
    (parameterize ([current-output-port out] [current-directory crate]) (apply run! (program "cargo") args))
    (get-output-string out))
  (define used   ; name and version
    (for/hash ([line (in-list (string-split (cargo "tree" "--locked" "--target" target "-e" "normal,no-proc-macro" "--prefix" "none" "-f" "{p}") "\n"))]
               #:when (non-empty-string? line))
      (define words (string-split line))
      (values (cons (car words) (substring (cadr words) 1)) #t)))
  (define found (hash-ref (string->jsexpr (cargo "metadata" "--locked" "--format-version" "1" "--filter-platform" target)) 'packages))
  (sort (for/list ([c (in-list found)]
                   #:when (hash-ref used (cons (hash-ref c 'name) (hash-ref c 'version)) #f)
                   #:unless (equal? (hash-ref c 'name) "rally-accesskit"))
          (dependency (hash-ref c 'name) (hash-ref c 'version) (hash-ref c 'license)
                      (hash-ref c 'authors) (path-only (hash-ref c 'manifest_path))))
        string<? #:key dependency-name))

(define (notice-files folder)
  (for/list ([f (in-list (directory-list folder #:build? #t))]
             #:when (and (file-exists? f) (regexp-match? #rx"(?i:^(licen[cs]e|copying|copyright|notice|unlicense))" (path->string (file-name-from-path f)))))
    f))
;; A folder of the notices, one of its own for each crate that has any. AccessKit's crates come without theirs, so the texts
;; of its project are kept in native/rally-accesskit/licenses. Raises for any other crate that has none.
(define (write-notices! folder crates)
  (define (keep! files name)
    (make-directory* (build-path folder name))
    (for ([f (in-list files)]) (copy-file f (build-path folder name (file-name-from-path f)))))
  (define accesskit? (lambda (d) (string-prefix? (dependency-name d) "accesskit")))
  (keep! (notice-files (build-path crate "licenses")) "accesskit")
  (for ([d (in-list crates)] #:unless (accesskit? d))
    (define files (notice-files (dependency-folder d)))
    (when (null? files) (fail "~a ~a has no licence text; add it" (dependency-name d) (dependency-version d)))
    (keep! files (format "~a-~a" (dependency-name d) (dependency-version d))))
  ;; Rust's standard library is linked in as well
  (define sysroot (string-trim (with-output-to-string (lambda () (run! (program "rustc") "--print" "sysroot")))))
  (define rust (build-path sysroot "share" "doc" "rust" "COPYRIGHT-library.html"))
  (unless (file-exists? rust) (fail "no ~a: rustup's toolchain has it" rust))
  (keep! (list rust) "rust-standard-library")
  (with-output-to-file (build-path folder "README.txt")
    (lambda ()
      (printf "librally_accesskit is Rally's, under the MIT licence, and has these linked into it.\nEach one's own texts are in the folder of its name; AccessKit's crates share one.\n\n")
      (for ([d (in-list crates)])
        (printf "~a ~a\n    ~a\n~a" (dependency-name d) (dependency-version d) (dependency-license d)
                (if (null? (dependency-authors d)) "" (format "    ~a\n" (string-join (dependency-authors d) ", ")))))
      (printf "Rust's standard library\n    MIT OR Apache-2.0, and others for parts of it\n"))))

;; ---- a package -------------------------------------------------------------------------------------------

;; The info.rkt's definitions for the package name with the library file, whose licence is license, an SPDX expression as
;; Racket writes one.
(define (package-info name p file description license)
  `((define collection ,name)
    (define version ,version)
    (define deps '("base"))
    (define pkg-desc ,description)
    (define pkg-authors '("marctjones"))
    (define license ',license)
    (define install-platform ,(platform-spec p))
    (define copy-foreign-libs '(,file))))

(define (make-package! dest name p library description license notices!)
  (define folder (build-path dest name))
  (when (directory-exists? folder) (fail "~a is already there" folder))
  (make-directory* folder)
  (define file (path->string (file-name-from-path library)))
  (copy-file library (build-path folder file))
  (with-output-to-file (build-path folder "info.rkt")
    (lambda ()
      (printf "#lang info\n;; Made by tools/native-packages.rkt in Rally's repository\n")
      (for ([d (in-list (package-info name p file description license))]) (pretty-write d))))
  (notices! (build-path folder "licenses"))
  (parameterize ([current-directory dest] [current-pkg-scope 'user])
    (pkg-create 'zip folder #:dest dest #:quiet? #t))
  (printf "~a  ~a\n" (call-with-input-file (build-path dest (string-append name ".zip")) sha1) name))

(define (make-for! p dest work sqlite-source)
  (when (platform-rust p)
    (define crates (dependencies (platform-rust p)))
    (make-package! dest (string-append "rally-accesskit-" (platform-name p)) p (build-accesskit p work)
                   (format "Rally's screen reader library (AccessKit) for ~a" (platform-name p))
                   ;; Rally's, AccessKit's (whose parts from Chromium are BSD's), and what the crates below it add: licenses/README.txt
                   '(MIT AND ((Apache-2.0 OR MIT) AND (BSD-3-Clause AND (Unicode-3.0 AND Zlib))))
                   (lambda (folder) (write-notices! folder crates))))
  (when sqlite-source
    (make-package! dest (string-append "rally-platform-sqlite-" (platform-name p)) p (build-sqlite-for p sqlite-source work)
                   (format "SQLite ~a with FTS5, for rally/platform/search, for ~a" (sqlite-version) (platform-name p))
                   'blessing
                   (lambda (folder)
                     (make-directory* folder)
                     (with-output-to-file (build-path folder "README.txt")
                       (lambda () (printf "SQLite ~a is in the public domain: https://www.sqlite.org/copyright.html\n" (sqlite-version))))))))

(module+ main
  (define dest #f) (define sqlite-source #f)
  (define names
    (command-line
     #:program "native-packages"
     #:once-each
     [("--dest") dir "Where the packages go" (set! dest (path->complete-path dir))]
     [("--sqlite-source") dir "The folder of SQLite's sqlite3.c, of the version that build-sqlite pins; without it no SQLite is built"
                          (set! sqlite-source (path->complete-path dir))]
     #:args names names))
  (unless dest (fail "--dest is needed"))
  (define chosen
    (if (null? names)
        (filter here? platforms)
        (for/list ([n (in-list names)])
          (or (findf (lambda (p) (equal? (platform-name p) n)) platforms)
              (fail "no platform ~a; there are ~a" n (string-join (map platform-name platforms) ", "))))))
  (make-directory* dest)
  (define work (make-temporary-directory "rally-native-~a"))
  (dynamic-wind void
                (lambda () (for ([p (in-list chosen)]) (make-for! p dest work sqlite-source)))
                (lambda () (delete-directory/files work))))
