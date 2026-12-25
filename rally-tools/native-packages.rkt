#lang racket/base
;; The packages that bring Rally's native libraries already built, one for each library and platform (rally #338, #90):
;;
;;   rally-accesskit-<platform>-<set>          screen readers on Linux and Windows (native/rally-accesskit)
;;   rally-platform-sqlite-<platform>-<set>    rally/platform/search
;;   rally-sandbox-<platform>-<set>            the program that holds a sandboxed worker on Linux and Windows (native/rally-sandbox; rally #414), under the
;;                                             name of a library, since raco pkg and raco exe have a place for those and none for a program
;;   rally-skia-<platform>-<set>               drawing with Skia, on macOS with Metal (native/rally-skia; rally #373, #382)
;;
;; <set> is a number that the library file has in its name too, as librally_skia-10.so. Libraries that differ from published ones
;; need a new one: raco pkg updates an installed package only from the address it came from, so people get new libraries as
;; other packages, and two packages cannot both install a file of one name. The number is in
;; rally/platform/private/native-set.rktd, which the loaders and the workflows read; once the set is published, the addresses in info.rkt
;; follow it.
;;
;;   racket rally-tools/native-packages.rkt --dest DIR [--sqlite-source DIR] [--only accesskit|sandbox|sqlite|skia] [platform ...]
;;
;; Without a platform it makes every one that this machine can, and --only leaves the other libraries out. Each package becomes a folder in DIR and a zip beside it with
;; its checksum, which is what a catalog takes. It holds the library, an info.rkt that has raco pkg install put the library
;; among Racket's own, and the notices of what is linked into it.
;;
;; AccessKit, the sandbox and SQLite for Linux and Windows are built with zig as the C compiler and linker, from any system: a build for Linux then runs with an
;; older glibc (2.28, of 2018) and needs none of the building machine's libraries. That takes
;;   pip install ziglang cargo-zigbuild      and, for the first two, rustup target add <the Rust targets below>
;; A Mac's libraries are built on a Mac, SQLite by its own cc and Skia by cargo, which fetches a Skia built for it; the other kind
;; of Mac needs rustup target add <its target below>. AccessKit and the sandbox are not used there.
;;
;; Skia is linked by the system's own compiler, since the Skia that cargo fetches is made with the system's C++ library: on Linux for
;; the machine's own kind of processor, where it needs the glibc of the building machine or later, and the desktop's libstdc++,
;; Fontconfig and FreeType (to build it: libfontconfig-dev, libfreetype-dev); on Windows for both kinds. The one for Windows
;; has Microsoft's C++ runtime linked in, since a PC may be without it (rally #398). No Skia is published that way, so cargo compiles
;; Skia itself, which takes Visual Studio 2022 with its ARM64 compiler, LLVM, ninja, Python and git, and a short path for TMP.
(require racket/contract/base racket/cmdline racket/file racket/list racket/path racket/port racket/pretty racket/runtime-path
         racket/string racket/system file/sha1 json pkg/lib
         "../rally/platform/private/native-set.rkt" "../rally/platform/tools/build-sqlite.rkt" (only-in "../rally/platform/private/sqlite-ffi.rkt" sqlite-library-file-name))
(provide
 (contract-out
  [platforms (listof platform?)]
  [platform-name (-> platform? string?)]
  [package-info (-> string? platform? string? string? (or/c symbol? list?) list?)]))

(define-runtime-path accesskit "../native/rally-accesskit")
(define-runtime-path sandbox "../native/rally-sandbox")
(define-runtime-path skia "../native/rally-skia")
(define version (native-set version))
(define set (native-set set))

;; spec: as Racket names it, for #:platform and install-platform. rust: cargo's target, or #f for no AccessKit and no sandbox; glibc: the
;; oldest that will do, or #f; cc: zig's target or the arguments of a Mac's cc; skia: cargo's target.
(struct platform (name spec os rust glibc cc skia))
(define platforms
  (list (platform "x86_64-linux" "x86_64-linux" 'unix "x86_64-unknown-linux-gnu" "2.28" "x86_64-linux-gnu.2.28" "x86_64-unknown-linux-gnu")
        (platform "aarch64-linux" "aarch64-linux" 'unix "aarch64-unknown-linux-gnu" "2.28" "aarch64-linux-gnu.2.28" "aarch64-unknown-linux-gnu")
        (platform "win32-x86_64" "win32\\x86_64" 'windows "x86_64-pc-windows-gnu" #f "x86_64-windows-gnu" "x86_64-pc-windows-msvc")
        (platform "win32-arm64" "win32\\arm64" 'windows "aarch64-pc-windows-gnullvm" #f "aarch64-windows-gnu" "aarch64-pc-windows-msvc")
        (platform "aarch64-macosx" "aarch64-macosx" 'macosx #f #f '("-arch" "arm64" "-mmacosx-version-min=11.0") "aarch64-apple-darwin")
        (platform "x86_64-macosx" "x86_64-macosx" 'macosx #f #f '("-arch" "x86_64" "-mmacosx-version-min=10.13") "x86_64-apple-darwin")))
(define (here? p) (eq? (eq? (platform-os p) 'macosx) (eq? (system-type) 'macosx)))
(define (skia-here? p)
  (and (eq? (platform-os p) (system-type 'os))
       (or (not (eq? (platform-os p) 'unix)) (string-prefix? (platform-name p) (symbol->string (system-type 'arch))))))

(define (fail fmt . args) (raise-user-error 'native-packages "~a" (apply format fmt args)))
(define (program name)
  (or (find-executable-path (if (eq? (system-type 'os) 'windows) (string-append name ".exe") name)) (fail "~a is not on PATH" name)))
(define (run! . command)
  (unless (apply system* command) (fail "failed: ~a" (string-join (map (lambda (x) (format "~a" x)) command)))))

;; ---- the libraries -------------------------------------------------------------------------------------

;; The folder that has what cargo makes, with zig, of the crate in folder
(define (build-with-zig p work folder)
  (define target (platform-rust p))
  (define out (build-path work "cargo"))
  (parameterize ([current-directory folder])
    (run! (program "cargo") "zigbuild" "--release" "--locked" "--target-dir" out
          "--target" (if (platform-glibc p) (string-append target "." (platform-glibc p)) target)))
  (build-path out target "release"))
(define (build-accesskit p work)
  (build-path (build-with-zig p work accesskit) (if (eq? (platform-os p) 'windows) "rally_accesskit.dll" "librally_accesskit.so")))
(define (build-sandbox p work)
  (define windows? (eq? (platform-os p) 'windows))
  (define made (build-with-zig p work sandbox))
  (define named (build-path made (if windows? "rally_sandbox.dll" "librally_sandbox.so")))
  (copy-file (build-path made (if windows? "rally_sandbox.exe" "rally_sandbox")) named #t)
  named)

(define (build-skia p work)
  (define out (build-path work "skia"))
  (define env (environment-variables-copy (current-environment-variables)))
  (when (eq? (platform-os p) 'windows)
    (environment-variables-set! env (string->bytes/utf-8 (format "CARGO_TARGET_~a_RUSTFLAGS" (string-upcase (string-replace (platform-skia p) "-" "_"))))
                                #"-C target-feature=+crt-static"))
  (parameterize ([current-directory skia] [current-environment-variables env])
    (run! (program "cargo") "build" "--release" "--locked" "--target-dir" out "--target" (platform-skia p)))
  (build-path out (platform-skia p) "release"
              (case (platform-os p) [(windows) "rally_skia.dll"] [(macosx) "librally_skia.dylib"] [else "librally_skia.so"])))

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

;; ---- what is linked into a library of Rust's, from cargo --------------------------------------------------

(struct dependency (name version license authors folder))
;; The crates that go into the library in the folder crate for target: what runs, and not what builds.
(define (dependencies crate target)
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
                   #:unless (equal? (hash-ref c 'name) (path->string (file-name-from-path crate))))
          (dependency (hash-ref c 'name) (hash-ref c 'version) (hash-ref c 'license)
                      (hash-ref c 'authors) (path-only (hash-ref c 'manifest_path))))
        string<? #:key dependency-name))

(define (notice-files folder)
  (for/list ([f (in-list (directory-list folder #:build? #t))]
             #:when (and (file-exists? f) (regexp-match? #rx"(?i:^(licen[cs]e|copying|copyright|notice|unlicense))" (path->string (file-name-from-path f)))))
    f))
;; A folder of the notices, one of its own for each crate that has any. Some come without theirs, so the texts of the project
;; `shared` are kept in crate/licenses, for the dependencies that `theirs?` says. Raises for any other crate that has none.
;; microsoft?: whether Microsoft's runtime is linked in (build-skia)
(define (write-notices! folder crate library shared theirs? crates #:microsoft? [microsoft? #f])
  (define (keep! files name)
    (make-directory* (build-path folder name))
    (for ([f (in-list files)]) (copy-file f (build-path folder name (file-name-from-path f)))))
  (keep! (notice-files (build-path crate "licenses")) shared)
  (for ([d (in-list crates)] #:unless (theirs? d))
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
      (printf "~a is Rally's, under the MIT licence, and has these linked into it.\nEach one's own texts are in the folder of its name; those not there are in ~a.\n\n" library shared)
      (for ([d (in-list crates)])
        (printf "~a ~a\n    ~a\n~a" (dependency-name d) (dependency-version d) (dependency-license d)
                (if (null? (dependency-authors d)) "" (format "    ~a\n" (string-join (dependency-authors d) ", ")))))
      (printf "Rust's standard library\n    MIT OR Apache-2.0, and others for parts of it\n")
      (when microsoft?
        (printf "Microsoft's C and C++ runtime libraries, from Visual Studio 2022\n    Microsoft's licence terms for Visual Studio, as redistributable code\n    Microsoft Corporation\n")))))
(define (accesskit-crate? d) (string-prefix? (dependency-name d) "accesskit"))
;; rust-skia's crates, and in them Skia itself with the C libraries it is built with
(define (skia-crate? d) (string-prefix? (dependency-name d) "skia-"))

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

(define (make-package! dest library-name p library description license notices!)
  (define name (string-append library-name "-" (platform-name p) "-" set))
  (define folder (build-path dest name))
  (when (directory-exists? folder) (fail "~a is already there" folder))
  (make-directory* folder)
  (define file (path->string (path-replace-extension (file-name-from-path library) (bytes-append #"-" (string->bytes/utf-8 set) (path-get-extension library)))))
  (copy-file library (build-path folder file))
  (with-output-to-file (build-path folder "info.rkt")
    (lambda ()
      (printf "#lang info\n;; Made by rally-tools/native-packages.rkt in Rally's repository\n")
      (for ([d (in-list (package-info name p file description license))]) (pretty-write d))))
  (notices! (build-path folder "licenses"))
  (parameterize ([current-directory dest] [current-pkg-scope 'user])
    (pkg-create 'zip folder #:dest dest #:quiet? #t))
  (printf "~a  ~a\n" (call-with-input-file (build-path dest (string-append name ".zip")) sha1) name))

;; libraries: which of accesskit, sandbox, sqlite and skia to make, as symbols
(define (make-for! p dest work sqlite-source libraries)
  (when (and (memq 'accesskit libraries) (platform-rust p))
    (define crates (dependencies accesskit (platform-rust p)))
    (make-package! dest "rally-accesskit" p (build-accesskit p work)
                   (format "Rally's screen reader library (AccessKit) for ~a" (platform-name p))
                   ;; Rally's, AccessKit's (whose parts from Chromium are BSD's), and what the crates below it add: licenses/README.txt
                   '(MIT AND ((Apache-2.0 OR MIT) AND (BSD-3-Clause AND (Unicode-3.0 AND Zlib))))
                   (lambda (folder) (write-notices! folder accesskit "librally_accesskit" "accesskit" accesskit-crate? crates))))
  (when (and (memq 'sandbox libraries) (platform-rust p))
    (define crates (dependencies sandbox (platform-rust p)))
    (make-package! dest "rally-sandbox" p (build-sandbox p work)
                   (format "Rally's program that holds a sandboxed worker, for ~a" (platform-name p))
                   '(MIT AND (Apache-2.0 OR MIT))
                   (lambda (folder) (write-notices! folder sandbox "rally_sandbox" "rally" (lambda (_) #f) crates))))
  (when (and (memq 'skia libraries) (skia-here? p))
    (define crates (dependencies skia (platform-skia p)))
    (make-package! dest "rally-skia" p (build-skia p work)
                   (format "Rally's drawing library (Skia) for ~a" (platform-name p))
                   ;; Rally's and rust-skia's; Skia's; and Expat's, HarfBuzz's, ICU's, libjpeg-turbo's, libpng's, Wuffs' and zlib's
                   '(MIT AND (BSD-3-Clause AND (MIT-Modern-Variant AND (Unicode-3.0 AND (IJG AND (libpng-2.0 AND (Apache-2.0 AND Zlib)))))))
                   (lambda (folder) (write-notices! folder skia "librally_skia" "skia" skia-crate? crates
                                                    #:microsoft? (eq? (platform-os p) 'windows)))))
  (when (and (memq 'sqlite libraries) sqlite-source)
    (make-package! dest "rally-platform-sqlite" p (build-sqlite-for p sqlite-source work)
                   (format "SQLite ~a with FTS5, for rally/platform/search, for ~a" (sqlite-version) (platform-name p))
                   'blessing
                   (lambda (folder)
                     (make-directory* folder)
                     (with-output-to-file (build-path folder "README.txt")
                       (lambda () (printf "SQLite ~a is in the public domain: https://www.sqlite.org/copyright.html\n" (sqlite-version))))))))

(module+ main
  (define dest #f) (define sqlite-source #f) (define given-work #f) (define libraries '(accesskit sandbox sqlite skia))
  (define names
    (command-line
     #:program "native-packages"
     #:once-each
     [("--dest") dir "Where the packages go" (set! dest (path->complete-path dir))]
     [("--sqlite-source") dir "The folder of SQLite's sqlite3.c, of the version that build-sqlite pins; without it no SQLite is built"
                          (set! sqlite-source (path->complete-path dir))]
     [("--only") library "Make accesskit, sandbox, sqlite or skia and not the others"
                 (unless (member library '("accesskit" "sandbox" "sqlite" "skia")) (fail "no library ~a" library))
                 (set! libraries (list (string->symbol library)))]
     [("--work") dir "A new folder to compile in, removed at the end (default: a temporary one). Skia needs a short path on Windows"
                 (set! given-work (path->complete-path dir))]
     #:args names names))
  (unless dest (fail "--dest is needed"))
  (define chosen
    (if (null? names)
        (filter here? platforms)
        (for/list ([n (in-list names)])
          (or (findf (lambda (p) (equal? (platform-name p) n)) platforms)
              (fail "no platform ~a; there are ~a" n (string-join (map platform-name platforms) ", "))))))
  (when (equal? libraries '(skia))
    (for ([p (in-list chosen)] #:unless (skia-here? p)) (fail "Skia for ~a cannot be built on this machine" (platform-name p))))
  (make-directory* dest)
  (when given-work (make-directory given-work))   ; raises when it is there, as it is removed at the end
  (define work (or given-work (make-temporary-directory "rally-native-~a")))
  (dynamic-wind void
                (lambda () (for ([p (in-list chosen)]) (make-for! p dest work sqlite-source libraries)))
                (lambda () (delete-directory/files work))))
