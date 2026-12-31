#lang racket/base
;; The packages that bring Rally's native libraries already built, one for each library and platform (rally #338, #90):
;;
;;   rally-accesskit-<platform>-<set>          screen readers on Linux and Windows (native/rally-accesskit)
;;   rally-platform-sqlite-<platform>-<set>    rally/platform/search
;;   rally-sandbox-<platform>-<set>            the program that holds a sandboxed worker on Linux and Windows (native/rally-sandbox; rally #414), under the
;;                                             name of a library, since raco pkg and raco exe have a place for those and none for a program
;;   rally-skia-<platform>-<set>               drawing with Skia, on macOS with Metal (native/rally-skia; rally #373, #382)
;;   rally-webpage-<platform>-<set>            the program that shows a web page in a window (native/rally-webpage; rally #673), under a library's name too
;;
;; <set> is a number that the library file has in its name too, as librally_skia-10.so. Libraries that differ from published ones
;; need a new one: raco pkg updates an installed package only from the address it came from, so people get new libraries as
;; other packages, and two packages cannot both install a file of one name. The number is in
;; rally/platform/private/native-set.rktd, which the loaders and the workflows read; once the set is published, the addresses in info.rkt
;; follow it.
;;
;;   racket rally-tools/native-packages.rkt --dest DIR [--sqlite-source DIR] [--only accesskit|sandbox|sqlite|skia|webpage] [platform ...]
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
;; The web page's program is built in the same way, and on Linux with libwebkit2gtk-4.1-dev and libgtk-3-dev.
(require racket/contract/base racket/cmdline racket/file racket/list racket/path racket/port racket/pretty racket/runtime-path
         racket/string racket/system file/sha1 pkg/lib "../rally-bundle/notices.rkt"
         "../rally/platform/private/native-set.rkt" "../rally/platform/tools/build-sqlite.rkt" (only-in "../rally/platform/private/sqlite-ffi.rkt" sqlite-library-file-name))
(provide
 (contract-out
  [platforms (listof platform?)]
  [platform-name (-> platform? string?)]
  [package-info (-> string? platform? string? string? (or/c symbol? list?) list?)]))

(define-runtime-path accesskit "../native/rally-accesskit")
(define-runtime-path sandbox "../native/rally-sandbox")
(define-runtime-path skia "../native/rally-skia")
(define-runtime-path webpage "../native/rally-webpage")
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

;; Built, like Skia, by the system's own compiler: on Linux it is linked to that system's WebKitGTK
(define (build-webpage p work)
  (define made (build-with-cargo p work webpage "webpage"))
  (define windows? (eq? (platform-os p) 'windows))
  (define named (build-path made (case (platform-os p) [(windows) "rally_webpage.dll"] [(macosx) "librally_webpage.dylib"] [else "librally_webpage.so"])))
  (copy-file (build-path made (if windows? "rally_webpage.exe" "rally_webpage")) named #t)
  named)
(define (build-skia p work)
  (build-path (build-with-cargo p work skia "skia")
              (case (platform-os p) [(windows) "rally_skia.dll"] [(macosx) "librally_skia.dylib"] [else "librally_skia.so"])))
;; The folder that has what cargo makes, with this system's compiler, of the crate in folder; name: of a folder in work
(define (build-with-cargo p work folder name)
  (define out (build-path work name))
  (define env (environment-variables-copy (current-environment-variables)))
  (when (eq? (platform-os p) 'windows)
    (environment-variables-set! env (string->bytes/utf-8 (format "CARGO_TARGET_~a_RUSTFLAGS" (string-upcase (string-replace (platform-skia p) "-" "_"))))
                                #"-C target-feature=+crt-static"))
  (parameterize ([current-directory folder] [current-environment-variables env])
    (run! (program "cargo") "build" "--release" "--locked" "--target-dir" out "--target" (platform-skia p)))
  (build-path out (platform-skia p) "release"))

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

;; ---- what zig links in ---------------------------------------------------------------------------------

;; Into a library for Windows zig links its own runtime, whole (MIT, and parts of it from musl, MIT too), and the start of a program or a
;; library from mingw-w64: nearly all of that is in the public domain, and the rest under the ZPL, which asks for its text beside a binary.
;; Into one for Linux goes only what is called of the runtime: AccessKit has its division of 128-bit numbers.
;; LLVM's libunwind and what glibc has for linking ask for nothing: their licences except what is linked in so.
;; The texts are those of the zig that is used.
(define (add-zig-notices! p folder)
  (define windows? (eq? (platform-os p) 'windows))
  (unless (eq? (platform-os p) 'macosx)
    (define zig
      (string-trim (with-output-to-string
                     (lambda () (run! (program "python3") "-c" "import os, ziglang; print(os.path.dirname(ziglang.__file__))")))))
    (define to (build-path folder "zig-runtime"))
    (make-directory* to)
    (define (keep! name . file) (copy-file (apply build-path zig file) (build-path to name)))
    (keep! "LICENSE.zig" "LICENSE")
    (when windows?
      (keep! "LICENSE.musl" "lib" "libc" "musl" "COPYRIGHT")
      (keep! "LICENSE.mingw-w64" "lib" "libc" "mingw" "COPYING"))
    (with-output-to-file (build-path folder "README.txt") #:exists 'append
      (lambda ()
        (printf "The runtime of the Zig compiler, in the folder zig-runtime\n    MIT~a\n" (if windows? ", and parts of it from musl, MIT" ""))
        (when windows?
          (printf "The start-up code of mingw-w64, in the folder zig-runtime\n    Public domain, and parts of it ZPL-2.1\n"))))))
;; license, and what zig adds to it
(define (with-zig p license)
  (case (platform-os p)
    [(windows) `(,license AND (MIT AND ZPL-2.1))]
    [(macosx) license]
    [else `(,license AND MIT)]))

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

;; libraries: which of accesskit, sandbox, sqlite, skia and webpage to make, as symbols
(define (make-for! p dest work sqlite-source libraries)
  (when (and (memq 'accesskit libraries) (platform-rust p))
    (make-package! dest "rally-accesskit" p (build-accesskit p work)
                   (format "Rally's screen reader library (AccessKit) for ~a" (platform-name p))
                   ;; Rally's, AccessKit's (whose parts from Chromium are BSD's), and what the crates below it add: licenses/README.txt
                   (with-zig p '(MIT AND ((Apache-2.0 OR MIT) AND (BSD-3-Clause AND (Unicode-3.0 AND Zlib)))))
                   (lambda (folder)
                     (write-library-notices! 'accesskit folder #:target (platform-rust p))
                     (add-zig-notices! p folder))))
  (when (and (memq 'sandbox libraries) (platform-rust p))
    (make-package! dest "rally-sandbox" p (build-sandbox p work)
                   (format "Rally's program that holds a sandboxed worker, for ~a" (platform-name p))
                   (with-zig p '(MIT AND (Apache-2.0 OR MIT)))
                   (lambda (folder)
                     (write-library-notices! 'sandbox folder #:target (platform-rust p))
                     (add-zig-notices! p folder))))
  (when (and (memq 'skia libraries) (skia-here? p))
    (make-package! dest "rally-skia" p (build-skia p work)
                   (format "Rally's drawing library (Skia) for ~a" (platform-name p))
                   ;; Rally's and rust-skia's; Skia's; and Expat's, HarfBuzz's, ICU's, libjpeg-turbo's, libpng's, Wuffs' and zlib's
                   '(MIT AND (BSD-3-Clause AND (MIT-Modern-Variant AND (Unicode-3.0 AND (IJG AND (libpng-2.0 AND (Apache-2.0 AND Zlib)))))))
                   (lambda (folder) (write-library-notices! 'skia folder #:target (platform-skia p) #:microsoft? (eq? (platform-os p) 'windows)))))
  (when (and (memq 'webpage libraries) (skia-here? p))
    (make-package! dest "rally-webpage" p (build-webpage p work)
                   (format "Rally's program that shows a web page, for ~a" (platform-name p))
                   ;; Rally's; the crates'; Microsoft's loader of its web view (Windows); and option-ext (Linux and macOS)
                   (case (platform-os p)
                     [(windows) '(MIT AND (Apache-2.0 AND (BSD-3-Clause AND Unicode-3.0)))]
                     [else '(MIT AND (Apache-2.0 AND (MPL-2.0 AND Unicode-3.0)))])
                   (lambda (folder) (write-library-notices! 'webpage folder #:target (platform-skia p) #:microsoft? (eq? (platform-os p) 'windows)))))
  (when (and (memq 'sqlite libraries) sqlite-source)
    (make-package! dest "rally-platform-sqlite" p (build-sqlite-for p sqlite-source work)
                   (format "SQLite ~a with FTS5, for rally/platform/search, for ~a" (sqlite-version) (platform-name p))
                   (with-zig p 'blessing)
                   (lambda (folder)
                     (make-directory* folder)
                     (with-output-to-file (build-path folder "README.txt")
                       (lambda () (printf "SQLite ~a is in the public domain: https://www.sqlite.org/copyright.html\n" (sqlite-version))))
                     (add-zig-notices! p folder)))))

(module+ main
  (define dest #f) (define sqlite-source #f) (define given-work #f) (define libraries '(accesskit sandbox sqlite skia webpage))
  (define names
    (command-line
     #:program "native-packages"
     #:once-each
     [("--dest") dir "Where the packages go" (set! dest (path->complete-path dir))]
     [("--sqlite-source") dir "The folder of SQLite's sqlite3.c, of the version that build-sqlite pins; without it no SQLite is built"
                          (set! sqlite-source (path->complete-path dir))]
     [("--only") library "Make accesskit, sandbox, sqlite, skia or webpage and not the others"
                 (unless (member library '("accesskit" "sandbox" "sqlite" "skia" "webpage")) (fail "no library ~a" library))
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
  (when (member libraries '((skia) (webpage)))
    (for ([p (in-list chosen)] #:unless (skia-here? p)) (fail "~a for ~a cannot be built on this machine" (car libraries) (platform-name p))))
  (make-directory* dest)
  (when given-work (make-directory given-work))   ; raises when it is there, as it is removed at the end
  (define work (or given-work (make-temporary-directory "rally-native-~a")))
  (dynamic-wind void
                (lambda () (for ([p (in-list chosen)]) (make-for! p dest work sqlite-source libraries)))
                (lambda () (delete-directory/files work))))
