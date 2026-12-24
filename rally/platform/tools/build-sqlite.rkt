#lang racket/base
;; Builds the one SQLite rally/platform loads (rally #49): the official amalgamation, checked against
;; a pinned SHA-256, compiled with FTS5 into rally/platform/native/<platform>/. Run it once after
;; installing the package, and in CI before the tests:
;;
;;   racket -l- rally/platform/tools/build-sqlite                    ; downloads from sqlite.org
;;   racket -l- rally/platform/tools/build-sqlite --source DIR       ; a directory holding sqlite3.c
;;
;; Compilers: cc on Linux and macOS; on Windows cl when it is on PATH (a Developer prompt), else
;; gcc (MinGW, as on GitHub's runners). The CC environment variable names another one of the same
;; family as the system's default.
(require (rename-in racket/contract/base [-> c->])
         racket/cmdline racket/file racket/system file/unzip file/sha1
         "../private/sqlite-ffi.rkt")
(provide (contract-out
          [sqlite-version (c-> string?)]
          [sqlite-source-sha256 (c-> string?)]
          [check-source! (c-> path-string? path?)]
          [compile-command (->* (path? path? (or/c #f path? (listof (or/c path? string?)))) (#:os (or/c 'unix 'macosx 'windows)) list?)]
          [build-sqlite (->* () (#:source (or/c #f path-string?) #:dest path-string? #:compiler (or/c #f path-string?))
                             path?)]))

(define (sqlite-version) "3.50.2")
(define amalgamation-url "https://www.sqlite.org/2025/sqlite-amalgamation-3500200.zip")
(define (sqlite-source-sha256) "c9a0b6829b81d5f1b78392181f09744c818117a725667411d517b98149fcd3be")

;; Compile-time options: FTS5; serialized threading; no double-quoted string literals; foreign keys
;; on; no loadable extensions (nothing outside this build runs in the process).
(define defines
  '("SQLITE_ENABLE_FTS5" "SQLITE_THREADSAFE=1" "SQLITE_DQS=0" "SQLITE_DEFAULT_FOREIGN_KEYS=1"
    "SQLITE_OMIT_LOAD_EXTENSION"))

(define (fail fmt . args)
  (raise (exn:fail (string-append "build-sqlite: " (apply format fmt args)) (current-continuation-marks))))

(define (download-amalgamation work)
  (define curl (find-executable-path (if (eq? (system-type) 'windows) "curl.exe" "curl")))
  (unless curl (fail "curl was not found; download ~a yourself and pass --source" amalgamation-url))
  (define zip (build-path work "sqlite.zip"))
  (unless (system* curl "-fsSL" "--retry" "3" "-o" (path->string zip) amalgamation-url)
    (fail "downloading ~a failed" amalgamation-url))
  (define out (build-path work "src"))
  (make-directory* out)
  (call-with-input-file zip (lambda (in) (unzip in (make-filesystem-entry-reader #:dest out))))
  ;; the archive holds one folder, sqlite-amalgamation-NNNNNNN/
  (or (for/first ([d (in-list (directory-list out #:build? #t))]
                  #:when (file-exists? (build-path d "sqlite3.c")))
        d)
      (fail "no sqlite3.c in ~a" amalgamation-url)))

(define (check-source! dir)
  (define c (build-path dir "sqlite3.c"))
  (unless (file-exists? c) (fail "no sqlite3.c in ~a" dir))
  (define sum (call-with-input-file c (lambda (in) (bytes->hex-string (sha256-bytes in)))))
  (unless (equal? sum (sqlite-source-sha256))
    (fail "~a has SHA-256 ~a, expected ~a (SQLite ~a)" c sum (sqlite-source-sha256) (sqlite-version)))
  c)

;; The command line that compiles source into out, for os. compiler: a program, or one with its first arguments, as a
;; compiler for another system needs.
(define (compile-command source out compiler* #:os [os (system-type)])
  (define (find name) (find-executable-path name))
  (define compiler (and compiler* (if (pair? compiler*) (car compiler*) compiler*)))
  (define more (if (pair? compiler*) (cdr compiler*) '()))
  (define command (compile-command* source out compiler find os))
  (cons (car command) (append more (cdr command))))
(define (compile-command* source out compiler find os)
  (case os
    [(windows)
     (define cl (and (not compiler) (find "cl.exe")))
     (cond
       [cl (append (list cl "/nologo" "/O2" "/LD" "/DSQLITE_API=__declspec(dllexport)")
                   (map (lambda (d) (string-append "/D" d)) defines)
                   (list (path->string source) (string-append "/Fe:" (path->string out))))]
       [else
        (define cc (or compiler (find "gcc.exe") (find "cc.exe")
                       (fail "no C compiler: put cl or gcc on PATH, or pass --cc")))
        (append (list cc "-shared" "-O2" "-static-libgcc" "-DSQLITE_API=__declspec(dllexport)")
                (map (lambda (d) (string-append "-D" d)) defines)
                (list "-o" (path->string out) (path->string source)))])]
    [(macosx)
     (append (list (or compiler (find "cc") (fail "no C compiler: install the Command Line Tools")) "-dynamiclib" "-O2"
                   "-install_name" (string-append "@rpath/" (sqlite-library-file-name os)))
             (map (lambda (d) (string-append "-D" d)) defines)
             (list "-o" (path->string out) (path->string source)))]
    [else
     (append (list (or compiler (find "cc") (find "gcc") (fail "no C compiler: install cc or gcc")) "-shared" "-fPIC" "-O2")
             (map (lambda (d) (string-append "-D" d)) defines)
             (list "-o" (path->string out) (path->string source) "-lpthread" "-lm"))]))

;; Builds into dest (by default the package's native directory) and returns the library's path.
(define (build-sqlite #:source [source #f] #:dest [dest (native-sqlite-directory)] #:compiler [compiler #f])
  (define work (make-temporary-directory "rally-sqlite-~a"))
  (dynamic-wind
   void
   (lambda ()
     (define c-file (check-source! (or source (download-amalgamation work))))
     (make-directory* dest)
     (define target (build-path dest (sqlite-library-file-name)))
     (define built (build-path work (sqlite-library-file-name)))
     (define cmd (compile-command c-file built (and compiler (if (path? compiler) compiler (string->path compiler)))))
     (printf "build-sqlite: SQLite ~a: ~a\n" (sqlite-version) (string-join* cmd))
     ;; cl drops its .obj and .exp files in the current directory
     (unless (parameterize ([current-directory work]) (apply system* cmd))
       (fail "the compiler failed"))
     (copy-file built target #t)
     ;; check that it loads and has FTS5
     (define api (parameterize ([current-sqlite-library target]) (load-sqlite-api)))
     (printf "build-sqlite: ~a (SQLite ~a, FTS5)\n" target (sqlite-api-version api))
     target)
   (lambda () (delete-directory/files work #:must-exist? #f))))

(define (string-join* xs)
  (apply string-append (for/list ([x (in-list xs)] [i (in-naturals)])
                         (string-append (if (zero? i) "" " ") (if (path? x) (path->string x) x)))))

(module+ main
  (define source #f)
  (define dest (native-sqlite-directory))
  (define compiler #f)
  (command-line
   #:program "build-sqlite"
   #:once-each
   [("--source") dir "A directory holding sqlite3.c (else it is downloaded from sqlite.org)" (set! source dir)]
   [("--dest") dir "Where the library goes (default: the package's native directory)" (set! dest dir)]
   [("--cc") program "The C compiler to use" (set! compiler program)])
  (void (build-sqlite #:source source #:dest dest #:compiler compiler)))
