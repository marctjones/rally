#lang racket/base
;; The C interface of the SQLite that rally/platform builds and loads by path (rally #49): one SQLite,
;; with FTS5, on every OS, never the system's. This module finds the library, loads it once per path,
;; checks that it has FTS5, and binds the few functions search.rkt uses, as a struct of procedures.
(require (for-syntax racket/base "native-set.rkt") "native-set.rkt" "built-file.rkt" "optional-package.rkt" (rename-in racket/contract/base [-> c->]) racket/runtime-path ffi/unsafe)
(provide
 (struct-out sqlite-api)
 (contract-out
  [current-sqlite-library (parameter/c (or/c #f path-string?))]
  [sqlite-library-file-name (->* () ((or/c 'unix 'macosx 'windows)) string?)]
  [native-sqlite-directory (c-> (or/c #f path?))]
  [find-sqlite-library (c-> path?)]
  [own-sqlite-library (c-> (or/c #f path?))]      ; the one that was built here or that a package installed, or #f: what a packaged program carries
  [load-sqlite-api (c-> sqlite-api?)])
 SQLITE_OK SQLITE_BUSY SQLITE_INTERRUPT SQLITE_ROW SQLITE_DONE
 SQLITE_INTEGER SQLITE_FLOAT SQLITE_TEXT SQLITE_BLOB SQLITE_NULL
 SQLITE_OPEN_READONLY SQLITE_OPEN_READWRITE SQLITE_OPEN_CREATE SQLITE_OPEN_URI
 SQLITE_TRANSIENT)

;; Rally's own folder native/, where build-sqlite puts one for each platform; #f in a packaged program that has none of them
(define-built-file native-root "../native")
(module+ built (provide (rename-out [native-root built])))   ; for rally-tests/rally-carried-files-test.rkt
;; The one that a package for this platform installs (rally #90), under the name of its set (native-set.rktd):
;; its path among Racket's libraries, else only its name. raco exe and raco distribute carry it.
(define-runtime-path installed
  (list 'so (string-append (case (system-type) [(windows) ""] [else "lib"]) "sqlite3-rally-" (native-set set))))

;; A path, or #f to look at RALLY_SQLITE_LIB, then the package's native directory, where build-sqlite puts one, and then
;; among Racket's libraries.
(define current-sqlite-library (make-parameter #f))

(define (sqlite-library-file-name [os (system-type)])
  (case os
    [(windows) "sqlite3-rally.dll"]
    [(macosx) "libsqlite3-rally.dylib"]
    [else "libsqlite3-rally.so"]))

(define (native-sqlite-directory)
  (and native-root (simplify-path (build-path native-root (system-library-subpath #f)))))

(define (own-sqlite-library)
  (define folder (native-sqlite-directory))
  (for/first ([p (in-list (list (and folder (build-path folder (sqlite-library-file-name))) installed))]
              #:when (and p (complete-path? p) (file-exists? p)))
    p))

(define (find-sqlite-library)
  (define given (current-sqlite-library))
  (define env (getenv "RALLY_SQLITE_LIB"))
  (define candidate
    (cond
      [given (path->complete-path given)]
      [(and env (not (string=? env ""))) (path->complete-path env)]
      [else (own-sqlite-library)]))
  (unless (and candidate (file-exists? candidate))
    (raise (exn:fail:unsupported
            (format (string-append
                     "rally/platform/search: no SQLite library~a, and none installed\n"
                     "  The package rally-search brings it (raco pkg update in place of install, if an older one is there):\n"
                     "    ~a\n"
                     "  Or build it, with FTS5, with racket -l- rally/platform/tools/build-sqlite, or point RALLY_SQLITE_LIB or current-sqlite-library at one.")
                    (if candidate (format " at ~a" candidate) " is built here")
                    (optional-package-command "rally-search"))
            (current-continuation-marks))))
  candidate)

(define SQLITE_OK 0) (define SQLITE_BUSY 5) (define SQLITE_INTERRUPT 9) (define SQLITE_ROW 100) (define SQLITE_DONE 101)
(define SQLITE_INTEGER 1) (define SQLITE_FLOAT 2) (define SQLITE_TEXT 3) (define SQLITE_BLOB 4) (define SQLITE_NULL 5)
(define SQLITE_OPEN_READONLY #x1) (define SQLITE_OPEN_READWRITE #x2) (define SQLITE_OPEN_CREATE #x4)
(define SQLITE_OPEN_URI #x40)
(define SQLITE_TRANSIENT (cast -1 _intptr _pointer))

(struct sqlite-api
  (path version
   open close interrupt errmsg extended-errcode busy-handler exec
   prepare finalize reset clear-bindings step
   bind-int64 bind-double bind-text bind-blob bind-null bind-parameter-count
   column-count column-type column-int64 column-double column-text column-blob column-bytes column-name
   last-insert-rowid changes get-autocommit))

(define loaded (make-hash))      ; complete path -> sqlite-api
(define load-lock (make-semaphore 1))

(define (load-sqlite-api)
  (define path (find-sqlite-library))
  (call-with-semaphore load-lock
    (lambda () (hash-ref! loaded path (lambda () (bind (ffi-lib path) path))))))

(define (bind lib path)
  (define-syntax-rule (c name type) (get-ffi-obj name lib type))
  (define compileoption-used (c "sqlite3_compileoption_used" (_fun _string/utf-8 -> _int)))
  (define libversion (c "sqlite3_libversion" (_fun -> _string/utf-8)))
  (unless (= 1 (compileoption-used "ENABLE_FTS5"))
    (raise (exn:fail:unsupported
            (format "rally/platform/search: the SQLite at ~a (~a) was built without FTS5; build the bundled one with racket -l- rally/platform/tools/build-sqlite"
                    path (libversion))
            (current-continuation-marks))))
  (sqlite-api
   path (libversion)
   (c "sqlite3_open_v2" (_fun _bytes/nul-terminated (db : (_ptr o _pointer)) _int _pointer -> (r : _int) -> (values r db)))
   (c "sqlite3_close_v2" (_fun _pointer -> _int))
   (c "sqlite3_interrupt" (_fun _pointer -> _void))   ; from any OS thread, and it waits for nothing
   (c "sqlite3_errmsg" (_fun _pointer -> _string/utf-8))
   (c "sqlite3_extended_errcode" (_fun _pointer -> _int))
   ;; the handler: (pointer count -> 0 to give up, or 1 to try again), called inside a step or a prepare. A step is on
   ;; another OS thread, and waits there until Racket's has run the handler. The caller keeps the procedure reachable for as long as the connection is open: the C function lives as long as it does.
   (c "sqlite3_busy_handler" (_fun _pointer (_fun #:atomic? #t #:async-apply (lambda (run) (run)) _pointer _int -> _int) (_pointer = #f) -> _int))
   (c "sqlite3_exec" (_fun _pointer _bytes/nul-terminated _pointer _pointer _pointer -> _int))
   ;; the SQL is passed as raw memory so the tail pointer can be turned into an offset; what C writes to doesn't move,
   ;; since the busy handler may run, and Racket's collector with it, before C is done
   (c "sqlite3_prepare_v2" (_fun _pointer _pointer _int (stmt : (_ptr o _pointer atomic-interior)) (tail : (_ptr o _pointer atomic-interior))
                                 -> (r : _int) -> (values r stmt tail)))
   (c "sqlite3_finalize" (_fun _pointer -> _int))
   (c "sqlite3_reset" (_fun _pointer -> _int))
   (c "sqlite3_clear_bindings" (_fun _pointer -> _int))
   (c "sqlite3_step" (_fun #:blocking? #t _pointer -> _int))
   (c "sqlite3_bind_int64" (_fun _pointer _int _int64 -> _int))
   (c "sqlite3_bind_double" (_fun _pointer _int _double -> _int))
   (c "sqlite3_bind_text" (_fun _pointer _int _bytes _int _pointer -> _int))
   (c "sqlite3_bind_blob" (_fun _pointer _int _bytes _int _pointer -> _int))
   (c "sqlite3_bind_null" (_fun _pointer _int -> _int))
   (c "sqlite3_bind_parameter_count" (_fun _pointer -> _int))
   (c "sqlite3_column_count" (_fun _pointer -> _int))
   (c "sqlite3_column_type" (_fun _pointer _int -> _int))
   (c "sqlite3_column_int64" (_fun _pointer _int -> _int64))
   (c "sqlite3_column_double" (_fun _pointer _int -> _double))
   (c "sqlite3_column_text" (_fun _pointer _int -> _pointer))
   (c "sqlite3_column_blob" (_fun _pointer _int -> _pointer))
   (c "sqlite3_column_bytes" (_fun _pointer _int -> _int))
   (c "sqlite3_column_name" (_fun _pointer _int -> _string/utf-8))
   (c "sqlite3_last_insert_rowid" (_fun _pointer -> _int64))
   (c "sqlite3_changes" (_fun _pointer -> _int))
   (c "sqlite3_get_autocommit" (_fun _pointer -> _int))))
