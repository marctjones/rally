#lang racket/base
;; Search (rally #49): one SQLite with FTS5 on every OS, so ranking, prefixes and diacritics behave
;; the same everywhere and an application keeps one schema and one query path (rackmac #707). The
;; library is the one rally/platform builds from the SQLite amalgamation (tools/build-sqlite.rkt) and
;; loads by path (private/sqlite-ffi.rkt); the system's SQLite is never used, and one without FTS5
;; is refused.
;;
;; On top of it, a small database interface shaped like db-lib's (query-exec, query-rows,
;; query-value, ...) so code can move over from db/sqlite3: connections, parameters bound by
;; position, prepared statements kept per connection, and transactions that roll back on an
;; exception. `fts-query` turns words a person typed into an FTS5 query that is never FTS syntax.
;;
;; The connections, their threads and the calls to SQLite are in private/sqlite-connection.rkt.
(require racket/contract/base racket/string "private/sqlite-ffi.rkt" "private/sqlite-connection.rkt")

(provide
 current-sqlite-library
 (struct-out exn:fail:sqlite)
 (contract-out
  [sqlite-library-path (-> path?)]
  [sqlite-library-version (-> string?)]
  [sqlite-open (->* ((or/c path-string? 'memory))
                    (#:mode (or/c 'create 'read/write 'read-only) #:busy-timeout exact-nonnegative-integer?)
                    sqlite-connection?)]
  [sqlite-close (-> sqlite-connection? void?)]
  [sqlite-connection? (-> any/c boolean?)]
  [sqlite-connected? (-> sqlite-connection? boolean?)]
  [query-exec (-> sqlite-connection? string? sql-value/c ... void?)]
  [query-rows (-> sqlite-connection? string? sql-value/c ... (listof vector?))]
  [query-row (-> sqlite-connection? string? sql-value/c ... vector?)]
  [query-maybe-row (-> sqlite-connection? string? sql-value/c ... (or/c #f vector?))]
  [query-list (-> sqlite-connection? string? sql-value/c ... list?)]
  [query-value (-> sqlite-connection? string? sql-value/c ... sql-value/c)]
  [query-maybe-value (-> sqlite-connection? string? sql-value/c ... (or/c #f sql-value/c))]
  [call-with-sqlite-transaction (->* (sqlite-connection? (-> any))
                                     (#:mode (or/c 'deferred 'immediate 'exclusive))
                                     any)]
  [sqlite-last-insert-rowid (-> sqlite-connection? exact-integer?)]
  [sqlite-changes (-> sqlite-connection? exact-nonnegative-integer?)]
  [sql-null sql-null?]
  [sql-null? (-> any/c boolean?)]
  [sql-null->false (-> any/c any/c)]
  [false->sql-null (-> any/c any/c)]
  [sql-value/c flat-contract?]
  [fts-query (->* (string?) (#:phrase? any/c #:prefix? any/c) (or/c #f string?))]))

;; What a parameter may be and a column comes back as. Booleans are stored as 1 and 0.
(define sql-value/c (or/c exact-integer? real? string? bytes? boolean? sql-null?))

;; ---- queries ----------------------------------------------------------------------

(define (query-exec conn sql . args) (run 'query-exec conn sql args) (void))
(define (query-rows conn sql . args) (run 'query-rows conn sql args))

(define (query-maybe-row conn sql . args)
  (define rows (run 'query-maybe-row conn sql args))
  (cond
    [(null? rows) #f]
    [(null? (cdr rows)) (car rows)]
    [else (raise-arguments-error 'query-maybe-row "more than one row" "sql" sql "rows" (length rows))]))

(define (query-row conn sql . args)
  (or (apply query-maybe-row conn sql args)
      (raise-arguments-error 'query-row "no row" "sql" sql)))

(define (query-list conn sql . args)
  (for/list ([row (in-list (run 'query-list conn sql args))])
    (unless (= 1 (vector-length row))
      (raise-arguments-error 'query-list "a query of one column" "sql" sql "columns" (vector-length row)))
    (vector-ref row 0)))

(define (query-maybe-value conn sql . args)
  (define row (apply query-maybe-row conn sql args))
  (cond
    [(not row) #f]
    [(= 1 (vector-length row)) (vector-ref row 0)]
    [else (raise-arguments-error 'query-maybe-value "a query of one column" "sql" sql
                                 "columns" (vector-length row))]))

(define (query-value conn sql . args)
  (define row (apply query-row conn sql args))
  (unless (= 1 (vector-length row))
    (raise-arguments-error 'query-value "a query of one column" "sql" sql "columns" (vector-length row)))
  (vector-ref row 0))

;; ---- transactions ---------------------------------------------------------------------------

;; proc's results; on an exception or an escape, everything proc did is rolled back. A transaction
;; inside another is a savepoint, rolled back alone.
(define (call-with-sqlite-transaction conn proc #:mode [mode 'deferred])
  (with-connection conn
    (lambda ()
      (define depth (sqlite-connection-depth conn))
      (define savepoint (format "rally_platform_~a" depth))
      (define done? #f)
      (define (roll-back!)
        ;; SQLite has done it already, for all of the transaction, when a break stopped a statement that writes
        (when (in-transaction? 'call-with-sqlite-transaction conn)
          (query-exec conn (if (zero? depth) "ROLLBACK" (string-append "ROLLBACK TO " savepoint "; RELEASE " savepoint)))))
      (if (zero? depth)
          ;; a break may come when it has begun already
          (with-handlers ([exn:break? (lambda (e) (when (sqlite-connected? conn) (roll-back!)) (raise e))])
            (query-exec conn (case mode
                               [(deferred) "BEGIN DEFERRED"]
                               [(immediate) "BEGIN IMMEDIATE"]
                               [(exclusive) "BEGIN EXCLUSIVE"])))
          (parameterize-break #f (query-exec conn (string-append "SAVEPOINT " savepoint))))   ; it waits for nothing
      (set-sqlite-connection-depth! conn (add1 depth))
      (dynamic-wind
       void
       (lambda ()
         (call-with-values proc
           (lambda results
             (set-sqlite-connection-depth! conn depth)
             (with-handlers ([exn:fail? (lambda (e) (set! done? #t) (roll-back!) (raise e))])
               (query-exec conn (if (zero? depth) "COMMIT" (string-append "RELEASE " savepoint))))
             (set! done? #t)
             (apply values results))))
       (lambda ()
         (unless done?
           (set-sqlite-connection-depth! conn depth)
           (when (sqlite-connected? conn) (roll-back!))))))))

;; ---- full-text queries ----------------------------------------------------------------------

;; Words a person typed, as an FTS5 query: each word a quoted string, so no word is ever FTS syntax
;; (AND, NEAR, column filters, *). With #:prefix? the last word matches as a prefix; with
;; #:phrase? the words match as one phrase, in order. #f when there are no words.
(define (fts-query text #:phrase? [phrase? #f] #:prefix? [prefix? #t])
  (define words (string-split text))
  (define (quoted s) (string-append "\"" (string-replace s "\"" "\"\"") "\""))
  (cond
    [(null? words) #f]
    [phrase? (string-append (quoted (string-join words " ")) (if prefix? "*" ""))]
    [else
     (define last-i (sub1 (length words)))
     (string-join (for/list ([w (in-list words)] [i (in-naturals)])
                    (string-append (quoted w) (if (and prefix? (= i last-i)) "*" "")))
                  " ")]))

(module+ test
  (require rackunit)
  (check-equal? (fts-query "  ") #f)
  (check-equal? (fts-query "café au") "\"café\" \"au\"*")
  (check-equal? (fts-query "a \"b\" OR c" #:prefix? #f) "\"a\" \"\"\"b\"\"\" \"OR\" \"c\"")
  (check-equal? (fts-query "red  fox" #:phrase? #t #:prefix? #f) "\"red fox\"")
  (check-equal? (sql-null->false sql-null) #f)
  (check-true (sql-null? (false->sql-null #f))))
