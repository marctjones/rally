#lang racket/base
;; The search service on the bundled SQLite (built by tools/build-sqlite.rkt before the tests run):
;; the same answers on every OS for diacritics, prefixes, ranking and snippets, plus the database
;; interface (parameters, values, transactions, read-only files, custodians, threads).
(require "temp.rkt" rackunit racket/file racket/list rally/platform/search)

(define (with-temp-db proc)
  (define dir (make-temporary-directory "rally-search-~a"))
  (dynamic-wind void
                (lambda () (proc (build-path dir "test.sqlite")))
                (lambda () (delete-directory/files dir))))

(define notes
  '(("Café notes" "We met at the café on Rue Cler. The cafe had good coffee.")
    ("Résumé" "Update the resume before Friday.")
    ("Coffee log" "coffee coffee coffee: three cups of coffee today")
    ("Tea" "A pot of tea, no coffee.")
    ("Operators" "NEAR and OR are plain words here, as is title:colon")))

(define (fill! c)
  (query-exec c "CREATE VIRTUAL TABLE fts USING fts5(title, body, tokenize = 'unicode61 remove_diacritics 2')")
  (call-with-sqlite-transaction c
    (lambda ()
      (for ([n (in-list notes)])
        (query-exec c "INSERT INTO fts (title, body) VALUES (?, ?)" (first n) (second n))))))

(define (titles c q)
  (query-list c "SELECT title FROM fts WHERE fts MATCH ? ORDER BY bm25(fts)" q))

(test-case "the bundled SQLite is the one loaded, and it has FTS5"
  (check-equal? (sqlite-library-version) "3.50.2")
  (check-regexp-match #rx"sqlite3-rally" (path->string (sqlite-library-path))))

(test-case "full-text search: diacritics, prefixes, ranking, snippets"
  (define c (sqlite-open 'memory))
  (fill! c)
  ;; café and cafe are one word; so are résumé and resume
  (check-equal? (titles c (fts-query "cafe" #:prefix? #f)) '("Café notes"))
  (check-equal? (titles c (fts-query "café" #:prefix? #f)) '("Café notes"))
  (check-equal? (titles c (fts-query "resume" #:prefix? #f)) '("Résumé"))
  ;; the last word is a prefix
  (check-equal? (sort (titles c (fts-query "cof")) string<?) '("Café notes" "Coffee log" "Tea"))
  (check-equal? (titles c (fts-query "cof" #:prefix? #f)) '())
  ;; bm25: the note that says coffee most comes first
  (check-equal? (first (titles c (fts-query "coffee"))) "Coffee log")
  ;; a phrase matches words in order
  (check-equal? (titles c (fts-query "pot of tea" #:phrase? #t #:prefix? #f)) '("Tea"))
  (check-equal? (titles c (fts-query "tea of pot" #:phrase? #t #:prefix? #f)) '())
  (check-equal? (query-value c "SELECT snippet(fts, 1, '[', ']', '…', 4) FROM fts WHERE fts MATCH ?"
                             (fts-query "tea" #:prefix? #f))
                "A pot of [tea]…")
  (sqlite-close c))

(test-case "words a person types are never FTS syntax"
  (define c (sqlite-open 'memory))
  (fill! c)
  (for ([typed (list "NEAR(plain words)" "title:colon" "\"unbalanced" "OR" "AND NOT" "*" "a - b" "coffee)")])
    (check-not-exn (lambda () (titles c (fts-query typed))) typed))
  (check-equal? (titles c (fts-query "NEAR OR" #:prefix? #f)) '("Operators"))
  (check-equal? (titles c (fts-query "title:colon" #:prefix? #f)) '("Operators"))
  (check-equal? (fts-query "   ") #f)
  (sqlite-close c))

(test-case "values go in and come back"
  (define c (sqlite-open 'memory))
  (query-exec c "CREATE TABLE t (a, b, c, d, e)")
  (query-exec c "INSERT INTO t VALUES (?, ?, ?, ?, ?)" 42 2.5 "Grüße" #"\0\1\2" sql-null)
  (query-exec c "INSERT INTO t VALUES (?, ?, ?, ?, ?)" (- (expt 2 63)) 1/4 "" #"" #t)
  (check-equal? (query-rows c "SELECT * FROM t ORDER BY rowid")
                (list (vector 42 2.5 "Grüße" #"\0\1\2" sql-null)
                      (vector (- (expt 2 63)) 0.25 "" #"" 1)))
  (check-equal? (sqlite-last-insert-rowid c) 2)
  (query-exec c "UPDATE t SET a = 0")
  (check-equal? (sqlite-changes c) 2)
  (check-equal? (query-list c "SELECT a FROM t") '(0 0))
  (check-equal? (query-maybe-value c "SELECT a FROM t WHERE b > 100") #f)
  (check-equal? (query-maybe-row c "SELECT a, b FROM t WHERE b = 2.5") (vector 0 2.5))
  (check-exn #rx"no row" (lambda () (query-row c "SELECT a FROM t WHERE 0")))
  (check-exn #rx"more than one row" (lambda () (query-value c "SELECT a FROM t")))
  (check-exn #rx"wrong number of parameters" (lambda () (query-exec c "INSERT INTO t (a) VALUES (?)")))
  (check-exn exn:fail:contract? (lambda () (query-exec c "INSERT INTO t (a) VALUES (?)" (expt 2 64))))
  (check-exn exn:fail:sqlite? (lambda () (query-exec c "SELEC nonsense")))
  ;; several statements without parameters run in order
  (query-exec c "CREATE TABLE u (x); INSERT INTO u VALUES (1); INSERT INTO u VALUES (2);")
  (check-equal? (query-value c "SELECT sum(x) FROM u") 3)
  (sqlite-close c)
  (check-false (sqlite-connected? c))
  (check-exn #rx"closed" (lambda () (query-value c "SELECT 1"))))

(test-case "a transaction rolls back on an exception; a nested one alone"
  (define c (sqlite-open 'memory))
  (query-exec c "CREATE TABLE t (x)")
  (check-exn #rx"boom"
             (lambda ()
               (call-with-sqlite-transaction c
                 (lambda ()
                   (query-exec c "INSERT INTO t VALUES (1)")
                   (error 'test "boom")))))
  (check-equal? (query-value c "SELECT count(*) FROM t") 0)
  (check-equal? (call-with-values (lambda () (call-with-sqlite-transaction c
                  (lambda ()
                    (query-exec c "INSERT INTO t VALUES (1)")
                    (with-handlers ([exn:fail? void])
                      (call-with-sqlite-transaction c
                        (lambda () (query-exec c "INSERT INTO t VALUES (2)") (error 'inner "no"))))
                    (values 'a 'b))
                  #:mode 'immediate)) list)
                '(a b))
  (check-equal? (query-list c "SELECT x FROM t") '(1))
  ;; an escape is rolled back too
  (let/ec k (call-with-sqlite-transaction c (lambda () (query-exec c "INSERT INTO t VALUES (3)") (k #f))))
  (check-equal? (query-list c "SELECT x FROM t") '(1))
  (sqlite-close c))

(test-case "a read-only connection refuses writes; read/write needs the file"
  (with-temp-db
   (lambda (file)
     (check-exn exn:fail:sqlite? (lambda () (sqlite-open file #:mode 'read/write)))
     (define w (sqlite-open file))
     (query-exec w "CREATE TABLE t (x)")
     (query-exec w "INSERT INTO t VALUES (1)")
     (sqlite-close w)
     (define r (sqlite-open file #:mode 'read-only))
     (check-equal? (query-value r "SELECT x FROM t") 1)
     (check-exn exn:fail:sqlite? (lambda () (query-exec r "INSERT INTO t VALUES (2)")))
     (sqlite-close r))))

(test-case "a custodian's shutdown closes its connections"
  (define cust (make-custodian))
  (define c (parameterize ([current-custodian cust]) (sqlite-open 'memory)))
  (check-true (sqlite-connected? c))
  (custodian-shutdown-all cust)
  (check-false (sqlite-connected? c)))

(test-case "threads share a connection; a transaction keeps others out"
  (define c (sqlite-open 'memory))
  (query-exec c "CREATE TABLE t (thread, i)")
  (define ts
    (for/list ([n 4])
      (thread (lambda ()
                (for ([i 25])
                  (call-with-sqlite-transaction c
                    (lambda ()
                      (query-exec c "INSERT INTO t VALUES (?, ?)" n i)
                      (sleep 0)
                      (query-exec c "INSERT INTO t VALUES (?, ?)" n (- i)))))))))
  (for-each thread-wait ts)
  (check-equal? (query-value c "SELECT count(*) FROM t") 200)
  (check-equal? (query-value c "SELECT sum(i) FROM t") 0)
  (sqlite-close c))

(test-case "no library: the error says how to build one"
  (parameterize ([current-sqlite-library (build-path (find-system-path 'temp-dir) "no-such-sqlite.so")])
    (check-exn (lambda (e) (and (exn:fail:unsupported? e)
                                (regexp-match? #rx"rally/platform/tools/build-sqlite" (exn-message e))))
               (lambda () (sqlite-open 'memory)))))

(test-case "a wait for a database that another connection has locked leaves the other threads running"
  (with-temp-db
   (lambda (file)
     (define a (sqlite-open file))
     (define b (sqlite-open file #:busy-timeout 5000))
     (define impatient (sqlite-open file #:busy-timeout 0))
     (query-exec a "CREATE TABLE t (n INTEGER)")
     (query-exec a "BEGIN IMMEDIATE")
     (query-exec a "INSERT INTO t VALUES (1)")
     (check-exn exn:fail:sqlite? (lambda () (query-exec impatient "INSERT INTO t VALUES (0)")))
     ;; b waits for a, whose transaction ends on this thread: were the wait inside SQLite this would never get to it
     (define done (make-channel))
     (void (thread (lambda () (channel-put done (query-list b "INSERT INTO t VALUES (2) RETURNING n")))))
     (sleep 0.05)
     (check-false (sync/timeout 0 done))
     (query-exec a "COMMIT")
     (check-equal? (sync/timeout 4 done) '(2))
     (check-equal? (query-list a "SELECT n FROM t ORDER BY n") '(1 2))
     (for-each sqlite-close (list a b impatient)))))

(test-case "a wait that is broken off leaves the connection fit for use"
  (with-temp-db
   (lambda (file)
     (define a (sqlite-open file))
     (define b (sqlite-open file))
     (query-exec a "CREATE TABLE t (n INTEGER)")
     (query-exec a "BEGIN IMMEDIATE")
     (define waiting (thread (lambda () (with-handlers ([exn:break? void]) (query-exec b "INSERT INTO t VALUES (2)")))))
     (sleep 0.05)
     (break-thread waiting)
     (check-not-false (sync/timeout 2 waiting))
     (query-exec a "COMMIT")
     (query-exec b "INSERT INTO t VALUES (3)")
     (check-equal? (query-list b "SELECT n FROM t") '(3))
     (for-each sqlite-close (list a b)))))

;; one row, after many seconds of work inside one step
(define slow "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 1000000000) SELECT count(*) FROM n")

(test-case "a slow statement leaves the other threads running, and a break stops it (#343)"
  (define c (sqlite-open 'memory))
  (define outcome (make-channel))
  (define searching
    (thread (lambda () (channel-put outcome (with-handlers ([exn:break? (lambda (_) 'stopped)]) (query-value c slow))))))
  (check-false (sync/timeout 0.3 outcome) "this thread runs while the statement does")
  (break-thread searching)
  (check-equal? (sync/timeout 5 outcome) 'stopped)
  (check-equal? (query-value c "SELECT 1") 1 "the connection is fit for use")
  (sqlite-close c))

(test-case "a break in a slow write rolls its transaction back, and is what is raised"
  (define c (sqlite-open 'memory))
  (query-exec c "CREATE TABLE t (n)")
  (define outcome (make-channel))
  (define writing
    (thread (lambda ()
              (channel-put outcome
                           (with-handlers ([(lambda (_) #t) values])
                             (call-with-sqlite-transaction c
                               (lambda ()
                                 (query-exec c "INSERT INTO t VALUES (1)")
                                 (query-exec c (string-append "INSERT INTO t " slow)))))))))
  (check-false (sync/timeout 0.3 outcome))
  (break-thread writing)
  (check-pred exn:break? (sync/timeout 5 outcome))
  (check-equal? (query-list c "SELECT n FROM t") '())
  (sqlite-close c))

(test-case "a custodian's shutdown stops a slow statement and does not wait for it"
  (define cust (make-custodian))
  (define c (parameterize ([current-custodian cust]) (sqlite-open 'memory)))
  (define outcome (make-channel))
  (void (thread (lambda () (channel-put outcome (with-handlers ([exn:fail:sqlite? exn-message]) (query-value c slow))))))
  (sleep 0.3)
  (custodian-shutdown-all cust)
  (check-false (sqlite-connected? c))
  (check-regexp-match #rx"closed" (sync/timeout 5 outcome)))

(test-case "large and small values come back in their order"
  (define c (sqlite-open 'memory))
  (query-exec c "CREATE TABLE t (n, body)")
  (define bodies (for/list ([n 6]) (make-string (if (even? n) 3 20000) (integer->char (+ 233 n)))))
  (for ([b (in-list bodies)] [n (in-naturals)]) (query-exec c "INSERT INTO t VALUES (?, ?)" n b))
  (check-equal? (query-list c "SELECT body FROM t ORDER BY n") bodies)
  (sqlite-close c))
