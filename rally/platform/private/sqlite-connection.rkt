#lang racket/base
;; A connection to a SQLite database, and statements run over it by SQLite's own calls (sqlite-ffi.rkt): what ../search.rkt is made of
;; (rally #543).
;;
;;   (run who conn sql args)      runs sql with args; the rows of its last statement, as vectors
;;   (with-connection conn thunk) thunk, with the connection's lock held
;;
;; Threads. A connection belongs to one place. Racket threads of that place may share it: each call
;; holds the connection's lock (re-entrant, so a transaction's procedure can query), and a
;; transaction holds it throughout, so other threads wait for it to finish. A wait on a database
;; locked by another connection (#:busy-timeout) is the calling thread's alone: it sleeps between
;; tries, and the other threads run (rally #91). So is the wait for a statement's own work (rally #343):
;; each connection has an OS thread, its worker, that makes the steps. While it does, Racket's threads leave
;; the connection alone, since SQLite would hold them up until the step is over; they may only interrupt it.
;; A break interrupts the statement. Not a parallel thread of Racket's: 9.3 can freeze when one is
;; stopped (rally #396).
;; A thread killed while it holds the lock leaves the connection locked: stop such threads with
;; their custodian, which closes the connection too.
(require (only-in ffi/unsafe malloc free memcpy ptr-set! ptr-add cast _byte _pointer _intptr)
         ffi/unsafe/atomic ffi/unsafe/custodian ffi/unsafe/os-thread ffi/unsafe/os-async-channel
         "sqlite-ffi.rkt")
(provide sql-null sql-null? sql-null->false false->sql-null (struct-out exn:fail:sqlite)
         sqlite-connection? sqlite-connection-depth set-sqlite-connection-depth! sqlite-library-path sqlite-library-version
         sqlite-open sqlite-close sqlite-connected? with-connection run in-transaction? sqlite-last-insert-rowid sqlite-changes)

;; ---- values ---------------------------------------------------------------------------------

(struct sql-null-value () #:authentic
  #:property prop:custom-write (lambda (v o mode) (write-string "#<sql-null>" o)))
(define sql-null (sql-null-value))
(define (sql-null? v) (eq? v sql-null))
(define (sql-null->false v) (if (sql-null? v) #f v))
(define (false->sql-null v) (if (eq? v #f) sql-null v))

;; code: SQLite's extended result code
(struct exn:fail:sqlite exn:fail (code) #:transparent)

;; ---- connections ----------------------------------------------------------------------------

(struct sqlite-connection (api [db #:mutable] path statements lock [owner #:mutable]
                               [depth #:mutable] [registration #:mutable]
                               busy-timeout busy-handler refused     ; retry-while-busy
                               jobs answers [working? #:mutable]))   ; on-worker

(define (sqlite-library-path) (sqlite-api-path (load-sqlite-api)))
(define (sqlite-library-version) (sqlite-api-version (load-sqlite-api)))

(define (sqlite-open where #:mode [mode 'create] #:busy-timeout [busy 5000])
  (define api (load-sqlite-api))
  (define name
    (if (eq? where 'memory)
        #":memory:"
        (path->bytes (path->complete-path (if (string? where) (string->path where) where)))))
  (define flags
    (case mode
      [(create) (bitwise-ior SQLITE_OPEN_READWRITE SQLITE_OPEN_CREATE)]
      [(read/write) SQLITE_OPEN_READWRITE]
      [(read-only) SQLITE_OPEN_READONLY]))
  (define-values (rc db) ((sqlite-api-open api) name flags #f))
  (unless (= rc SQLITE_OK)
    (define msg (if db ((sqlite-api-errmsg api) db) "out of memory"))
    (when db ((sqlite-api-close api) db))
    (raise (exn:fail:sqlite (format "sqlite-open: ~a\n  file: ~a" msg name) (current-continuation-marks) rc)))
  (define refused (box #f))
  (define (busy-handler _ count) (set-box! refused #t) 0)
  ((sqlite-api-busy-handler api) db busy-handler)
  (define conn (sqlite-connection api db (if (eq? where 'memory) 'memory name)
                                  (make-hash) (make-semaphore 1) #f 0 #f
                                  busy busy-handler refused
                                  (make-os-async-channel) (make-os-async-channel) #f))
  (start-worker! conn)
  ;; closed when the current custodian shuts down, or at exit
  (set-sqlite-connection-registration!
   conn (register-custodian-shutdown conn close-now! #:at-exit? #t))
  conn)

;; Also called by a custodian, in atomic mode, maybe while the worker makes a step. SQLite would hold up Racket until that is
;; over, so then the worker is stopped and closes the connection itself.
(define (close-now! conn)
  (define db (sqlite-connection-db conn))
  (when db
    (define api (sqlite-connection-api conn))
    (define statements (hash-values (sqlite-connection-statements conn)))
    (hash-clear! (sqlite-connection-statements conn))
    (define (close!)
      (for ([stmt (in-list statements)]) ((sqlite-api-finalize api) stmt))
      ((sqlite-api-close api) db))
    (set-sqlite-connection-db! conn #f)
    (define jobs (sqlite-connection-jobs conn))
    (cond [(sqlite-connection-working? conn)
           ((sqlite-api-interrupt api) db)
           (os-async-channel-put jobs close!)]
          [else (close!)])
    (os-async-channel-put jobs #f)))

(define (sqlite-close conn)
  (with-connection conn
    (lambda ()
      (close-now! conn)
      (define reg (sqlite-connection-registration conn))
      (when reg (unregister-custodian-shutdown conn reg) (set-sqlite-connection-registration! conn #f)))))

(define (sqlite-connected? conn) (and (sqlite-connection-db conn) #t))

;; The connection's lock, re-entrant for the thread that holds it.
(define (with-connection conn thunk)
  (cond
    [(eq? (sqlite-connection-owner conn) (current-thread)) (thunk)]
    [else
     (call-with-semaphore
      (sqlite-connection-lock conn)
      (lambda ()
        (set-sqlite-connection-owner! conn (current-thread))
        (dynamic-wind void thunk (lambda () (set-sqlite-connection-owner! conn #f)))))]))

(define (live-db who conn)
  (or (sqlite-connection-db conn)
      (raise (exn:fail:sqlite (format "~a: the connection is closed" who) (current-continuation-marks) 21))))

(define (fail who conn rc [sql #f])
  (define api (sqlite-connection-api conn))
  (define db (sqlite-connection-db conn))
  (raise (exn:fail:sqlite (format "~a: ~a~a" who ((sqlite-api-errmsg api) db)
                                  (if sql (format "\n  sql: ~a" sql) ""))
                          (current-continuation-marks)
                          ((sqlite-api-extended-errcode api) db))))

;; ---- the worker -----------------------------------------------------------------------------

;; Runs the connection's jobs, thunks, one after another on an OS thread, until one is #f. A job makes foreign calls and small
;; values; it may not raise, nor ask for Racket's parameters or threads.
(define (start-worker! conn)
  (define-values (jobs answers) (values (sqlite-connection-jobs conn) (sqlite-connection-answers conn)))
  (call-in-os-thread
   (lambda ()
     (let loop ()
       (define job (os-async-channel-get jobs))
       (when job
         (os-async-channel-put answers (job))
         (loop))))))

;; job's value, not #f, while other Racket threads run. A break interrupts the statement, and is raised once the worker has
;; let go of the connection, so that what comes after may use it. For the thread that holds the connection's lock.
(define (on-worker who conn job)
  (define answers (sqlite-connection-answers conn))
  (define (interrupt!)
    (call-as-atomic
     (lambda ()
       (define db (sqlite-connection-db conn))       ; #f: a custodian closed it, and interrupted it
       (when db ((sqlite-api-interrupt (sqlite-connection-api conn)) db)))))
  (define (done!) (set-sqlite-connection-working?! conn #f))
  (define wait (if (break-enabled) sync/enable-break sync))     ; no break where the caller allows none, as in a rollback
  (parameterize-break #f
    ;; in one go, so that a custodian closes the connection before the job or during it
    (call-as-atomic
     (lambda ()
       (when (sqlite-connection-db conn)
         (set-sqlite-connection-working?! conn #t)
         (os-async-channel-put (sqlite-connection-jobs conn) job))))
    (unless (sqlite-connection-working? conn) (live-db who conn))
    (define answer
      (with-handlers ([exn:break? (lambda (e)
                                    ;; again until it stops: SQLite forgets an interrupt that comes before the step begins
                                    (let stop () (interrupt!) (unless (sync/timeout 0.01 answers) (stop)))
                                    (done!)
                                    (raise e))])
        (wait answers)))
    (done!)
    (live-db who conn)
    answer))

;; ---- a database that another connection has locked --------------------------------------------

;; attempt's results, the first of them SQLite's code. When a lock another connection holds was in the way it is
;; made again, after a sleep in which the other Racket threads run, until the connection's busy-timeout is over.
;; SQLite would do the waiting itself, and all of Racket with it. Its busy handler is where it asks whether to: here
;; that always answers no and notes the question (refused), so attempt returns SQLITE_BUSY. SQLite does not ask where
;; waiting can't help (two transactions that wait for each other, or a snapshot that is out of date), and then the
;; failure is told at once, as it was.
;; attempt starts its statement from the beginning: one that was refused has changed nothing.
(define (retry-while-busy who conn attempt)
  (define refused (sqlite-connection-refused conn))
  (define start (current-inexact-monotonic-milliseconds))
  (let try ([delays '(1 2 5 10 15 20 25 25 25 50 50 100)])       ; milliseconds, SQLite's own; the last again and again
    (set-box! refused #f)
    (define results (call-with-values attempt list))
    (define rc (car results))
    (define left (- (+ start (sqlite-connection-busy-timeout conn)) (current-inexact-monotonic-milliseconds)))
    (cond
      [(and (= (bitwise-and rc #xFF) SQLITE_BUSY) (unbox refused) (positive? left))
       (sleep (/ (min left (car delays)) 1000.0))
       (live-db who conn)            ; its custodian may have closed it meanwhile
       (try (if (null? (cdr delays)) delays (cdr delays)))]
      [else (apply values results)])))

;; ---- statements -----------------------------------------------------------------------------

;; The statements of sql, one at a time: (each-statement who conn sql f) calls f with each prepared
;; statement in order, preparing the next only after f returns (a script may create a table the next
;; statement uses), and returns f's result for the last. A one-statement SQL text is prepared once per
;; connection and kept; the statements of a longer script are finalized after they run.
(define (each-statement who conn sql f)
  (define db (live-db who conn))
  (define cache (sqlite-connection-statements conn))
  (define kept (hash-ref cache sql #f))
  (cond
    [kept (f kept)]
    [else
     (define api (sqlite-connection-api conn))
     (define bs (string->bytes/utf-8 sql))
     (define n (bytes-length bs))
     (define buf (malloc (add1 n) 'raw))
     (memcpy buf bs n)
     (ptr-set! buf _byte n 0)
     (define start (cast buf _pointer _intptr))
     ;; the next statement at offset: (values stmt-or-#f next-offset)
     (define (prepare-at offset)
       (define-values (rc stmt tail)        ; the first reads the schema, for which it needs a lock
         (retry-while-busy who conn (lambda () ((sqlite-api-prepare api) db (ptr-add buf offset) (- n offset)))))
       (unless (= rc SQLITE_OK) (fail who conn rc sql))
       (values stmt (if tail (max (add1 offset) (- (cast tail _pointer _intptr) start)) n)))
     ;; whether only whitespace and comments follow offset (a later statement may not prepare yet)
     (define (only-blank-after? offset)
       (let loop ([o offset])
         (or (>= o n)
             (let-values ([(rc stmt tail) ((sqlite-api-prepare api) db (ptr-add buf o) (- n o))])
               (when stmt ((sqlite-api-finalize api) stmt))
               (and (= rc SQLITE_OK) (not stmt)
                    (loop (if tail (max (add1 o) (- (cast tail _pointer _intptr) start)) n)))))))
     (dynamic-wind
      void
      (lambda ()
        (let loop ([offset 0] [result '()])
          (cond
            [(>= offset n) result]
            [else
             (define-values (stmt next) (prepare-at offset))
             (cond
               [(not stmt) (loop next result)]
               [(and (zero? offset) (only-blank-after? next))
                ;; one statement: keep it
                (hash-set! cache sql stmt)
                (f stmt)]
               [else
                (define r (dynamic-wind void (lambda () (f stmt)) (lambda () ((sqlite-api-finalize api) stmt))))
                (loop next r)])])))
      (lambda () (free buf)))]))

(define (bind! who conn stmt i v)
  (define api (sqlite-connection-api conn))
  (define rc
    (cond
      [(sql-null? v) ((sqlite-api-bind-null api) stmt i)]
      [(boolean? v) ((sqlite-api-bind-int64 api) stmt i (if v 1 0))]
      [(and (exact-integer? v) (<= (- (expt 2 63)) v (sub1 (expt 2 63))))
       ((sqlite-api-bind-int64 api) stmt i v)]
      [(exact-integer? v) (raise-argument-error who "an integer that fits in 64 bits" v)]
      [(real? v) ((sqlite-api-bind-double api) stmt i (exact->inexact v))]
      [(string? v) (let ([b (string->bytes/utf-8 v)])
                     ((sqlite-api-bind-text api) stmt i b (bytes-length b) SQLITE_TRANSIENT))]
      [(bytes? v) ((sqlite-api-bind-blob api) stmt i v (bytes-length v) SQLITE_TRANSIENT)]))
  (unless (= rc SQLITE_OK) (fail who conn rc)))

;; The next rows, each a vector, put before acc on the worker: (values rows code), with the code of the step that gave none.
;; A row with a large value is read on Racket's OS thread, where Racket looks after the memory for it, and in one go: a custodian that is
;; shut down closes the connection, and its statements with it, between any two steps of a thread.
(define small 1024)   ; bytes
(define (step-rows who conn stmt ncols)
  (define api (sqlite-connection-api conn))
  (define (row) (for/vector #:length ncols ([i (in-range ncols)]) (column-value api stmt i)))
  (define (small-row?)
    (for/and ([i (in-range ncols)])
      (define t ((sqlite-api-column-type api) stmt i))
      (or (= t SQLITE_INTEGER) (= t SQLITE_FLOAT) (= t SQLITE_NULL)
          (let-values ([(_p n) (column-memory api stmt i t)]) (< n small)))))
  (let more ([acc '()])
    (define answer                                                   ; (cons rows code)
      (on-worker who conn
       (lambda ()
         (let loop ([acc acc])
           (define rc (if (sqlite-connection-db conn) ((sqlite-api-step api) stmt) SQLITE_INTERRUPT))   ; #f: closed meanwhile
           (if (and (= rc SQLITE_ROW) (small-row?))
               (loop (cons (row) acc))
               (cons acc rc))))))
    (if (= (cdr answer) SQLITE_ROW)
        (let ([r (call-as-atomic (lambda () (and (sqlite-connection-db conn) (row))))])
          (if r (more (cons r (car answer))) (values (car answer) SQLITE_INTERRUPT)))
        (values (car answer) (cdr answer)))))

;; A text's or a blob's pointer, then its length, as SQLite's documentation orders them
(define (column-memory api stmt i t)
  (define p (if (= t SQLITE_TEXT) ((sqlite-api-column-text api) stmt i) ((sqlite-api-column-blob api) stmt i)))
  (values p ((sqlite-api-column-bytes api) stmt i)))

(define (column-value api stmt i)
  (define t ((sqlite-api-column-type api) stmt i))
  (cond
    [(= t SQLITE_INTEGER) ((sqlite-api-column-int64 api) stmt i)]
    [(= t SQLITE_FLOAT) ((sqlite-api-column-double api) stmt i)]
    [(= t SQLITE_NULL) sql-null]
    [else
     (define-values (p n) (column-memory api stmt i t))
     (define b (make-bytes n))
     (when (positive? n) (memcpy b p n))
     (if (= t SQLITE_TEXT) (bytes->string/utf-8 b #\uFFFD) b)]))

;; Runs sql with args; the rows of its last statement, as vectors.
(define (run who conn sql args)
  (with-connection conn
    (lambda ()
      (define api (sqlite-connection-api conn))
      (each-statement who conn sql
       (lambda (stmt)
        ((sqlite-api-reset api) stmt)
        ((sqlite-api-clear-bindings api) stmt)
        (define wanted ((sqlite-api-bind-parameter-count api) stmt))
        (unless (= wanted (length args))
          (raise-arguments-error who "wrong number of parameters"
                                 "expected" wanted "given" (length args) "sql" sql))
        (for ([v (in-list args)] [i (in-naturals 1)]) (bind! who conn stmt i v))
        (define ncols ((sqlite-api-column-count api) stmt))
        (dynamic-wind
         void
         (lambda ()
           (define-values (rc rows)
             (retry-while-busy who conn
              (lambda ()
                ((sqlite-api-reset api) stmt)        ; from its start, with what was bound
                (define-values (rows rc) (step-rows who conn stmt ncols))
                (values rc rows))))
           (if (= rc SQLITE_DONE) (reverse rows) (fail who conn rc sql)))
         ;; reset at once, so a finished read holds no lock on the database; a connection that was closed
         ;; meanwhile has finalized the statement
         (lambda () (when (sqlite-connection-db conn) ((sqlite-api-reset api) stmt)))))))))

(define (sqlite-last-insert-rowid conn)
  (with-connection conn (lambda () ((sqlite-api-last-insert-rowid (sqlite-connection-api conn))
                                    (live-db 'sqlite-last-insert-rowid conn)))))
(define (sqlite-changes conn)
  (with-connection conn (lambda () ((sqlite-api-changes (sqlite-connection-api conn))
                                    (live-db 'sqlite-changes conn)))))
;; Whether a transaction is under way, as SQLite has it.
(define (in-transaction? who conn)
  (zero? ((sqlite-api-get-autocommit (sqlite-connection-api conn)) (live-db who conn))))
