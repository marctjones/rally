#lang racket/base
(require "winsock.rkt" racket/port racket/system racket/file racket/list racket/string racket/os ffi/unsafe/port ffi/unsafe/os-thread)
(define dir (build-path (or (getenv "TRIAL_DIR") "/tmp/ls-trial"))) (make-directory* dir)
(define racket (find-executable-path (find-system-path 'exec-file)))
(define here (path->complete-path (find-system-path 'run-file)))
(define now current-inexact-monotonic-milliseconds)
(define (say what v) (printf "~a: ~s\n" what v) (flush-output))
(define-syntax-rule (try what e ...)
  (let ([r (sync/timeout 15 (let ([c (make-channel)]) (thread (lambda () (channel-put c (with-handlers ([void (lambda (x) (if (exn? x) (list 'RAISED (exn-message x)) (list 'RAISED x)))]) e ...)))) c))])
    (say what (or r 'NO-ANSWER-IN-15s))))
(define (med l) (list-ref (sort l <) (quotient (length l) 2)))
(define r1 (lambda (x) (/ (round (* 100 x)) 100.0)))
(define (sock n) (build-path dir n))
(define (role) (vector-ref (current-command-line-arguments) 0))
(define args (current-command-line-arguments))
(cond
 [(and (> (vector-length args) 0) (equal? (role) "client"))   ; another process: N calls, a pause between, each a line out and back
  (define p (bytes->path (string->bytes/utf-8 (vector-ref args 1)))) (define n (string->number (vector-ref args 2)))
  (define ts (for/list ([i n]) (sleep 0.15) (define t (now)) (define-values (i* o) (connect-to p)) (write-bytes #"hi\n" o) (flush-output o) (read-line i*) (begin0 (- (now) t) (close-input-port i*) (close-output-port o))))
  (write (list (r1 (med ts)) (r1 (apply max ts))))]
 [(and (> (vector-length args) 0) (equal? (role) "hold")) (define-values (i o) (connect-to (string->path (vector-ref args 1)))) (write-bytes #"hi\n" o) (flush-output o) (sleep 100)]
 [(and (> (vector-length args) 0) (equal? (role) "serve"))   ; answers HTTP at the path until killed
  (define l (listen-at (string->path (vector-ref args 1)))) (printf "ready\n") (flush-output)
  (let loop () (define s (sync (accept-by-timer l))) (define-values (i o) (ports s))
    (thread (lambda () (with-handlers ([void void]) (let r () (define x (read-line i 'any)) (unless (or (eof-object? x) (equal? x "")) (r)))
       (write-bytes #"HTTP/1.1 200 OK\r\nContent-Length: 3\r\nConnection: close\r\n\r\nyes" o) (close-output-port o) (close-input-port i)))) (loop))]
 [(and (> (vector-length args) 0) (equal? (role) "risky"))
  (define m (vector-ref args 1)) (define l (listen-at (string->path (vector-ref args 2))))
  (define (put x) (write x) (newline) (flush-output))
  (cond
   [(equal? m "accept-racket")
    (define t (thread (lambda () (let ([e (accept-by-racket l)]) (for ([_ 5]) (define s (sync e)) (define-values (i o) (ports s)) (write-bytes (read-bytes 3 i) o) (close-output-port o) (close-input-port i))))))
    (sleep 0.3) (define-values (p o i e) (subprocess #f #f #f racket here "client" (vector-ref args 2) "5"))
    (put (list 'polls (unbox polls))) (put (list 'accepted-all (and (sync/timeout 6 t) #t) (unbox polls))) (put (port->string o))]
   [else
    (define c (connect-raw (string->path (vector-ref args 2)))) (define s (sync (accept-by-timer l)))
    (define make (if (equal? m "racket-ports") racket-ports handle-ports))
    (define-values (ci co) (make c)) (define-values (si so) (make s))
    (define waits (and (equal? m "handle-both-ways") (thread (lambda () (put (list 'late (read-line ci)))))))    ; a read under way while the same side writes
    (sleep 0.3)
    (put (list 'written (sync/timeout 3 (thread (lambda () (write-bytes #"hi\n" co) (flush-output co))))))
    (put (list 'read (sync/timeout 3 (read-line-evt si))))
    (put (list 'tick (let ([t (now)]) (sleep 0.05) (r1 (- (now) t)))))
    (when waits (write-bytes #"back\n" so) (flush-output so) (put (list 'both (and (sync/timeout 3 waits) #t))))])
  (exit 0)]
 [else
  (say 'system (list (version) (system-type 'vm) (system-library-subpath #f) 'os-threads (os-thread-enabled?)))
  (define (echo-server l how) (define a (how l)) (thread (lambda () (let loop () (define s (sync a)) (define-values (i o) (ports s))
     (thread (lambda () (let again () (define x (read-line i)) (cond [(eof-object? x) (close-output-port o) (close-input-port i)] [else (write-string x o) (newline o) (flush-output o) (again)])))) (loop)))))
  (define (sub . a) (define o (open-output-string)) (define e (open-output-string)) (parameterize ([current-output-port o] [current-error-port e]) (apply system* racket here a)) (string-append (get-output-string o) (get-output-string e)))
  (try 'socket->semaphore (let ([l (listen-at (sock "sem"))]) (unsafe-socket->semaphore l 'read)))
  (for ([how (list accept-by-timer accept-by-thread)] [n '("timer" "thread")])
    (try (format "accept woken by ~a: another process's call, ms (median, worst), polls while idle 1 s, CPU ms" n)
      (define l (listen-at (sock n))) (define t (echo-server l how))
      (define calls (sub "client" (path->string (sock n)) "20"))
      (define p0 (unbox polls)) (define c0 (current-process-milliseconds)) (sleep 1)
      (begin0 (list calls (- (unbox polls) p0) (- (current-process-milliseconds) c0)) (kill-thread t))))
  (define l (listen-at (sock "a")))
  (define (pair) (define c (connect-raw (sock "a"))) (define s (sync (accept-by-timer l))) (values c s))
  (try "round trips of a line in one process, 2000, us each"
    (define-values (c s) (pair)) (define-values (ci co) (ports c)) (define-values (si so) (ports s))
    (thread (lambda () (let loop () (define x (read-line si)) (unless (eof-object? x) (write-string x so) (newline so) (flush-output so) (loop)))))
    (define t (now)) (for ([_ 2000]) (write-bytes #"hello\n" co) (flush-output co) (read-line ci)) (r1 (/ (- (now) t) 2)))
  (try "50 MB one way, MB/s, all there, longest pause of another Racket thread ms"
    (define-values (c s) (pair)) (define-values (ci co) (ports c)) (define-values (si so) (ports s))
    (define worst 0) (define tick (thread (lambda () (let loop ([l (now)]) (sleep 0.001) (define n (now)) (set! worst (max worst (- n l))) (loop n)))))
    (define b (make-bytes 65536 7)) (define t (now)) (thread (lambda () (for ([_ 800]) (write-bytes b co)) (close-output-port co)))
    (define n (let loop ([n 0]) (define x (read-bytes 65536 si)) (if (eof-object? x) n (loop (+ n (bytes-length x))))))
    (kill-thread tick) (list (r1 (/ (/ n 1e6) (/ (- (now) t) 1000))) (= n (* 800 65536)) (r1 worst)))
  (try "one side ends its writing, the other still answers"
    (define-values (c s) (pair)) (define-values (ci co) (ports c)) (define-values (si so) (ports s))
    (write-bytes #"q" co) (close-output-port co) (define q (port->bytes si)) (write-bytes #"answer" so) (close-output-port so) (list q (port->bytes ci)))
  (try "nothing to read: waits, and others run" (define-values (c s) (pair)) (define-values (ci co) (ports c)) (define t (now)) (list (sync/timeout 0.3 ci) (r1 (- (now) t))))
  (try "a write to one who doesn't read stops only its thread" (define-values (c s) (pair)) (define-values (ci co) (ports c))
    (define n 0) (define w (thread (lambda () (let loop () (write-bytes (make-bytes 65536) co) (set! n (add1 n)) (loop))))) (sleep 0.5) (begin0 (list 'blocks n 'still-waiting (thread-running? w)) (kill-thread w)))
  (try "a custodian closes both ports" (define cust (make-custodian)) (define-values (c s) (pair)) (define-values (ci co) (parameterize ([current-custodian cust]) (ports c))) (define-values (si so) (ports s))
    (custodian-shutdown-all cust) (list (port-closed? ci) (read-byte si)))
  (try "the other program is killed"
    (define-values (p _o _i _e) (subprocess #f #f #f racket here "hold" (path->string (sock "a")))) (define s (sync (accept-by-timer l))) (define-values (si so) (ports s))
    (define x (read-line si)) (when win? (say "peer's process, real number and what the system says" (list (subprocess-pid p) (peer-pid s))))
    (subprocess-kill p #t) (list x (with-handlers ([exn:fail? exn-message]) (read-line si))))
  (try "a folder and name with letters beyond ASCII" (define d (build-path dir "Zoë 日本")) (make-directory* d) (define l2 (listen-at (build-path d "söck"))) (list (directory-list d) (let-values ([(i o) (connect-to (build-path d "söck"))]) (and (sync/timeout 3 (accept-by-timer l2)) 'connected))))
  (try "what Racket says of the socket's file" (define f (sock "a")) (for/list ([q (list file-exists? link-exists? directory-exists? (lambda (f) (hash-ref (file-or-directory-stat f #t) 'mode)) (lambda (f) (length (directory-list dir))))]) (with-handlers ([exn:fail? exn-message]) (q f))))
  (try "a second listener at a path in use" (listen-at (sock "a")))
  (try "a listener killed: call, listen again, delete, listen"
    (define f (sock "dead")) (define-values (p o _i _e) (subprocess #f #f #f racket here "serve" (path->string f))) (read-line o) (subprocess-kill p #t) (subprocess-wait p)
    (define (t th) (with-handlers ([exn:fail? exn-message]) (th))) (list (t (lambda () (connect-raw f) 'connected)) (t (lambda () (listen-at f) 'listening)) (t (lambda () (delete-file f) 'deleted)) (t (lambda () (listen-at f) 'listening))))
  (try "a path of 107 bytes and one of 108" (define (long n) (define d (path->bytes (path->directory-path dir))) (bytes->path (bytes-append d (make-bytes (- n (bytes-length d)) 120)))) (for/list ([n '(107 108)]) (with-handlers ([exn:fail? exn-message]) (listen-at (long n)) 'listening)))
  (for ([m '("accept-racket" "racket-ports" "handle-ports" "handle-both-ways")])
    (define-values (p o in e) (subprocess #f #f #f racket here "risky" m (path->string (sock m))))
    (define got (sync/timeout 12 p)) (unless got (subprocess-kill p #t) (subprocess-wait p))
    (say (format "in a process of its own: ~a" m) (list (if got (subprocess-status p) 'HUNG) (port->string o) (let ([s (port->string e)]) (substring s 0 (min 300 (string-length s)))))))
  (exit 0)])
