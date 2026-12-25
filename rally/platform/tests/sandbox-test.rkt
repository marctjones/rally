#lang racket/base
;; A sandboxed worker (rally #414) on the system's own sandbox, the same checks on every OS, with Racket itself as the worker. Each check that
;; something is refused has beside it one that the same is possible without the sandbox, or for a file that was given.
(require "temp.rkt" rackunit racket/file racket/list racket/port racket/string racket/system racket/tcp racket/udp ffi/unsafe rally/platform/processes setup/dirs)

(define racket-exe
  (let ([p (find-system-path 'exec-file)])
    (if (complete-path? p) p (or (find-executable-path p) (path->complete-path p)))))
;; what Racket itself reads to start
(define racket-files
  (filter (lambda (p) (and p (or (directory-exists? p) (file-exists? p))))
          (list (find-collects-dir) (find-config-dir) (find-lib-dir) (find-dll-dir)
                (let-values ([(folder name dir?) (split-path racket-exe)]) folder))))
(define prelude "(define-syntax-rule (try e) (with-handlers ([void (lambda (x) 'refused)]) e 'done))")
(define (racket-args expr) (list "-n" "-l" "racket/base" "-l" "racket/tcp" "-l" "racket/udp" "-l" "racket/file" "-e" prelude "-e" expr))

(define (finish w)
  (close-output-port (worker-stdin w))
  (define err #f)
  (define reader (thread (lambda () (set! err (port->string (worker-stderr w))))))
  (define out (port->string (worker-stdout w)))
  (define code (worker-wait w))
  (thread-wait reader)
  (close-input-port (worker-stdout w))
  (close-input-port (worker-stderr w))
  (values code out err))
;; What the worker prints, read
(define (say expr #:read [read '()] #:write [write '()] #:environment [environment '()])
  (define-values (code out err)
    (finish (launch-sandboxed-worker racket-exe (racket-args (format "(write ~s)" expr)) #:read (append racket-files read) #:write write #:environment environment)))
  (check-equal? code 0 err)
  (with-input-from-string out read*))
(define (read*) (read))
(define (say-unheld expr)
  (define-values (code out err) (finish (launch-worker racket-exe (racket-args (format "(write ~s)" expr)))))
  (with-input-from-string out read*))

(define folder (make-temporary-directory "rally-sandbox-~a"))
(define-values (given secret writable) (apply values (for/list ([n '("given" "secret" "writable")]) (build-path folder n))))
(for-each make-directory (list given secret writable))
(define (put f) (display-to-file "words" f #:exists 'truncate) (path->string f))
(define given-file (put (build-path given "a.txt")))
(define secret-file (put (build-path secret "b.txt")))
(define written-file (path->string (build-path writable "c.txt")))

(test-case "this system can hold a worker"
  (check-false (sandbox-problem)))

(test-case "it reads what it was given and nothing else"
  (define home (find-system-path 'home-dir))       ; asked here: held, Racket takes another folder for one it cannot see
  (define expr `(list (try (file->string ,given-file)) (try (file->string ,secret-file)) (try (directory-list ,(path->string secret)))
                      (try (directory-list ,(path->string home)))))
  (check-equal? (say-unheld expr) '(done done done done))
  ;; a computer may let every container into this folder by itself, and then its access list says so
  (with-check-info (['home (if (eq? (system-type) 'windows) (with-output-to-string (lambda () (system* (find-executable-path "icacls.exe") home))) home)])
    (check-equal? (say #:read (list given) expr) '(done refused refused refused))))

(test-case "a single file can be given, and a link is what it leads to"
  (check-equal? (say #:read (list secret-file) `(list (try (file->string ,secret-file)) (try (file->string ,given-file)))) '(done refused))
  (unless (eq? (system-type) 'windows)
    (define link (build-path folder "link"))
    (make-file-or-directory-link given link)
    (check-equal? (say #:read (list link) `(try (file->string ,given-file))) 'done)))

(test-case "it changes what it may write to and nothing else"
  (define new (path->string (build-path given "new.txt")))
  (check-equal? (say #:read (list given) #:write (list writable)
                     `(list (try (display-to-file "kept" ,written-file)) (try (file->string ,written-file)) (try (display-to-file "x" ,new))
                            (try (display-to-file "x" ,given-file #:exists 'truncate)) (try (delete-file ,given-file)) (try (display-to-file "x" ,secret-file #:exists 'append))))
                '(done done refused refused refused refused))
  (check-equal? (file->string written-file) "kept")
  (check-equal? (file->string given-file) "words")
  (check-equal? (file->string secret-file) "words")
  (check-false (file-exists? new)))

(test-case "it leaves no link in what it may write to"
  (define link (path->string (build-path writable "link")))
  (check-equal? (say #:write (list writable) `(try (make-file-or-directory-link ,secret-file ,link))) 'refused)
  (check-false (link-exists? link)))

(unless (eq? (system-type) 'windows)
  (test-case "it changes no permissions of what it only reads"
    (define before (file-or-directory-permissions given-file 'bits))
    (check-equal? (say #:read (list given) `(try (file-or-directory-permissions ,given-file #o777))) 'refused)
    (check-equal? (file-or-directory-permissions given-file 'bits) before)))

(test-case "it has no network, this computer's own included"
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (define-values (a port b c) (tcp-addresses listener #t))
  (define heard #f)
  (define ears (thread (lambda () (let loop () (define-values (in out) (tcp-accept listener)) (set! heard #t) (close-input-port in) (close-output-port out) (loop)))))
  (define expr `(try (tcp-connect "127.0.0.1" ,port)))
  (check-equal? (say-unheld expr) 'done)
  (check-true heard)
  (set! heard #f)
  (check-equal? (say expr) 'refused)
  (check-false heard)
  (kill-thread ears)
  (tcp-close listener)
  ;; Windows lets such a program send, and drops what it sent
  (define ear (udp-open-socket))
  (udp-bind! ear "127.0.0.1" 0)
  (define-values (_a ear-port _b _c) (udp-addresses ear #t))
  (define (heard-within seconds) (and (sync/timeout seconds (udp-receive!-evt ear (make-bytes 9))) #t))
  (define send `(try (let ([s (udp-open-socket)]) (udp-send-to s "127.0.0.1" ,ear-port #"x"))))
  (say-unheld send)
  (check-true (heard-within 10))
  (define said (say send))
  (unless (eq? (system-type) 'windows) (check-equal? said 'refused))
  (check-false (heard-within 0.5))
  (udp-close ear))

;; A program of the system's own, which every program may read, so that nothing but the sandbox is in its way. What counts is that it does
;; nothing: whether the system starts none, or ends it before its first instruction, is its own business. The answer is how it went:
;; what it wrote and its exit code, or why it was not started.
(test-case "it starts no other program"
  (define left (path->string (build-path writable "left.txt")))
  (define-values (program arguments)
    (if (eq? (system-type) 'windows)
        (values (path->string (find-executable-path "cmd.exe")) (list "/c" (format "echo hello> ~a& echo hello" left)))
        (values "/bin/sh" (list "-c" (format "echo hello > '~a'; echo hello" left)))))
  (define expr
    `(with-handlers ([exn:fail? exn-message])
       (define-values (sp out in err) (subprocess #f #f #f ,program ,@arguments))
       (close-output-port in)
       (define said (read-line out))
       (subprocess-wait sp)
       (list (if (eof-object? said) "" said) (subprocess-status sp))))
  (define free (say-unheld expr))
  (check-pred pair? free)
  (check-regexp-match #rx"hello" (car free))
  (check-true (file-exists? left))
  (delete-file left)
  (define held (say #:write (list writable) expr))
  (with-check-info (['held held])
    (check-true (or (string? held) (and (equal? (car held) "") (not (zero? (cadr held))))))
    (check-false (file-exists? left))))

(test-case "it gets the environment it was given and none of this program's own"
  (putenv "RALLY_TEST_KEY" "a secret")
  (check-equal? (say #:environment '(("RALLY_TEST_GIVEN" . "for you")) '(list (getenv "RALLY_TEST_KEY") (getenv "RALLY_TEST_GIVEN"))) '(#f "for you")))

(when (eq? (system-type 'os*) 'linux)
  (test-case "what the environment says to the loader is for the worker, and not for the program that holds it"
    (define-values (code out err)
      (finish (launch-sandboxed-worker racket-exe (racket-args "(write (getenv \"LD_PRELOAD\"))") #:read racket-files #:environment '(("LD_PRELOAD" . "/nowhere.so")) #:memory-limit 2000)))
    (check-equal? out "\"/nowhere.so\"" err)
    (check-equal? (length (regexp-match* #rx"/nowhere.so" err)) 1 err))
  (test-case "it makes no file that runs as its owner, and none in memory"
    (define made (path->string (build-path writable "made")))
    (define (c name . arguments) `((get-ffi-obj ,name #f (_fun #:varargs-after 2 ,@(map (lambda (a) (if (string? a) '_path '_int)) arguments) -> _int)) ,@arguments))
    (check-equal? (say #:write (list writable)
                       `(let () (local-require ffi/unsafe) (list ,(c "open" made #o101 #o4755) (negative? ,(c "memfd_create" "m" 0)) (<= 0 ,(c "open" made #o101 #o644)))))
                  '(-1 #t #t))))

(when (eq? (system-type) 'macosx)
  (test-case "it sees no other program of the person's, nor its arguments and environment"
    (define expr
      `(let ()
         (local-require ffi/unsafe)
         (define names (list->cblock (list 1 49 ,((get-ffi-obj 'getpid #f (_fun -> _int)))) _int))      ; kern.procargs2.PID
         (define size (malloc _size 'atomic-interior))
         (ptr-set! size _size 100000)
         (define room (malloc 100000 'atomic-interior))
         (list ((get-ffi-obj 'sysctl #f (_fun _pointer _uint _pointer _pointer _pointer _size -> _int)) names 3 room size #f 0)
               (< 1 ((get-ffi-obj 'proc_listallpids #f (_fun _pointer _int -> _int)) room 100000)))))
    (check-equal? (say-unheld expr) '(0 #t))
    (check-equal? (say expr) '(-1 #f))))

(test-case "it speaks over its pipes, and can be ended"
  (define w (launch-sandboxed-worker racket-exe (racket-args "(let loop () (define l (read-line)) (unless (eof-object? l) (displayln (string-upcase l)) (flush-output) (loop)))")
                                     #:read racket-files))
  (displayln "hello" (worker-stdin w))
  (flush-output (worker-stdin w))
  (check-equal? (sync/timeout 60 (read-line-evt (worker-stdout w) 'any)) "HELLO")
  (worker-kill! w)
  (check-not-false (sync/timeout 10 (worker-subprocess w)))
  ;; the pipe ends when the last process that has it does
  (check-pred eof-object? (sync/timeout 10 (read-line-evt (worker-stdout w))))
  (close-output-port (worker-stdin w)) (close-input-port (worker-stdout w)) (close-input-port (worker-stderr w)))

(test-case "its memory limit holds"
  (define w (launch-sandboxed-worker racket-exe (racket-args "(define v (make-bytes (* 1024 1024 1024) 1)) (sleep 30) (display \"done\")") #:read racket-files #:memory-limit 300))
  (check-not-false (sync/timeout 60 (worker-subprocess w)))
  (define-values (code out err) (finish w))
  (check-not-equal? code 0)
  (check-equal? out "")
  (check-not-false (memq (worker-memory-limited? w) (if (eq? (system-type) 'unix) '(#t unknown) '(#t)))))

(test-case "its exit code is the program's"
  (define-values (code out err) (finish (launch-sandboxed-worker racket-exe (racket-args "(exit 7)") #:read racket-files)))
  (check-equal? code 7 err))

;; On Windows this and Racket.exe run at one address only, which its container takes no program for (native/rally-sandbox/src/racket.rs)
(test-case "a program that raco exe made can be a worker"
  (define source (build-path folder "packed.rkt"))
  (define program (build-path given (if (eq? (system-type) 'windows) "packed.exe" "packed")))
  (display-to-file "(module packed racket/base (write (list (vector->list (current-command-line-arguments)) (with-handlers ([void (lambda (e) 'refused)]) (file-size (vector-ref (current-command-line-arguments) 1))))))" source)
  (define-values (made out in err) (subprocess #f #f #f racket-exe "-l-" "raco" "exe" "-o" program source))
  (close-output-port in)
  (define said (string-append (port->string out) (port->string err)))
  (subprocess-wait made)
  (check-equal? (subprocess-status made) 0 said)
  (define-values (code answer complaint) (finish (launch-sandboxed-worker program (list "a \"b\" \\" given-file "naïve") #:read (cons given racket-files))))
  (check-equal? code 0 complaint)
  (check-equal? (with-input-from-string answer read*) (list (list "a \"b\" \\" given-file "naïve") 5)))

(test-case "nothing is started where the system cannot hold it"
  (define-values (test ctl) (make-test-processes-backend))
  (define started? #f)
  (define (launch . _) (set! started? #t) (error "started"))
  (define none (make-processes-backend #:name 'none #:alive? void #:memory (lambda (_) #f) #:launch launch))
  (define weak (make-processes-backend #:name 'weak #:alive? void #:memory (lambda (_) #f) #:launch launch #:launch-sandboxed launch #:sandbox-problem (lambda () "no Landlock")))
  (for ([b (list none weak)] [why (list #rx"has no sandbox" #rx"no Landlock")])
    (parameterize ([current-processes-backend b])
      (check-exn (lambda (e) (and (exn:fail:unsupported? e) (regexp-match? why (exn-message e)))) (lambda () (launch-sandboxed-worker racket-exe '())))))
  (check-false started?))

(test-case "what cannot be given is said, and nothing is started"
  (for ([bad (list (build-path folder "not there") (car (filesystem-root-list)))])
    (check-exn exn:fail:contract? (lambda () (launch-sandboxed-worker racket-exe '() #:read (list bad)))))
  (check-exn exn:fail:contract? (lambda () (launch-sandboxed-worker given '()))))

(when (eq? (system-type) 'windows)
  (test-case "what the files' access lists said of the worker is gone after it"
    (define (icacls)
      (define-values (sp out in err) (subprocess #f #f #f (find-executable-path "icacls.exe") given-file))
      (close-output-port in)
      (begin0 (port->string out) (close-input-port out) (close-input-port err) (subprocess-wait sp)))
    (define (named?) (regexp-match? #rx"S-1-15-2-" (icacls)))
    (let wait ([left 100]) (when (and (named?) (positive? left)) (sleep 0.1) (wait (sub1 left))))
    (check-false (named?) (icacls))))
