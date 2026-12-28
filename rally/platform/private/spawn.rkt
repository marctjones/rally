#lang racket/base
;; Running a system program for a service (open, xdg-open): never through a shell, with
;; output discarded, and either waited for (its exit code checked) or left to finish on its own.
(require racket/contract/base racket/port (only-in ffi/unsafe/custodian make-custodian-at-root))
(provide (contract-out
          [find-program (-> string? (listof path-string?) (or/c #f path?))]
          [run-program (->* (path-string? (listof string?)) (#:timeout (>/c 0)) exact-integer?)]
          [start-program (-> path-string? (listof string?) void?)]
          [thread-apart (-> (-> any) thread?)]))

;; A thread that goes on when the custodian that is current is shut down, for what a program that was started still needs then: it may run on, or
;; have been ended by that very custodian (rally #626).
(define (thread-apart thunk) (parameterize ([current-custodian (make-custodian-at-root)]) (thread thunk)))

;; The first of `candidates` that is an executable file, else the program on PATH, else #f.
(define (find-program name candidates)
  (or (for/first ([c (in-list candidates)]
                  #:when (and (file-exists? c) (memq 'execute (file-or-directory-permissions c))))
        (if (path? c) c (string->path c)))
      (find-executable-path name)))

(define (spawn exe args)
  (define-values (sp out in err) (apply subprocess #f #f #f exe args))
  (close-output-port in)
  ;; drain so a chatty program never blocks on a full pipe
  (thread (lambda () (copy-port out (open-output-nowhere)) (close-input-port out)))
  (thread (lambda () (copy-port err (open-output-nowhere)) (close-input-port err)))
  sp)

;; Waits at most `timeout` seconds; a program still running then is killed and counts as failed (-1).
(define (run-program exe args #:timeout [timeout 10])
  (define sp (spawn exe args))
  (cond
    [(sync/timeout timeout sp) (subprocess-status sp)]
    [else (subprocess-kill sp #t) -1]))

;; Starts the program and returns; its exit is reaped by a thread, and a failure is logged.
(define (start-program exe args)
  (define sp (spawn exe args))
  (thread (lambda ()
            (sync sp)
            (define code (subprocess-status sp))
            (unless (zero? code)
              (log-warning "rally/platform: ~a ~s exited with ~a" exe args code))))
  (void))
