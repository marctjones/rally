#lang racket/base
;; What a call to a socket gives whose program was killed
(require "winsock.rkt" racket/file)
(define f (build-path (getenv "TRIAL_DIR") "stale"))
(make-directory* (getenv "TRIAL_DIR"))
(define racket (find-executable-path (find-system-path 'exec-file)))
(define-values (p o i e) (subprocess #f #f #f racket (build-path (getenv "TRIAL_HERE") "local-socket-trial.rkt") "serve" (path->string f)))
(void (read-line o)) (subprocess-kill p #t) (subprocess-wait p)
(for ([wait '(0 0.5 2)]) (sleep wait)
  (write (list 'after wait (with-handlers ([exn:fail? exn-message]) (define-values (in out) (connect-to f)) (write-bytes #"GET\n\n" out) (flush-output out) (list 'connected (or (sync/timeout 1 (read-line-evt in)) 'silence)))))
  (newline))
(exit 0)
