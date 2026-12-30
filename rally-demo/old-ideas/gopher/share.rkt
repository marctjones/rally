#lang racket/base
;; The action by which a program shares what it holds: other programs on this computer read it as it is at that moment, and change nothing.
(require racket/contract/base "../../../rally/main.rkt" (except-in "protocol.rkt" menu document search info) (only-in "../base/store.rkt" store?))
(provide (contract-out
          [share-action (->* (signal? (-> store? (-> string? string? (or/c #f string? (listof item?)))) port/c) (#:server signal? #:say (-> string? any)) action?)]))

;; store: a signal of the store. answer: what is served from one. server: is set to the server while it runs, and to #f after.
(define (share-action store answer port #:server [server (signal #f)] #:say [say! void])
  (define shared #f)                               ; the store for the server's threads, which may not read a signal
  (define stop-following! void)
  (define (now selector query) ((answer shared) selector query))
  (define (start!)
    (set! shared (signal-peek store))
    (define new (with-handlers ([exn:fail:network? (lambda (_) (serve now))]) (serve now #:port port)))       ; another port where that one is taken
    (set! stop-following! (signal-observe! store (lambda (s) (set! shared s))))
    (signal-set! server new)
    (say! (format "Any program on this computer can read this at gopher://127.0.0.1:~a/ and change nothing." (server-port new))))
  (define (stop! old)
    (server-close! old)
    (stop-following!)
    (set! shared #f)
    (signal-set! server #f)
    (say! "This is no longer shared."))
  (action 'share "&Share on This Computer" #:icon 'globe #:checked? (signal-map (lambda (s) (and s #t)) server)
          #:run (lambda () (define old (signal-peek server)) (if old (stop! old) (start!)))))
