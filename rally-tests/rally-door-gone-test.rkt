#lang racket/base
;; What an operation of a door hears of its client's end while it runs (rally #650): the event of visitor-gone. The host turns on this thread.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/tcp json
         "../rally/main.rkt" "../rally/test.rkt" "../rally/private/windows/door.rkt" "../rally/private/windows/door-operations.rkt")

(define dir (make-temporary-file "rally-doors-~a" 'directory))
(define window (open-window (button "Go") #:title "Waits" #:width 300 #:height 200))
(define begun (make-semaphore 0))
(define answers (make-channel))
(define heard (make-channel))
(define table
  (hash-set door-operations "ask-person"
            (operation 'read 'session
                       (lambda (v m)
                         (semaphore-post begun)
                         (define said (sync answers (wrap-evt (visitor-gone v) (lambda (_) 'gone))))
                         (thread (lambda () (channel-put heard said)))
                         (hasheq 'said (if (symbol? said) (symbol->string said) said))))))
(define d (open-door/table table (list window) #:name "Waits" #:directory dir))
(define token (hash-ref (call-with-input-file (door-file d) read-json) 'token))

(define (soon e) (or (sync/timeout 30 e) (error "nothing came in 30 seconds")))
(define (client . requests)
  (define-values (in out) (tcp-connect "127.0.0.1" (door-port d)))
  (define (send! m) (write-json m out) (newline out) (flush-output out))
  (send! (hasheq 'op "hello" 'version 1 'token token))
  (check-true (hash-ref (hear in) 'ok))
  (for-each send! requests)
  (values in out send!))
(define (hear in) (soon (thread-result (lambda () (read-json in)))))
(define (thread-result thunk) (define c (make-channel)) (thread (lambda () (channel-put c (thunk)))) c)
(define wait-for (hasheq 'id 1 'op "ask-person"))

(test-case "an operation that waits is told when the connection ends, also with more requests sent behind it"
  (for ([behind (list '() (list (hasheq 'id 2 'op "none")) (for/list ([i 200]) (hasheq 'id i 'op (make-string 1000 #\n))))])
    (define-values (in out _send!) (apply client wait-for behind))
    (soon begun)
    (check-false (sync/timeout 0.05 heard) "not before")
    (close-input-port in) (close-output-port out)
    (check-equal? (soon heard) 'gone)))

;; in pieces: what the door reads no more is refused by the system
(test-case "one that sends more than a line may have ahead of the reply is let go, and what waits hears of it"
  (define-values (in out _send!) (client wait-for))
  (soon begun)
  (define sender
    (thread (lambda () (with-handlers ([exn:fail? void]) (for ([_ (in-range 80)]) (write-bytes (make-bytes 65536 32) out) (flush-output out))))))
  (check-equal? (soon heard) 'gone)
  (soon sender)
  (check-equal? (soon (thread-result (lambda () (with-handlers ([exn:fail? (lambda (_) 'closed)]) (if (eof-object? (read-json in)) 'closed 'open))))) 'closed)
  (close-input-port in) (with-handlers ([exn:fail? void]) (close-output-port out)))

(test-case "two million bytes ahead are looked through, and the end after them is heard"
  (define-values (in out _send!) (client wait-for))
  (soon begun)
  (write-bytes (make-bytes 2000000 32) out)
  (close-output-port out) (close-input-port in)
  (check-equal? (soon heard) 'gone))

(test-case "while the client stays it is answered, and what it sent meanwhile is answered after it, whole and in order"
  (define-values (in out send!) (client wait-for (hasheq 'id 2 'op "none")))
  (soon begun)
  (send! (hasheq 'id 3 'op "ask-person"))
  (channel-put answers "yes")
  (check-equal? (soon heard) "yes")
  (check-equal? (hash-ref (hear in) 'said) "yes")
  (define second-reply (hear in))
  (check-equal? (hash-ref second-reply 'id) 2)
  (check-equal? (hash-ref (hash-ref second-reply 'error) 'code) "unknown-op")
  (soon begun)
  (channel-put answers "again")
  (check-equal? (soon heard) "again")
  (check-equal? (hash-ref (hear in) 'said) "again")
  (close-input-port in) (close-output-port out))

(door-close! d)
(window-close! window)
