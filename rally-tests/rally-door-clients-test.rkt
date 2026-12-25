#lang racket/base
;; What a door does with clients that misbehave, and with several at once (rally #463): lines that are too long or are no request, two
;; at a time, one that stops reading. Raw connections, since rally/door-client sends none of that. The host turns on this thread.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/string racket/tcp json
         "../rally/main.rkt" "../rally/door.rkt" "../rally/door-client.rkt"
         (only-in "../rally/private/base/door-wire.rkt" most-line-bytes)
         (only-in "../rally/private/windows/window.rkt" run-host-step!))

(define dir (make-temporary-file "rally-doors-~a" 'directory))
(define presses 0)
(define window (open-window (column (text-field "Ada" #:name "Name") (column (for/list ([i 100]) (text (make-string 2000 #\w) #:name "Long"))) (button "Go" #:action (lambda () (set! presses (add1 presses)))))
                            #:title "Many" #:width 300 #:height 200))
(for ([_ 5]) (run-host-step!))
(define door (open-door (list window) #:name "Many" #:directory dir))
(define token (hash-ref (call-with-input-file (door-file door) read-json) 'token))

;; What thunk gives, run on another thread while the host turns here
(define (from-outside thunk)
  (define done (make-channel))
  (thread (lambda () (channel-put done (with-handlers ([exn:fail? values]) (box (thunk))))))
  (let loop ([turns 0])
    (cond [(sync/timeout 0.001 done) => (lambda (v) (if (exn? v) (raise v) (unbox v)))]
          [(> turns 20000) (error "no answer")]
          [else (run-host-step!) (loop (add1 turns))])))
(define-syntax-rule (outside e) (from-outside (lambda () e)))

(struct raw (in out))
(define (call-raw #:hello? [hello? #t] proc)
  (define-values (in out) (tcp-connect "127.0.0.1" (door-port door)))
  (define c (raw in out))
  (dynamic-wind void
                (lambda ()
                  (when hello? (check-true (hash-ref (ask c (hasheq 'op "hello" 'version 1 'token token)) 'ok)))
                  (proc c))
                (lambda () (close-input-port in) (close-output-port out))))
(define (say! c s) (write-string s (raw-out c)) (newline (raw-out c)) (flush-output (raw-out c)))
(define (hear c) (define l (read-line (raw-in c))) (if (eof-object? l) l (string->jsexpr l)))
(define (ask c m) (say! c (jsexpr->string m)) (hear c))
(define (code-of reply) (hash-ref (hash-ref reply 'error (hasheq)) 'code #f))

(test-case "a line that is no request is answered and ends the connection"
  (for ([line '("not json" "[1,2]" "\"hello\"" "{\"op\":" "")])
    (outside (call-raw (lambda (c)
                         (say! c line)
                         (check-equal? (code-of (hear c)) "bad-request" line)
                         (check-pred eof-object? (hear c) line))))))

(test-case "a request with a part that is missing or wrong is answered, and the connection goes on"
  (outside
   (call-raw
    (lambda (c)
      (define (code . kvs) (code-of (ask c (apply hasheq kvs))))
      (check-equal? (code 'id 1) "unknown-op")
      (check-equal? (code 'op 7) "unknown-op")
      (check-equal? (code 'op "fly") "unknown-op")
      (check-equal? (code 'op "tree") "bad-request")
      (check-equal? (code 'op "tree" 'window "1") "bad-request")
      (check-equal? (code 'op "tree" 'window 77) "no-such-window")
      (define w (hash-ref (first (hash-ref (ask c (hasheq 'op "windows")) 'windows)) 'window))
      (check-equal? (code 'op "tree" 'window w 'node 0) "bad-request")
      (check-equal? (code 'op "text" 'window w) "bad-request")
      (check-equal? (code 'op "act" 'window w 'node 999999 'action "press") "no-such-node")
      (define reply (ask c (hasheq 'op "windows" 'id '(1 "a"))))
      (check-equal? (hash-ref reply 'id) '(1 "a") "an id is given back as it came")))))

(test-case "a line over the limit ends the connection, before and after the hello, and the door goes on"
  (define long (make-string (add1 most-line-bytes) #\a))
  (define (send-long c)
    ;; the door may close while this is still being written
    (with-handlers ([exn:fail? void]) (say! c long)))
  (outside (call-raw (lambda (c) (send-long c)
                       (define r (with-handlers ([exn:fail? (lambda (_) eof)]) (hear c)))
                       (check-true (or (eof-object? r) (equal? (code-of r) "bad-request"))))))
  (outside (call-raw #:hello? #f
                     (lambda (c) (send-long c) (check-pred eof-object? (with-handlers ([exn:fail? (lambda (_) eof)]) (hear c))))))
  (outside (call-raw (lambda (c) (check-true (hash-ref (ask c (hasheq 'op "windows")) 'ok))))))

(test-case "two clients at once each get their own answers"
  (define (client n)
    (call-raw
     (lambda (c)
       (define w (hash-ref (first (hash-ref (ask c (hasheq 'op "windows")) 'windows)) 'window))
       (for/and ([i 30])
         (define id (format "~a-~a" n i))
         (define r (ask c (hasheq 'id id 'op (if (even? i) "tree" "windows") 'window w)))
         (and (equal? (hash-ref r 'id) id) (hash-has-key? r (if (even? i) 'root 'windows)))))))
  (check-equal? (outside (let ([answers (for/list ([n 2]) (define ch (make-channel)) (thread (lambda () (channel-put ch (client n)))) ch)])
                           (map channel-get answers)))
                '(#t #t)))

(test-case "a client that stops reading holds up neither the window nor another client"
  (outside
   (call-raw
    (lambda (slow)
      (define w (hash-ref (first (hash-ref (ask slow (hasheq 'op "windows")) 'windows)) 'window))
      ;; replies of 400 KB each that nobody reads: more than the system's buffers take
      (for ([_ 100]) (say! slow (jsexpr->string (hasheq 'op "tree" 'window w))))
      (call-raw
       (lambda (c)
         (define go (let find ([n (hash-ref (ask c (hasheq 'op "tree" 'window w)) 'root)])
                      (if (equal? (hash-ref n 'name) "Go") n (ormap find (hash-ref n 'children)))))
         (check-true (hash-ref (ask c (hasheq 'op "act" 'window w 'node (hash-ref go 'id) 'action "press")) 'ok))
         (check-equal? presses 1)))))))

(door-close! door)
(window-close! window)
