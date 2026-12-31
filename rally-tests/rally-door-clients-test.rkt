#lang racket/base
;; What a door does with clients that misbehave, and with several at once (rally #463): lines that are too long or are no request, two
;; at a time, one that stops reading. Raw connections, since rally/door-client sends none of that. The host turns on this thread.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/string racket/tcp json
         "../rally/main.rkt" "../rally/door.rkt" "../rally/door-client.rkt"
         (only-in "../rally/private/base/door-wire.rkt" most-line-bytes write-door-file!)
         (only-in "../rally/private/windows/door.rkt" stalled-seconds) "../rally/private/windows/door-operations.rkt"
         (only-in "../rally/private/host/native/driver/window.rkt" native-window-session)
         (only-in "../rally/private/runtime/accessibility-bridge.rkt" detach-accessibility!)
         (only-in "../rally/private/runtime/root/state.rkt" root-accessibility-tree)
         (only-in "../rally/private/windows/window.rkt" run-host-step!))

(define dir (make-temporary-file "rally-doors-~a" 'directory))
(define presses 0)
(define window (open-window (column (text-field "Ada" #:name "Name") (column (for/list ([i 100]) (text (make-string 2000 #\w)))) (button "Go" #:action (lambda () (set! presses (add1 presses)))))
                            #:title "Many" #:width 300 #:height 200))
(for ([_ 5]) (run-host-step!))
(define door (open-door (list window) #:name "Many" #:window-access 'act #:directory dir))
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

(test-case "a client that has the token comes in however many others are connected, and one that has not said it keeps no place"
  (define others (outside (for/list ([_ 100]) (define-values (in out) (tcp-connect "127.0.0.1" (door-port door))) (raw in out))))
  (outside (call-raw (lambda (c) (check-true (hash-ref (ask c (hasheq 'op "windows")) 'ok)))))
  ;; the first of them went for the last
  (check-pred eof-object? (outside (with-handlers ([exn:fail? (lambda (_) eof)]) (hear (first others)))))
  (for ([c (in-list others)]) (close-input-port (raw-in c)) (close-output-port (raw-out c))))

(test-case "the places are for clients that have the token, and one more is told that there is none"
  (define in (outside (for/list ([_ 16]) (door-connect "Many" #:directory dir))))
  (define (code) (with-handlers ([exn:fail:door? exn:fail:door-code]) (door-disconnect! (door-connect "Many" #:directory dir)) 'in))
  (check-equal? (outside (code)) "refused")
  (door-disconnect! (first in))
  (check-equal? (outside (let loop ([n 0]) (define c (code)) (if (or (eq? c 'in) (> n 200)) c (begin (sleep 0.02) (loop (add1 n)))))) 'in)
  (for-each door-disconnect! (rest in))
  ;; the next test's clients need their places
  (outside (let loop ([n 0]) (unless (or (null? (call-now (lambda () (signal-peek (door-clients door))))) (> n 1500)) (sleep 0.02) (loop (add1 n)))))
  (check-equal? (signal-peek (door-clients door)) '()))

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
      ;; replies of 200 KB each that nobody reads: more than the system's buffers take
      (for ([_ 100]) (say! slow (jsexpr->string (hasheq 'op "tree" 'window w))))
      (call-raw
       (lambda (c)
         (define go (let find ([n (hash-ref (ask c (hasheq 'op "tree" 'window w)) 'root)])
                      (if (equal? (hash-ref n 'name) "Go") n (ormap find (hash-ref n 'children)))))
         (check-true (hash-ref (ask c (hasheq 'op "act" 'window w 'node (hash-ref go 'id) 'action "press")) 'ok))
         (check-equal? presses 1)))))))

(test-case "a client that takes nothing of its reply is let go in the end"
  (define patient (stalled-seconds))
  (stalled-seconds 0.3)
  (define one (open-door (list window) #:name "Impatient" #:window-access 'act #:directory dir))
  (define secret (hash-ref (call-with-input-file (door-file one) read-json) 'token))
  (define-values (in out) (tcp-connect "127.0.0.1" (door-port one)))
  (define c (raw in out))
  (outside
   (begin
     (ask c (hasheq 'op "hello" 'version 1 'token secret))
     (define w (hash-ref (first (hash-ref (ask c (hasheq 'op "windows")) 'windows)) 'window))
     (for ([_ 100]) (say! c (jsexpr->string (hasheq 'op "tree" 'window w))))
     ;; the client reads nothing, and learns that it was let go from a request that cannot be written any more
     (check-true (for/or ([_ 300])
                   (sleep 0.1)
                   (with-handlers ([exn:fail:network? (lambda (_) #t)]) (say! c "") #f))
                 "the door ends the connection")
     ;; what was on its way is still there, and then the connection's end instead of a hundred replies
     (define got (with-handlers ([exn:fail? (lambda (_) 0)]) (let loop ([n 0]) (if (eof-object? (read-line in)) n (loop (add1 n))))))
     (check-true (< got 100) (format "~a replies" got))))
  (close-input-port in) (close-output-port out)
  (stalled-seconds patient)
  (door-close! one))

;; ---- events ---------------------------------------------------------------------------------------

(define (turn!) (for ([_ 3]) (run-host-step! #:timeout 0.001)))
(define-syntax-rule (with-client (c w) d body ...)
  (let* ([c (door-connect d #:directory dir)] [w (first (outside (door-windows c)))])
    body ...
    (door-disconnect! c)))

(test-case "a change is told to a client that asked, once until it hears it, and to nobody else"
  (define note (signal "one"))
  (define secret (signal "abc"))
  (define small (open-window (column (text note) (text-field secret #:name "Password" #:obscured? #t #:on-change (lambda (s) (signal-set! secret s))))
                             #:title "Small" #:width 200 #:height 100))
  (turn!)
  (define d (open-door (list small) #:name "Small" #:window-access 'act #:directory dir))
  (with-client (asks w) "Small"
    (with-client (does-not v) "Small"
      (outside (door-watch! asks w))
      (outside (door-watch! asks w))                       ; twice is once
      (signal-set! note "two") (turn!)
      (check-equal? (door-wait asks #:timeout 5) (hasheq 'event "changed" 'window (hash-ref w 'window)))
      (check-false (door-wait asks #:timeout 0.1))
      (check-false (door-wait does-not #:timeout 0.05))
      (turn!)
      (check-false (door-wait asks #:timeout 0.1) "nothing changed")
      ;; an event that comes before a reply is kept for door-wait
      (signal-set! note "three") (turn!) (sleep 0.1)
      (check-equal? (hash-ref (first (outside (door-windows asks))) 'title) "Small")
      (check-equal? (hash-ref (door-wait asks #:timeout 0) 'event) "changed")
      ;; a hundred changes that nobody hears are a few events
      (for ([i 100]) (signal-set! note (number->string i)) (turn!))
      (sleep 0.1)
      (check-true (<= (let count ([n 0]) (if (door-wait asks #:timeout 0.1) (count (add1 n)) n)) 100))

      ;; what is typed into a password's field is not counted for anybody
      (define field (outside (door-find does-not v #:name "Password")))
      (outside (door-act! does-not v field 'focus)) (turn!)
      (let drain () (when (door-wait asks #:timeout 0.1) (drain)))
      (for ([s '("abcd" "abcde" "")])
        (outside (door-act! does-not v field 'set-value s)) (turn!)
        (check-equal? (signal-peek secret) s)
        (check-false (door-wait asks #:timeout 0.1) "a password's change is not told"))

      (outside (door-watch! asks w #f))
      (signal-set! note "after") (turn!)
      (check-false (door-wait asks #:timeout 0.1) "it asked to hear no more")
      (outside (door-watch! asks w))
      (window-close! small) (turn!)
      ;; after it may come what was told before
      (check-true (let closed? ([n (door-wait asks #:timeout 30)]) (and n (or (equal? (hash-ref n 'event) "closed") (closed? (door-wait asks #:timeout 30))))))
      (check-false (door-wait asks #:timeout 0.1) "that is the last")))
  (door-close! d))

(test-case "a client that leaves, and a door that closes, leave nothing kept in the window"
  (define r (window-root window))
  ;; a window of the headless host has a reader of its own, as with a screen reader on
  (detach-accessibility! (native-window-session window))
  (with-client (c w) "Many"
    (outside (door-watch! c w))
    (check-not-false (root-accessibility-tree r))
    (void))
  (for ([_ 50] #:when (root-accessibility-tree r)) (run-host-step! #:timeout 0.01))
  (check-false (root-accessibility-tree r))
  (define c (door-connect "Many" #:directory dir))
  (outside (door-watch! c (first (door-windows c))))
  (check-not-false (root-accessibility-tree r))
  (door-close! door)
  (for ([_ 5]) (run-host-step! #:timeout 0.01))
  (check-false (root-accessibility-tree r))
  (check-exn exn:fail:door? (lambda () (door-windows c)))
  (door-disconnect! c))

;; A connection closed with something unread is reset, and the system says so by an error in reading or in writing, whichever comes first
(test-case "a client whose connection is lost is told that the door closed, whatever the system calls it"
  (define l (tcp-listen 0 4 #t "127.0.0.1"))
  (define port (let-values ([(_h port _to _p) (tcp-addresses l #t)]) port))
  (define elsewhere (build-path dir "lost"))
  (write-door-file! (build-path elsewhere "lost.json") (hasheq 'rally-door 1 'name "Lost" 'pid 1 'port port 'token "t"))
  (for ([after '(0.2 0)])   ; while the client waits for its answer, and before it asks
    (define gone
      (thread (lambda ()
                (define-values (in out) (tcp-accept l))
                (write-string (string-append (jsexpr->string (hasheq 'ok #t 'id (hash-ref (string->jsexpr (read-line in)) 'id))) "\n") out)
                (flush-output out)
                (sleep after)
                (close-input-port in) (close-output-port out))))
    (define c (door-connect "Lost" #:directory elsewhere))
    (when (zero? after) (sync gone))
    (define (closed? e) (and (exn:fail:door? e) (equal? (exn:fail:door-code e) "closed")))
    (for ([_ 3]) (check-exn closed? (lambda () (door-windows c))))
    (check-exn closed? (lambda () (door-wait c #:timeout 5)))
    (door-disconnect! c))
  (tcp-close l))

(test-case "the hello says which operations there are, and each has a capability and a thread"
  (define s (make-served (lambda () (list window)) #t))
  (define all (visit s void)) (define some (visit s void #:may 'read))
  (check-equal? (allowed-operations all) '("act" "text" "tree" "watch" "windows"))
  (check-equal? (allowed-operations some) '("text" "tree" "watch" "windows"))
  ;; a table of one's own: an operation for the session's thread runs there, and needs no turn of the host
  (define here (current-thread))
  (define table (hash "where" (operation 'read 'session (lambda (v m) (lambda () (hasheq 'here (eq? here (current-thread))))))
                      "raise" (operation 'act 'session (lambda (v m) (error "no such luck")))))
  (check-equal? (answer all (hasheq 'op "where" 'id 3) table) (hasheq 'ok #t 'id 3 'here #t))
  (check-equal? (code-of (answer all (hasheq 'op "raise") table)) "failed")
  (check-equal? (code-of (answer some (hasheq 'op "raise") table)) "not-allowed")
  (check-equal? (code-of (answer some (hasheq 'op "tree") table)) "unknown-op"))

(window-close! window)
