#lang racket/base
;; The door (windows/door.rkt, door-link.rkt, #366) on the headless host: a client on a thread of its own reads a window
;; and acts in it through a real connection, while this thread turns the host as a program's loop would. What a
;; password's field holds never leaves, and nobody comes in without the token.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/port racket/tcp json setup/dirs rally/platform/processes
         "../rally/main.rkt" "../rally/owners.rkt" "../rally/door.rkt" "../rally/door-client.rkt" (only-in "../rally/private/windows/window.rkt" run-host-step!))

(define dir (make-temporary-file "rally-doors-~a" 'directory))

;; What thunk gives, run where a script would be: on another thread, while the host turns here.
(define (from-outside thunk)
  (define done (make-channel))
  (thread (lambda () (channel-put done (with-handlers ([exn:fail? values]) (box (thunk))))))
  (let loop ([turns 0])
    (cond [(sync/timeout 0 done) => (lambda (v) (if (exn? v) (raise v) (unbox v)))]
          [(> turns 3000) (fail "the door did not answer")]
          [else (run-host-step! #:timeout 0.01) (loop (add1 turns))])))
(define-syntax-rule (outside body ...) (from-outside (lambda () body ...)))

(define name (signal "Ada"))
(define password (signal "s3cret!"))
(define saved '())
(define window
  (open-window (column (text-field name #:name "Name" #:on-change (lambda (s) (signal-set! name s)))
                       (text-field password #:name "Password" #:obscured? #t
                                   #:on-change (lambda (s) (signal-set! password s)))
                       (button "Save" #:action (lambda () (set! saved (cons (signal-peek name) saved)))))
               #:title "Account" #:width 300 #:height 200))
(for ([_ 5]) (run-host-step!))
(define door (open-door (list window) #:name "Account" #:window-access 'act #:directory dir))

;; Everything the door said of a tree, as one string: a secret that is anywhere in it is found.
(define (all-of v) (jsexpr->string v))

(test-case "the door's file is its owner's alone, and names the port"
  (check-true (file-exists? (door-file door)))
  (unless (eq? (system-type 'os) 'windows)
    (check-equal? (bitwise-and #o777 (file-or-directory-permissions (door-file door) 'bits)) #o600)
    (check-equal? (bitwise-and #o777 (file-or-directory-permissions dir 'bits)) #o700))
  (define a (first (door-addresses #:directory dir)))
  (check-equal? (door-address-name a) "Account")
  (check-equal? (door-address-port a) (door-port door))
  (check-false (regexp-match? #px"[0-9a-f]{16}" (format "~a ~a" a door)) "the token is not printed"))

;; Another program of this person's can use the door. One that is held to its files cannot, not even when it is told the port (#414).
(test-case "a sandboxed worker neither finds the door nor reaches it"
  (define expr
    `(let ()
       (define-syntax-rule (try e) (with-handlers ([exn:fail? (lambda (x) 'refused)]) e 'done))
       (write (list (try (call-with-input-file ,(path->string (door-file door)) read-line)) (try (directory-list ,(path->string dir)))
                    (try (let-values ([(in out) (tcp-connect "127.0.0.1" ,(door-port door))]) (close-output-port out)))))))
  (define exe (let ([p (find-system-path 'exec-file)]) (if (complete-path? p) p (find-executable-path p))))
  (define args (list "-n" "-l" "racket/base" "-l" "racket/tcp" "-e" (format "~s" expr)))
  (define folder-of-exe (let-values ([(folder name dir?) (split-path exe)]) folder))
  (define (said w)
    (close-output-port (worker-stdin w))
    (define errors (thread (lambda () (port->string (worker-stderr w)))))
    (begin0 (read (worker-stdout w)) (worker-wait w) (thread-wait errors)))
  (check-equal? (said (launch-worker exe args)) '(done done done))
  (check-equal? (said (launch-sandboxed-worker exe args #:read (filter values (list folder-of-exe (find-collects-dir) (find-config-dir) (find-lib-dir) (find-dll-dir)))))
                '(refused refused refused)))

(test-case "a script reads the window and acts in it"
  (define c (door-connect "Account" #:directory dir))
  (define w (first (outside (door-windows c))))
  (check-equal? (hash-ref w 'title) "Account")
  (define field (outside (door-find c w #:role 'text-input #:name "Name")))
  (check-equal? (hash-ref field 'value) "Ada")
  (check-not-false (member "set-value" (hash-ref field 'actions)))
  (outside (door-act! c w field 'set-value "Grace"))
  (check-equal? (signal-peek name) "Grace")
  (check-equal? (outside (door-text c w field)) "Grace")
  (outside (door-act! c w (door-find c w #:role 'button #:name "Save") 'press))
  (check-equal? saved '("Grace"))
  (check-exn (lambda (e) (and (exn:fail:door? e) (equal? (exn:fail:door-code e) "no-such-action")))
             (lambda () (outside (door-act! c w field 'fly))))
  (check-exn (lambda (e) (and (exn:fail:door? e) (equal? (exn:fail:door-code e) "no-such-node")))
             (lambda () (outside (door-text c w 999999))))
  (door-disconnect! c))

(test-case "a password's field is set and never read: not its text, and not its length"
  (define c (door-connect "Account" #:directory dir))
  (define w (first (outside (door-windows c))))
  (define tree (outside (door-tree c w)))
  (define field (outside (door-find c w #:name "Password")))
  (check-not-false (member "protected" (hash-ref field 'states)))
  (check-equal? (hash-ref field 'value) (json-null))
  (check-false (regexp-match? #px"s3cret|•{3}|[*]{3}" (all-of tree)))
  (check-false (outside (door-text c w field)))
  (define said (outside (door-request c "text" (hasheq 'window (hash-ref w 'window) 'node (hash-ref field 'id)))))
  (check-true (hash-ref said 'protected))
  (check-false (hash-has-key? said 'length))
  (check-false (hash-has-key? said 'selection))
  (check-false (regexp-match? #rx"s3cret" (or (outside (door-text c w tree)) "")) "nor under the window's own text")
  (outside (door-act! c w field 'set-value "new one"))
  (check-equal? (signal-peek password) "new one")
  (door-disconnect! c))

(test-case "nobody comes in without the token, or with another version"
  (define (first-reply line)
    (define-values (in out) (tcp-connect "127.0.0.1" (door-port door)))
    (write-string line out) (newline out) (flush-output out)
    (begin0 (read-json in) (close-input-port in) (close-output-port out)))
  (define token (hash-ref (call-with-input-file (door-file door) read-json) 'token))
  (for ([line (list "{\"op\":\"hello\",\"version\":1,\"token\":\"0000\"}" "{\"op\":\"windows\"}")])
    (check-equal? (hash-ref (hash-ref (first-reply line) 'error) 'code) "refused"))
  (check-equal? (hash-ref (hash-ref (first-reply (jsexpr->string (hasheq 'op "hello" 'version 99 'token token))) 'error) 'code)
                "version"))

(test-case "a door that only shows runs nothing, and a closed one leaves no file"
  (define shown (open-door (lambda () (list window)) #:name "Looking" #:window-access 'read #:directory dir))
  (define c (door-connect "Looking" #:directory dir))
  (define w (first (outside (door-windows c))))
  (define button (outside (door-find c w #:role 'button #:name "Save")))
  (check-equal? (hash-ref button 'actions) '())
  (check-exn (lambda (e) (and (exn:fail:door? e) (equal? (exn:fail:door-code e) "unknown-op")))
             (lambda () (outside (door-act! c w button 'press))))
  (door-disconnect! c)
  (door-close! shown)
  (door-close! shown)
  (check-false (file-exists? (door-file shown)))
  (define token (hash-ref (call-with-input-file (door-file door) read-json) 'token))
  (door-close! door)
  (check-equal? (door-addresses #:directory dir) '())
  ;; the system may give the port to another program at once, such as a test beside this one: nobody there knows this door's token
  (define answer
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (define-values (in out) (tcp-connect "127.0.0.1" (door-port door)))
      (write-string (jsexpr->string (hasheq 'op "hello" 'version 1 'token token)) out) (newline out) (flush-output out)
      (begin0 (sync/timeout 5 (read-line-evt in 'any)) (close-input-port in) (close-output-port out))))
  (check-false (and (string? answer) (regexp-match? #rx"\"ok\": *true" answer)) (format "~s" answer)))

(window-close! window)

;; #562
(test-case "a reply that no line holds is a failure that says so, and the next request is answered"
  (define shown (signal "short"))
  (define w (open-window (text-field shown #:name "Long") #:title "Long" #:width 300 #:height 200))
  (define d (open-door (list w) #:name "Long" #:window-access 'act #:directory dir))
  (for ([_ 5]) (run-host-step!))
  (define c (door-connect "Long" #:directory dir))
  (define there (first (outside (door-windows c))))
  (define asked (hasheq 'window (hash-ref there 'window) 'node (hash-ref (outside (door-find c there #:name "Long")) 'id)))
  (check-equal? (hash-ref (outside (door-request c "text" asked)) 'text) "short")
  (signal-set! shown (make-string 4500000 #\x))
  (check-exn (lambda (e) (and (exn:fail:door? e) (equal? (exn:fail:door-code e) "too-large") (regexp-match? #rx"ask for a part" (exn-message e))))
             (lambda () (outside (door-request c "text" asked))))
  (check-equal? (length (outside (door-windows c))) 1)
  (door-disconnect! c)
  (door-close! d) (window-close! w))

(test-case "a paste that a client of the door has done is not the person's (#503)"
  (define who '())
  (define w (open-window (column (text-field "" #:name "Here") (button "Paste" #:focus-on-press? #f #:action (action 'paste "Paste" #:edit 'paste)))
                         #:title "Pastes" #:width 300 #:height 200))
  (set-paste-check! (lambda (el by) (set! who (cons by who)) #f))
  (define d (open-door (list w) #:name "Pastes" #:window-access 'act #:directory dir))
  (for ([_ 5]) (run-host-step!))
  (define c (door-connect "Pastes" #:directory dir))
  (define there (first (outside (door-windows c))))
  (outside (door-act! c there (door-find c there #:name "Here") 'focus))
  (outside (door-act! c there (door-find c there #:role 'button #:name "Paste") 'press))
  (set-paste-check! #f)
  (check-equal? who '(program))
  (door-disconnect! c)
  (door-close! d) (window-close! w))
