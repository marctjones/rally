#lang racket/base
;; Extensions in programs of their own, held by the system's sandbox (rally #503; docs/DESIGN.md section 9), as an application uses them:
;; what one shows and hears, what it may ask for, its commands on linked things; and those that misbehave (extensions/unkind.rkt),
;; each of which ends or is passed over, while the window goes on. The host turns on this thread.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/tcp racket/runtime-path racket/string rally rally/test rally/door rally/door-tools rally/extensions rally/objects rally/transfer (only-in rally/element accessibility-node-states)
         "../rally/private/description/extension-wire.rkt" (only-in rally/describe column/data button/data list/data item view-event))
(define-runtime-path folder "extensions")
(define problem (extension-problem))

(struct client (number name) #:transparent)
(define erased 0)
(define slow (make-semaphore 0))
(define title (door-tool "title" 'read #:description "The title of a letter" #:inputs (hasheq 'type "object" 'properties (hasheq 'number (hasheq 'type "integer")) 'required '("number"))))
(define operations
  (list (door-operation title (lambda (input caller) (hasheq 'title (format "Letter ~a for ~a" (hash-ref input 'number) (door-caller-name caller)))))
        (door-operation (door-tool "erase" 'act #:description "Erases all") (lambda (_i _c) (set! erased (add1 erased)) "Gone"))
        (door-operation (door-tool "slow" 'read #:description "Takes long") #:thread 'session
                        (lambda (_i caller) (sync slow (door-caller-gone caller)) "at last"))))

;; what the log is told, newest first
(define logged '())
(define hearing (make-log-receiver (current-logger) 'warning))
(void (thread (lambda () (let loop () (set! logged (cons (vector-ref (sync hearing) 1) logged)) (loop)))))
(define (logged? rx) (ormap (lambda (l) (regexp-match? rx l)) logged))

(define-syntax-rule (with-extension (e w file option ...) body ...)
  (let* ([e (start-extension (build-path folder file) #:name "Counter" option ...)]
         [w (open-window (column (button "Mine" #:key 'mine) (extension-view e)) #:title "Letters" #:width 400 #:height 400)])
    body ...
    (extension-stop! e)
    (window-close! w)))
(define (state e) (signal-peek (extension-state e)))
(define (shows? w s) (pair? (find-all w #:name s)))
(define-syntax-rule (soon w e) (wait-until w (lambda () e) #:what (format "~s" 'e) #:timeout 20 #:on (guard-evt (lambda () (alarm-evt (+ (current-inexact-milliseconds) 50))))))    ; the log wakes nobody
(define (press-in w name) (click! (find w #:role 'button #:name name)))

(define (all-tests)
  (test-case "it shows a view, hears what happens there, and types nothing into the application's ports"
    (with-extension (e w "counter.rkt" #:operations operations #:may 'read)
      (check-eq? (state e) 'starting)
      (soon w (shows? w "(slow title) (main)"))
      (soon w (eq? (state e) 'running))
      (press-in w "Press")
      (soon w (shows? w "Pressed 1 times"))
      (press-in w "Press")
      (soon w (shows? w "Pressed 2 times"))
      (type! (find w #:name "Name" #:role 'text-input) "Ada")
      (soon w (shows? w "Hello Ada"))
      (soon w (logged? #rx"a line for the log"))))

  (test-case "it gets what it may ask for, and is refused what the person did not allow"
    (with-extension (e w "counter.rkt" #:operations operations #:may 'read)
      (soon w (shows? w "Ask"))
      (press-in w "Ask")
      (soon w (shows? w "Letter 7 for Counter"))
      (press-in w "Act")
      (soon w (shows? w "not-allowed"))
      (check-equal? erased 0))
    (with-extension (e w "counter.rkt" #:operations operations)
      (soon w (shows? w "Act"))
      (press-in w "Act")
      (soon w (shows? w "Gone"))
      (check-equal? erased 1)))

  (test-case "it reaches no file, no network and no folder to write in"
    (define other (make-temporary-file))                     ; a file of the person's, which the extension was not given
    (define listener (tcp-listen 0 4 #t "127.0.0.1"))        ; somebody hears, so that nothing but the sandbox is in the way
    (define-values (_here port _there _theirs) (tcp-addresses listener #t))
    (with-extension (e w "counter.rkt" #:arguments (list (path->string other) (number->string port)))
      (soon w (shows? w "Escape"))
      (press-in w "Escape")
      (soon w (shows? w "refused refused"))
      ;; Where the system refuses the socket itself, as on Linux, Racket 9.3 fails with "invalid memory reference" and the extension's process ends
      ;; a moment later ("attempt to deschedule the current thread in atomic mode"). So either answer will do.
      (press-in w "Connect")
      (soon w (or (shows? w "connection refused") (eq? (state e) 'ended)))
      (check-false (tcp-accept-ready? listener))
      (check-false (file-exists? "/tmp/rally-extension-was-here")))
    (tcp-close listener))

  (test-case "a handler of its own that fails ends nothing"
    (with-extension (e w "counter.rkt")
      (soon w (shows? w "Fail"))
      (press-in w "Fail")
      (press-in w "Press")
      (soon w (shows? w "Pressed 1 times"))
      (soon w (logged? #rx"this one fails"))))

  (test-case "its command for a kind of thing says whose it is and gets the data of the one that was chosen"
    (with-extension (e w "counter.rkt" #:kinds (list (shared-kind 'client client? client-number)))
      (soon w (pair? (signal-peek (extension-commands e))))
      (define all (signal-peek (extension-commands e)))
      (check-equal? (map command-title all) '("Greet (Counter)"))         ; the application shares no secret
      (command-run-on (first all) w (list (client 12 "Ada")))
      (soon w (shows? w "greet 12"))))

  (test-case "stopped, it is gone, and nobody is told why"
    (with-extension (e w "counter.rkt" #:kinds (list (shared-kind 'client client? client-number)))
      (soon w (and (pair? (signal-peek (extension-commands e))) (shows? w "Press")))
      (extension-stop! e)
      (soon w (eq? (state e) 'ended))
      (check-false (signal-peek (extension-ending e)))
      (check-equal? (signal-peek (extension-commands e)) '())
      (press-in w "Press"))
    (with-extension (e w "counter.rkt")
      (soon w (eq? (state e) 'running))
      (extension-stop! e #:gently? #t)
      (soon w (eq? (state e) 'ended))))

  ;; ---- those that misbehave -------------------------------------------------------------------------

  (define-syntax-rule (unkind (e w way option ...) body ...)
    (with-extension (e w "unkind.rkt" #:arguments (list way) option ...) body ...))
  (define (why e) (signal-peek (extension-ending e)))

  (test-case "a view with what an extension may not have is passed over, and the last good one stays"
    (for ([way '("files" "claims" "kind" "place" "untagged" "parts" "letters")]
          [says '(#rx"can't drag files" #rx"can't present" #rx"not a kind of view" #rx"no place for a view" #rx"starts with a tag" #rx"at most 1000 parts" #rx"at most 50000 letters")])
      (unkind (e w way)
        (soon w (logged? says))
        (soon w (shows? w "Ready"))
        (press-in w "Ready")
        (soon w (shows? w "Heard")))))

  (test-case "one that hangs is said to be slow, and the window goes on"
    (unkind (e w "hang" #:patience 1)
      (soon w (shows? w "Ready"))
      (press-in w "Ready")
      (soon w (eq? (state e) 'slow))
      (press-in w "Mine")
      (extension-stop! e)
      (soon w (eq? (state e) 'ended))))

  (test-case "one that never pauses leaves the window most of the time"
    (unkind (e w "flood")
      (soon w (eq? (state e) 'running))
      ;; the middle of nine: a single one of these short loops also waits whenever the machine does something else
      (define (work)
        (list-ref (sort (for/list ([_ 9]) (define-values (_v _cpu real _gc) (time-apply (lambda () (for ([i (in-range 30000000)]) (void i))) '())) real) <) 4))
      (define flooded (work))
      (extension-stop! e)
      (soon w (eq? (state e) 'ended))
      (sleep 0.3)
      (define alone (max 1 (work)))
      (check-true (< flooded (* 3 alone)) (format "~a ms, and ~a ms without it" flooded alone))))

  (test-case "it is ended with a reason that a person can read"
    (for ([way '("crash" "leave" "memory" "title")] [says '("It did not start." "It ended by itself." #rx"memory|ended by itself" "What it sent makes no sense.")])
      (unkind (e w way #:memory-limit 400)
        (soon w (eq? (state e) 'ended))
        (check-true (if (regexp? says) (regexp-match? says (why e)) (equal? says (why e))) (format "~a: ~a" way (why e))))))

  (test-case "a line that it writes in parts is one line in the log"
    (define e (start-extension (build-path folder "unkind.rkt") #:name "Bad" #:arguments '("torn")))
    (define w (open-window (extension-view e) #:title "Letters" #:width 300 #:height 300))
    (soon w (logged? #rx"a line in three parts"))
    (extension-stop! e)
    (window-close! w))

  (test-case "what it drags is taken by its own drops, which read its tag again, and by none of the application's with the same tag"
    (define got '())
    (define (client-in ev) (define v (drag-data-value (drop-event-data ev))) (and (pair? v) (eq? (car v) 'client) v))
    (define e (start-extension (build-path folder "unkind.rkt") #:name "Bad" #:arguments '("rows")))
    (define w (open-window (column (button "Bin" #:drop (drop-target #:over (lambda (ev) (and (client-in ev) (drop-event-action ev))) #:on-drop (lambda (ev _a) (set! got (client-in ev)))))
                                   (extension-view e #:height 200))
                           #:title "Letters" #:width 300 #:height 300))
    (soon w (shows? w "Mine"))
    (drag! (find w #:name "Mine") (find w #:name "Bin"))
    (check-equal? got '())
    (drag! (find w #:name "Mine") (find w #:name "Mine"))
    (soon w (logged? #rx"dropped value [(]client 1[)]"))
    (extension-stop! e)
    (window-close! w))

  (test-case "a question follows what the person did, or waits"
    (define asked 0)
    (define question (door-operation (door-tool "question" 'ask #:description "Asks") (lambda (_i _c) (set! asked (add1 asked)) "no")))
    (unkind (e w "nag" #:operations (list question))
      (soon w (logged? #rx"too-soon"))
      (check-equal? asked 1)
      (press-in w "Ready")
      (soon w (= asked 2))
      (set! logged '())
      (soon w (logged? #rx"too-soon"))
      (check-equal? asked 2)))

  (test-case "one that takes nothing in ends before it fills the memory"
    (define long (door-operation (door-tool "long" 'read #:description "Long") (lambda (_i _c) (make-string 7000000 #\x))))
    (with-extension (e w "deaf.rkt" #:operations (list long))
      (soon w (eq? (state e) 'ended))
      (check-equal? (why e) "It did not take what it was sent.")))

  (test-case "what it writes for the log costs the application little"
    (unkind (e w "errors")
      (soon w (logged? #rx"AAAA"))
      (define before (current-process-milliseconds))
      (sleep 1)
      (check-true (< (- (current-process-milliseconds) before) 500) (format "~a ms of a second" (- (current-process-milliseconds) before)))))

  (test-case "ended, a view of it that still stands takes nothing"
    (with-extension (e w "counter.rkt")
      (soon w (shows? w "Press"))
      (define (states name) (accessibility-node-states (handle-node (find w #:role 'button #:name name))))
      (check-false (memq 'disabled (states "Press")))
      (extension-stop! e)
      (soon w (memq 'disabled (states "Press")))
      (check-false (memq 'disabled (states "Mine")))))

  (test-case "eight requests are open at a time"
    (unkind (e w "questions" #:operations operations)
      (soon w (logged? #rx"busy"))
      (for ([_ 8]) (semaphore-post slow)))))

;; ---- the wire, and what needs no sandbox ---------------------------------------------------------------

(test-case "a name and a command's title are one line that looks like what it is"
  (for ([good '("Letters" "Brief schreiben…" "ΑΒΓ-2" "書く" "Café" "Ada's tool")]) (check-true (extension-title? good) good))
  (for ([bad (list "A” by Notes. Turn on “B" "say \"hi\"" "«A»" "A’’" "" " a" "a " "a  b" "a\nb" "a\u202Eb" "a\u200Bb" "a\u3164" "a\u2800b" "a\u00A0b" "Delete (Letters)" (make-string 61 #\a) "a\u0301\u0301\u0301" 'a)])
    (check-false (extension-title? bad) (format "~s" bad)))
  (check-exn exn:fail:contract? (lambda () (start-extension (build-path folder "counter.rkt") #:name "a\nb"))))

(test-case "a message says what was sent, and one that is spoiled says so and nothing else"
  (define v (column/data #:gap 8 (button/data "Go" #:action 'go) (list/data (list (item 1 "é" #:cells '("a" "b"))) #:key 'l)))
  (for ([x (list v (view-event 'a 1/3 -1.5) '(1 (2 . #t) #()) (hash "a" (void)) (hasheq 'a #\z) (string->path "a") #"x" '#:k)])
    (check-equal? (read-value (open-input-bytes (value->message x))) x))
  (for ([bad (list (expt 10 40) car (box 1) 1+2i)]) (check-exn #rx"can't send" (lambda () (value->message bad))))
  (define m (value->message v))
  (for ([i 3000])
    (define c (bytes-copy m))
    (for ([_ 3]) (bytes-set! c (+ 4 (random (- (bytes-length c) 4))) (random 256)))
    (with-handlers ([exn:fail? (lambda (e) (check-regexp-match #rx"^extension: " (exn-message e)))]) (void (read-value (open-input-bytes c)))))
  (define (of . parts) (define b (apply bytes-append parts)) (open-input-bytes (bytes-append (integer->integer-bytes (bytes-length b) 4 #f #t) b)))
  (check-exn #rx"ends in the middle" (lambda () (read-value (of #"\r" (integer->integer-bytes 4000000000 4 #f #t)))) "it makes no room for what can't be there")
  (check-exn #rx"deep" (lambda () (read-value (of (make-bytes 500 14)))))
  (check-exn #rx"more than" (lambda () (read-value (of #"\r" (integer->integer-bytes 600000 4 #f #t) (make-bytes 600000 0)))))
  (check-exn #rx"too long" (lambda () (read-value (open-input-bytes (integer->integer-bytes 100000000 4 #f #t))))))

(test-case "an extension that was changed is another one"
  (define dir (make-temporary-directory))
  (define (put! name s) (display-to-file s (build-path dir name) #:exists 'truncate))
  (put! "a.rkt" "1") (put! "b.rkt" "2")
  (define was (extension-digest dir))
  (check-equal? (extension-digest dir) was)
  (put! "b.rkt" "3")
  (check-not-equal? (extension-digest dir) was)
  (put! "b.rkt" "2")
  (check-equal? (extension-digest dir) was)
  (rename-file-or-directory (build-path dir "b.rkt") (build-path dir "c.rkt"))
  (check-not-equal? (extension-digest dir) was))

(if problem
    (test-case "where there is no sandbox, none is started" (check-exn #rx"start-extension" (lambda () (start-extension (build-path folder "counter.rkt") #:name "Counter"))))
    (all-tests))
