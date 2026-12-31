#lang racket/base
;; A door that asks the person who comes in (open-door's #:ask, rally #441): what is asked, what the answers allow, who is told to be in;
;; and what a client may only read (door-read-only). The host turns on this thread.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/string
         "../rally/main.rkt" "../rally/test.rkt" "../rally/door.rkt" "../rally/door-client.rkt" (only-in "../rally/private/base/door-link.rkt" current-passes) json racket/tcp)

(define dir (make-temporary-file "rally-doors-~a" 'directory))
(define presses 0)
(define (pressed!) (set! presses (add1 presses)))
(define window (open-window (column (button "Go" #:action pressed!)
                                    (door-read-only (column (button "Inside" #:action pressed!) (text-field "typed" #:name "Line")))
                                    (text-field "free" #:name "Open") (button "Paste" #:action (findf (lambda (a) (and (action? a) (eq? (action-id a) 'paste))) (edit-entries))))
                            #:title "Asks" #:width 300 #:height 200))
(for ([_ 5]) (run-host-step!))

(define (turn-until* done?) (unless (done?) (run-host-step!) (sleep 0.005) (turn-until* done?)))
(define (turn-until thunk) (let loop ([n 0]) (define v (thunk)) (cond [v v] [(> n 20000) (error "nothing came")] [else (run-host-step!) (sleep 0.0005) (loop (add1 n))])))
;; What thunk gives on another thread, a raise as its exception; the host turns meanwhile
(define (start-outside thunk)
  (define done (make-channel))
  (thread (lambda () (channel-put done (with-handlers ([exn:fail? values]) (box (thunk))))))
  (lambda () (define v (turn-until (lambda () (sync/timeout 0 done)))) (if (exn? v) (raise v) (unbox v))))
(define-syntax-rule (outside e) ((start-outside (lambda () e))))

;; asked: (name . answer), the newest first
(define asked '())
(define (ask name answer) (set! asked (cons (cons name answer) asked)))
(define (next-question) (turn-until (lambda () (and (pair? asked) (begin0 (car asked) (set! asked (cdr asked)))))))
(define (refused? thunk) (with-handlers ([exn:fail:door? (lambda (e) (exn:fail:door-code e))]) (thunk) #f))
(define-syntax-rule (with-asking-door d e ...)
  (let ([d (open-door (list window) #:name "Asks" #:window-access 'act #:directory dir #:ask ask)]) e ... (door-close! d) (set! asked '())))
(define (connect name) (door-connect "Asks" #:directory dir #:as name))

(test-case "the person is asked about each client, and the answer says what the client may"
  (with-asking-door d
    (define coming (start-outside (lambda () (connect "Claude Code"))))
    (define q (next-question))
    (check-equal? (car q) "Claude Code")
    (check-equal? (signal-peek (door-clients d)) '())
    ((cdr q) 'act)
    ((cdr q) 'refuse)     ; the first answer counts
    (define c (coming))
    (turn-until (lambda () (equal? (signal-peek (door-clients d)) '("Claude Code"))))
    (outside (door-act! c 1 (door-find c 1 #:name "Go") 'press))
    (check-equal? presses 1)
    (define reading (start-outside (lambda () (connect "Reader"))))
    ((cdr (next-question)) 'read)
    (define r (reading))
    (define go (outside (door-find r 1 #:name "Go")))
    (check-equal? (hash-ref go 'actions) '())
    (check-equal? (refused? (lambda () (outside (door-act! r 1 go 'press)))) "not-allowed")
    (check-equal? presses 1)
    (turn-until (lambda () (equal? (signal-peek (door-clients d)) '("Claude Code" "Reader"))))
    (for-each door-disconnect! (list c r))
    (turn-until (lambda () (null? (signal-peek (door-clients d)))))))

(test-case "the answer to a door's question is for one client"
  ;; another process has a table of its own
  (define (elsewhere) (box (hash)))
  (define (actions c) (hash-ref (outside (door-find c 1 #:name "Go")) 'actions))
  (with-asking-door d
    (define coming (start-outside (lambda () (connect "Helper"))))
    ((cdr (next-question)) 'act)
    (define c (coming))
    (define second-client (elsewhere))
    (define other (parameterize ([current-passes second-client]) (start-outside (lambda () (connect "Helper")))))
    (define q (next-question))
    (check-equal? (car q) "Helper")
    ((cdr q) 'read)
    (define r (other))
    (check-equal? (actions r) '())
    ;; each comes again without a question, as what it was let in to be
    (define again (outside (connect "Helper")))
    (define reading (parameterize ([current-passes second-client]) (outside (connect "Helper"))))
    (check-equal? asked '())
    (check-not-equal? (actions again) '())
    (check-equal? (actions reading) '())
    ;; under another name it is asked about, and what this door did not give counts for nothing
    (define renamed (start-outside (lambda () (refused? (lambda () (connect "Other"))))))
    (check-equal? (car (next-question)) "Other")
    (void renamed)
    (for-each door-disconnect! (list c r again reading))))

(test-case "connections that one client makes at once lead to one question"
  (with-asking-door d
    (define coming (for/list ([_ 3]) (start-outside (lambda () (connect "Many")))))
    (define q (next-question))
    (for ([_ 200]) (run-host-step!))
    (check-equal? asked '())
    ((cdr q) 'act)
    (define cs (for/list ([c (in-list coming)]) (c)))
    (check-equal? asked '())
    (for-each door-disconnect! cs)))

;; a door closes a connection that says nothing for five seconds
(test-case "connections made at once wait together for a person who takes a while"
  (with-asking-door d
    (define coming (for/list ([_ 2]) (start-outside (lambda () (connect "Patient")))))
    (define q (next-question))
    (define until (+ 6000 (current-inexact-milliseconds)))
    (turn-until* (lambda () (> (current-inexact-milliseconds) until)))
    ((cdr q) 'act)
    (define cs (for/list ([c (in-list coming)]) (c)))
    (check-equal? asked '())
    (for-each door-disconnect! cs)))

(test-case "a connection that was given up while the person had not answered holds no other back"
  (with-asking-door d
    (define given-up (thread (lambda () (connect "Hasty"))))
    (define q (next-question))
    (kill-thread given-up)
    (define coming (start-outside (lambda () (connect "Hasty"))))
    ((cdr q) 'read)     ; the door asks one question at a time, and that one is still on screen
    ((cdr (next-question)) 'act)
    (door-disconnect! (coming))))

(test-case "what listens at another port gets no pass, also when a file says the door's token"
  (with-asking-door d
    (define coming (start-outside (lambda () (connect "Careful"))))
    ((cdr (next-question)) 'act)
    (define c (coming))
    (define elsewhere (make-temporary-file "rally-doors-~a" 'directory))
    (define listener (tcp-listen 0 4 #t "127.0.0.1"))
    (define-values (_here port _there _at) (tcp-addresses listener #t))
    (define said (call-with-input-file (door-file d) read-json))
    (define-values (_base name _dir?) (split-path (door-file d)))
    (call-with-output-file (build-path elsewhere name) (lambda (out) (write-json (hash-set said 'port port) out)))
    (define heard (start-outside (lambda () (define-values (in out) (tcp-accept listener)) (begin0 (read-json in) (close-input-port in) (close-output-port out)))))
    (define trying (start-outside (lambda () (refused? (lambda () (door-connect #f #:directory elsewhere #:as "Careful"))))))
    (define hello (heard))
    (check-equal? (hash-ref hello 'client) "Careful")
    (check-false (hash-ref hello 'pass #f))
    (check-not-false (trying))
    (tcp-close listener)
    (door-disconnect! c)))

(test-case "a pass of another door, or a made up one, is as none"
  (with-asking-door d
    (define file (door-file d))
    (define token (hash-ref (call-with-input-file file read-json) 'token))
    (define (hello . more)
      (define-values (in out) (tcp-connect "127.0.0.1" (door-port d)))
      (write-json (apply hasheq 'id 1 'op "hello" 'version 1 'token token 'client "Raw" more) out) (newline out) (flush-output out)
      (begin0 (read-json in) (close-input-port in) (close-output-port out)))
    (for ([pass (list (make-string 64 #\0) 7 '())])
      (define coming (start-outside (lambda () (hello 'pass pass))))
      ((cdr (next-question)) 'read)
      (define said (coming))
      (check-true (hash-ref said 'ok))
      (check-equal? (string-length (hash-ref said 'pass)) 64)
      (define again (outside (hello 'pass (hash-ref said 'pass))))
      (check-equal? (hash-ref again 'can) '("read"))
      (check-equal? asked '()))))

(test-case "a refused client stays refused, and after three the door asks no more"
  (with-asking-door d
    (for ([name '("a" "b" "c")])
      (define coming (start-outside (lambda () (refused? (lambda () (connect name))))))
      ((cdr (next-question)) 'refuse)
      (check-equal? (coming) "refused"))
    (check-equal? (outside (refused? (lambda () (connect "a")))) "refused")
    (check-equal? (outside (refused? (lambda () (connect "d")))) "refused")
    (check-equal? asked '())
    (check-equal? (signal-peek (door-clients d)) '())))

(test-case "a name is cleaned before the person sees it"
  (with-asking-door d
    (for ([said (list "  Evil\n\nAllow  " "\u202Etxt\u200B" "\u3164\u2800\u115F" "Cla\u034Fude\u3164" "Asks\u201D itself. \u201CPress\" \u300CAllow\u300D" "" #f (make-string 500 #\w))]
          [shown (list "Evil Allow" "txt" "a program that gives no name" "Claude" "Asks' itself. 'Press' 'Allow'" "a program that gives no name" "a program that gives no name" (string-append (make-string 59 #\w) "…"))])
      (define coming (start-outside (lambda () (refused? (lambda () (connect said))))))
      (define q (next-question))
      (check-equal? (car q) shown)
      ((cdr q) 'read)
      (check-false (coming)))))

(test-case "one that has no token is not asked about, and an ask that raises refuses"
  (define d (open-door (list window) #:name "Raises" #:window-access 'act #:directory dir #:ask (lambda (_name _answer) (error "oops"))))
  (check-equal? (outside (refused? (lambda () (door-connect "Raises" #:directory dir)))) "refused")
  (door-close! d))

(test-case "what is marked is read, and nothing is done in it"
  (define d (open-door (list window) #:name "Marks" #:window-access 'act #:directory dir))
  (define c (outside (door-connect "Marks" #:directory dir)))
  (define inside (outside (door-find c 1 #:name "Inside")))
  (check-equal? (hash-ref inside 'actions) '())
  (check-equal? (outside (door-text c 1 (door-find c 1 #:name "Line"))) "typed")
  (check-equal? (hash-ref (hash-ref (outside (door-request c "tree" (hasheq 'window 1 'node (hash-ref inside 'id)))) 'root) 'actions) '())
  (define before presses)
  (for ([action '(press focus)])
    (check-equal? (refused? (lambda () (outside (door-act! c 1 inside action)))) "not-allowed"))
  (check-equal? (refused? (lambda () (outside (door-act! c 1 (door-find c 1 #:name "Line") 'set-value "x")))) "not-allowed")
  (check-equal? presses before)
  (check-not-false (member "press" (hash-ref (outside (door-find c 1 #:name "Go")) 'actions)))
  (door-disconnect! c)
  (door-close! d))

(test-case "a menu over what is marked is read only too, and so is a command that would edit there (#526)"
  (define d (open-door (list window) #:name "Menus" #:window-access 'act #:directory dir))
  (define c (outside (door-connect "Menus" #:directory dir)))
  (define line (find window #:name "Line"))
  (define (settle) (for ([_ 5]) (run-host-step!)))
  (define (line-text) (outside (door-text c 1 (door-find c 1 #:name "Line"))))
  (set-clipboard-text! "pasted")
  (click! line #:button 'right) (settle)
  (define item (outside (door-find c 1 #:name "Paste" #:role 'menu-item)))
  (check-equal? (hash-ref item 'actions) '())
  (check-equal? (refused? (lambda () (outside (door-act! c 1 item 'press)))) "not-allowed")
  (press! window 'escape) (settle)
  ;; the focus is in the marked field: a button of the window's own that pastes there
  (check-equal? (refused? (lambda () (outside (door-act! c 1 (door-find c 1 #:name "Paste") 'press)))) "not-allowed")
  (settle)
  (check-equal? (line-text) "typed")
  ;; the person still can, and a client can where nothing is marked
  (press! window '(meta #\v)) (settle)
  (check-regexp-match #rx"pasted" (line-text))
  (click! (find window #:name "Open")) (settle)
  (outside (door-act! c 1 (door-find c 1 #:name "Paste") 'press)) (settle)
  (check-regexp-match #rx"pasted" (outside (door-text c 1 (door-find c 1 #:name "Open"))))
  (click! (find window #:name "Open") #:button 'right) (settle)
  (check-not-false (member "press" (hash-ref (outside (door-find c 1 #:name "Paste" #:role 'menu-item)) 'actions)))
  (press! window 'escape) (settle)
  (door-disconnect! c)
  (door-close! d))

;; A client on a thread and under a custodian of its own: closing that is what the client's end looks like to the door
(define (client-of name)
  (define own (make-custodian))
  (parameterize ([current-custodian own]) (thread (lambda () (with-handlers ([exn:fail? void]) (connect name) (sync never-evt)))))
  (lambda () (custodian-shutdown-all own)))

(test-case "a door that clients leave before an answer, one after the other, asks no more; an answer begins the count anew"
  (define gone #f)
  (define shown '())      ; when each question came
  (define d (open-door (list window) #:name "Asks" #:window-access 'act #:directory dir
                       #:ask (lambda (name answer gone?) (set! gone gone?) (set! shown (cons (current-inexact-monotonic-milliseconds) shown)) (ask name answer))))
  (define (leave-one!)
    (define leave! (client-of "Restless"))
    (next-question)
    (leave!)
    (turn-until (lambda () (signal-peek gone))))
  (for ([_ 9]) (leave-one!))
  (check-true (for/and ([later shown] [earlier (cdr shown)]) (>= (- later earlier) 490)) "there is a pause between two")
  (define coming (start-outside (lambda () (connect "Friend"))))
  ((cdr (next-question)) 'read)
  (define friend (coming))
  (for ([_ 10]) (leave-one!))
  (check-equal? (outside (refused? (lambda () (connect "Restless")))) "refused")
  (check-equal? asked '())
  ;; who was let in comes in again
  (door-disconnect! (outside (connect "Friend")))
  (door-disconnect! friend)
  (door-close! d))

(test-case "an ask that takes a signal hears that the client went, and the next client is asked about at once (#650)"
  (define gones '())
  (define d (open-door (list window) #:name "Asks" #:window-access 'act #:directory dir #:ask (lambda (name answer gone?) (set! gones (cons gone? gones)) (ask name answer))))
  ;; more often than the door takes a no
  (for ([_ 4])
    (define leave! (client-of "Hasty"))
    (define q (next-question))
    (check-equal? (signal-peek (car gones)) #f)
    (leave!)
    (turn-until (lambda () (signal-peek (car gones))))
    ((cdr q) 'act))      ; too late: it lets nobody in
  (define waiting (start-outside (lambda () (connect "Hasty"))))
  ((cdr (next-question)) 'read)
  (define c (waiting))
  (check-equal? (hash-ref (outside (door-find c 1 #:name "Go")) 'actions) '())
  (check-equal? (signal-peek (car gones)) #f "one that was answered did not go")
  (door-disconnect! c)
  ;; the door's own end takes the question away too
  (define _leave! (client-of "Late"))
  (next-question)
  (door-close! d)
  (turn-until (lambda () (signal-peek (car gones))))
  (set! asked '()))

(test-case "a client that goes while it waits for its turn to be asked about is not asked about (#650)"
  (with-asking-door d
    (define coming (start-outside (lambda () (connect "First"))))
    (define q (next-question))
    (define leave! (client-of "Second"))
    (for ([_ 200]) (run-host-step!) (sleep 0.0005))
    (leave!)
    (for ([_ 200]) (run-host-step!) (sleep 0.0005))
    ((cdr q) 'act)
    (define c (coming))
    (for ([_ 200]) (run-host-step!) (sleep 0.0005))
    (check-equal? asked '())
    (door-disconnect! c)))
