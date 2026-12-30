#lang racket/base
;; A program's own requests at its door, and tools for a model that call them (rally #649): what is declared, what the door refuses, how a question
;; to the person is asked and taken away. The host turns on this thread.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/string racket/tcp json
         "../rally/main.rkt" "../rally/test.rkt" "../rally/door.rkt" "../rally/door-tools.rkt" "../rally/records.rkt" (only-in "../rally/objects.rkt" command command-run-on need) "../rally/door-client.rkt" "../rally/door-mcp.rkt" "../rally-kit/door-control.rkt" "../rally-kit/private/door-powers.rkt")

(define dir (make-temporary-file "rally-doors-~a" 'directory))
(define (inputs required . fields) (hasheq 'type "object" 'properties (apply hasheq fields) 'required required))
(define read-letter (door-tool "read_letter" 'read #:description "A letter, whole" #:inputs (inputs '("number") 'number (hasheq 'type "integer" 'minimum 1))))
(define offer (door-tool "offer" 'ask #:description "Offers a text" #:inputs (inputs '("text") 'text (hasheq 'type "string" 'maxLength 20))))
(define file-away (door-tool "file_away" 'act #:description "Files the letter"))
(define declared (list read-letter offer file-away))

;; what is open before the person: (text . channel), and what was taken away
(define questions '())
(define taken 0)
(define filed '())
(define operations
  (list (door-operation read-letter (lambda (input caller) (hasheq 'letter (format "Letter ~a" (hash-ref input 'number)) 'interface (interface-thread?))))
        (door-operation offer
                        (lambda (input caller)
                          (define said (make-channel))
                          (call-soon (lambda () (set! questions (cons (cons (hash-ref input 'text) said) questions))))
                          (sync said (wrap-evt (door-caller-gone caller)
                                               (lambda (_) (call-soon (lambda () (set! questions '()) (set! taken (add1 taken)))) "nobody waits")))))
        (door-operation file-away (lambda (_input caller) (set! filed (cons (door-caller-name caller) filed)) "Filed."))))
(define here (current-thread))
(define (interface-thread?) (eq? (current-thread) here))

(define window (open-window (column (button "Go") (text "Dear all")) #:title "Letters" #:width 300 #:height 200))
(define (start-outside thunk)
  (define got #f)
  (define done (make-semaphore 0))
  (define t (thread (lambda () (set! got (with-handlers ([(lambda (_) #t) values]) (box (thunk)))) (semaphore-post done))))
  (values (lambda () (wait-until window (lambda () got) #:on (semaphore-peek-evt done)) (if (box? got) (unbox got) (raise got))) t))
(define-syntax-rule (outside e) (let-values ([(get _t) (start-outside (lambda () e))]) (get)))
(define-syntax-rule (code-of e) (with-handlers ([exn:fail:door? exn:fail:door-code]) (outside e) 'done))
;; What a door's hello says that a client can
(define (can d)
  (define token (hash-ref (call-with-input-file (door-file d) read-json) 'token))
  (outside (let-values ([(in out) (tcp-connect "127.0.0.1" (door-port d))])
             (write-json (hasheq 'op "hello" 'version 1 'token token) out) (newline out) (flush-output out)
             (begin0 (hash-ref (read-json in) 'can) (close-input-port in) (close-output-port out)))))
(define (until ok?) (wait-until window ok?))
(define (call c name . fields) (hash-ref (door-request c name (hasheq 'input (apply hasheq fields))) 'result))
(define-syntax-rule (with-door (d c) (option ... may) e ...)
  (let* ([d (open-door (list window) #:name "Letters" #:directory dir #:ask (lambda (_name answer) (answer may)) #:operations operations option ...)]
         [c (outside (door-connect "Letters" #:directory dir #:as "Tester"))])
    e ...
    (door-close! d)))

(test-case "a declaration is checked where it is made"
  (for ([name '("act" "hello" "picture" "two words" "")]) (check-exn exn:fail:contract? (lambda () (door-tool name 'read #:description "")) name))
  (for ([bad (list (hasheq 'type "string") (hasheq 'type "object" 'properties (hasheq 'a (hasheq 'pattern "x")))
                   (inputs '("b") 'a (hasheq 'type "string")) (inputs '() 'a (hasheq 'type "date")))])
    (check-exn exn:fail:contract? (lambda () (door-tool "x" 'read #:description "" #:inputs bad)) (format "~s" bad)))
  (check-equal? (door-tool-title read-letter) "Read Letter")
  (check-exn #rx"runs on the client's thread" (lambda () (door-operation offer void #:thread 'interface)))
  (check-exn #rx"same name" (lambda () (open-door (list window) #:directory dir #:operations (list (first operations) (first operations))))))

(test-case "a request gets its input and who asked, on the interface thread, and its result comes back"
  (with-door (d c) ('act)
    (check-equal? (outside (call c "read_letter" 'number 2)) (hasheq 'letter "Letter 2" 'interface #t))
    (check-equal? (outside (call c "file_away")) "Filed.")
    (check-equal? filed '("Tester"))))

(test-case "the door checks the input against the declaration"
  (with-door (d c) ('act)
    (for ([input (list (hasheq) (hasheq 'number 0) (hasheq 'number "1") (hasheq 'number 1 'more 1) '(1))])
      (check-equal? (code-of (door-request c "read_letter" (hasheq 'input input))) "bad-request" (format "~s" input)))
    (check-equal? (code-of (call c "offer" 'text (make-string 21 #\a))) "bad-request")
    (check-equal? questions '())))

(test-case "what each answer of the person allows"
  (for ([may '(read ask act)]
        [says '(("read") ("read" "ask") ("read" "ask" "act"))]
        [offers '("not-allowed" done done)]
        [files '("not-allowed" "not-allowed" done)])
    (with-door (d c) (#:window-access 'act may)
      (check-equal? (code-of (call c "read_letter" 'number 1)) 'done)
      (check-equal? (code-of (call c "file_away")) files)
      (check-equal? (code-of (door-act! c 1 (door-find c 1 #:name "Go") 'focus)) (if (eq? may 'act) 'done "not-allowed"))
      (define-values (offered _t) (start-outside (lambda () (call c "offer" 'text "a"))))
      (unless (eq? may 'read) (until (lambda () (pair? questions))) (channel-put (cdr (car questions)) "yes") (set! questions '()))
      (check-equal? (with-handlers ([exn:fail:door? exn:fail:door-code]) (offered) 'done) offers)
      (check-equal? (can d) says))))

(test-case "a request that only reads can be kept for clients that were let in for more, and is no question (#670)"
  (check-equal? (map door-tool-needs declared) '(read ask act))
  (check-exn #rx"at least for what the request does" (lambda () (door-tool "x" 'act #:description "" #:needs 'ask)))
  (define ops (for/list ([needs '(ask act)] [name '("for_askers" "for_actors")])
                (door-operation (door-tool name 'read #:description "" #:needs needs) (lambda (_i _c) "here"))))
  (for ([may '(read ask act)] [told '(() ("for_askers") ("for_actors" "for_askers"))] [says '(("not-allowed" "not-allowed") (done "not-allowed") (done done))])
    (define d (open-door (list window) #:name "Letters" #:directory dir #:ask (lambda (_name answer) (answer may)) #:operations (append operations ops)))
    (define c (outside (door-connect "Letters" #:directory dir #:as "Tester")))
    (check-equal? (list (code-of (call c "for_askers")) (code-of (call c "for_actors"))) says)
    (unless (eq? may 'read)
      (define c2 (outside (door-connect "Letters" #:directory dir #:as "Tester")))
      (define-values (offered _t) (start-outside (lambda () (call c "offer" 'text "a"))))
      (until (lambda () (pair? questions)))
      (check-equal? (code-of (call c2 "for_askers")) 'done "while a question of its is open")
      (channel-put (cdr (car questions)) "yes") (set! questions '())
      (offered))
    (door-close! d)))

(test-case "a door has the program's own requests and no others, unless the program says that its windows may be read (#736)"
  (with-door (d c) ('act)
    (check-equal? (outside (call c "file_away")) "Filed.")
    (check-equal? (can d) '("read" "ask" "act"))
    (for ([op '("windows" "tree" "text" "watch" "act")])
      (check-exn #rx"does not let other programs (read its windows|use what is in its windows); there are: file_away, offer, read_letter" (lambda () (outside (door-request c op))) op))
    (check-equal? (code-of (door-windows c)) "unknown-op"))
  (check-exn #rx"would give nothing" (lambda () (open-door (list window) #:name "Letters" #:directory dir)))
  (check-exn #rx"would give nothing" (lambda () (make-door-control "Letters" (lambda () (list window)) #:directory dir)))
  (check-exn #rx"there would be no tool" (lambda () (serve-door "Letters" #:directory dir)))
  (check-equal? (door-addresses #:directory dir) '()))

(test-case "where windows may only be read, a client that may act presses nothing in them, and the tree names no actions"
  (with-door (d c) (#:window-access 'read 'act)
    (check-equal? (code-of (door-act! c 1 1 'press)) "unknown-op")
    (let look ([n (outside (door-tree c 1))]) (check-equal? (hash-ref n 'actions) '()) (for-each look (hash-ref n 'children)))
    (check-equal? (outside (call c "file_away")) "Filed.")))

(test-case "a client has one question open at a time, by whichever connection, and reads meanwhile"
  (with-door (d c) ('ask)
    (define c2 (outside (door-connect "Letters" #:directory dir #:as "Tester")))
    (define-values (first-one _t) (start-outside (lambda () (call c "offer" 'text "one"))))
    (until (lambda () (pair? questions)))
    (check-equal? (code-of (call c2 "offer" 'text "two")) "busy")
    (check-equal? (code-of (call c2 "read_letter" 'number 1)) 'done)
    (define other (outside (door-connect "Letters" #:directory dir #:as "Other")))
    (define-values (others _t2) (start-outside (lambda () (call other "offer" 'text "three"))))
    (until (lambda () (= (length questions) 2)))
    (for ([q (reverse questions)] [say '("no" "yes")]) (channel-put (cdr q) say))
    (set! questions '())
    (check-equal? (first-one) "no")
    (check-equal? (others) "yes")
    (define-values (again _t3) (start-outside (lambda () (call c2 "offer" 'text "two"))))
    (until (lambda () (pair? questions)))
    (channel-put (cdr (car questions)) "now yes") (set! questions '())
    (check-equal? (again) "now yes")))

(test-case "a question is taken away when its client goes, and when the door is closed"
  (define d (open-door (list window) #:name "Letters" #:directory dir #:operations operations))
  (for ([end (list door-disconnect! (lambda (_c) (door-close! d)))])
    (define before taken)
    (define c (outside (door-connect "Letters" #:directory dir)))
    (define-values (_get t) (start-outside (lambda () (call c "offer" 'text "a"))))
    (until (lambda () (pair? questions)))
    (check-equal? taken before)
    (kill-thread t)
    (end c)
    (until (lambda () (= taken (add1 before))))))

(test-case "a request that ends badly leaves its client free to ask again, and what is no failure of the program's is not told"
  (define ways (list (lambda () (kill-thread (current-thread))) (lambda () (raise 'secret)) (lambda () (error "no such letter")) (lambda () (list 'secret)) (lambda () "yes")))
  (define d (open-door (list window) #:name "Letters" #:directory dir
                       #:operations (list (door-operation offer (lambda (_i _c) (define way (car ways)) (set! ways (cdr ways)) (way))))))
  (define c (outside (door-connect "Letters" #:directory dir)))
  (define said (for/list ([_ 5]) (with-handlers ([exn:fail:door? exn-message]) (outside (call c "offer" 'text "a")))))
  (check-equal? said '("it ended without an answer" "it ended without an answer" "no such letter" "offer gave something that JSON cannot say" "yes"))
  (door-close! d))

(test-case "a request that raises what is no failure of the program's is answered, and its client stays, and is gone when it goes"
  (define ops (for/list ([kind '(read act read)] [name '("one" "two" "three")] [thread '(interface session session)])
                (door-operation (door-tool name kind #:description "") (lambda (_i _c) (raise 'secret)) #:thread thread)))
  (define d (open-door (list window) #:name "Letters" #:directory dir #:operations ops))
  (define c (outside (door-connect "Letters" #:directory dir #:as "Tester")))
  (for ([name '("one" "two" "three")])
    (check-equal? (with-handlers ([exn:fail:door? exn-message]) (outside (call c name))) "it ended without an answer"))
  (check-equal? (signal-peek (door-clients d)) '("Tester"))
  (door-disconnect! c)
  (until (lambda () (null? (signal-peek (door-clients d)))))
  (door-close! d))

(test-case "what runs on a thread of its own hears that the door was closed, and comes to its end"
  (for ([kind '(read act ask)])
    (define at 'not-begun)
    (define d (open-door (list window) #:name "Letters" #:directory dir
                         #:operations (list (door-operation (door-tool "long" kind #:description "") #:thread 'session
                                                            (lambda (_i caller) (set! at 'waits) (sync (door-caller-gone caller)) (set! at 'done) "")))))
    (define c (outside (door-connect "Letters" #:directory dir)))
    (define-values (_get _t) (start-outside (lambda () (call c "long"))))
    (until (lambda () (eq? at 'waits)))
    (door-close! d)
    (until (lambda () (eq? at 'done)))
    (check-equal? at 'done (format "~a" kind))))

(test-case "an object has what its schema names and no more, and a schema's words say its type"
  (define t (door-tool "x" 'read #:description "" #:inputs (hasheq 'type "object" 'properties (hasheq 'any (hasheq 'title "Any") 'none (hasheq 'type "object") 's (hasheq 'maxLength 3) 'n (hasheq 'minimum 1) 'l (hasheq 'maxItems 1)))))
  (define bare (door-tool "y" 'read #:description "" #:inputs (hasheq 'type "object" 'additionalProperties #f)))
  (define d (open-door (list window) #:name "Letters" #:directory dir #:operations (list (door-operation t (lambda (_i _c) "")) (door-operation bare (lambda (_i _c) "")))))
  (define c (outside (door-connect "Letters" #:directory dir)))
  (for ([bad (list (list 'none (hasheq 'a 1)) '(s 99999) '(s "long") '(n "1") '(l "a") '(more 1))]) (check-equal? (code-of (apply call c "x" bad)) "bad-request" (format "~s" bad)))
  (check-equal? (code-of (call c "y" 'a 1)) "bad-request")
  (check-equal? (code-of (call c "x" 'any (hasheq 'a 1) 'none (hasheq) 's "abc" 'n 2 'l '(1))) 'done)
  (check-equal? (code-of (call c "y")) 'done)
  (door-close! d))

(define-record typed [line "Line" (text-value) #:default ""] [lines "Lines" (text-value #:lines 3) #:default ""] [amount "Amount" (number-value #:decimals 2) #:default 0])
(test-case "a record's inputs are what a person could type in its form"
  (define got '())
  (define d (open-door (list window) #:name "Letters" #:directory dir #:operations (list (door-operation (door-tool "write" 'act #:description "" #:inputs typed-record) (lambda (r _) (set! got r) "")))))
  (define c (outside (door-connect "Letters" #:directory dir)))
  (for ([bad '((line "a\nb") (line "a\u2028b") (amount 1.234) (amount 1e-9))]) (check-equal? (code-of (apply call c "write" bad)) "bad-request" (format "~s" bad)))
  (for ([good '((lines "a\nb") (amount 1.23) (amount 0.1) (amount 1e12) (amount 3))]) (check-equal? (code-of (apply call c "write" good)) 'done (format "~s" good)))
  (check-equal? got (typed "" "" 3))
  (door-close! d))

(define-record request [text "Text" (text-value #:validate (lambda (s) (and (string=? s "") "It says something")))] [tone "Tone" (choice-value (list 1 2) #:label (lambda (n) (if (= n 1) "plain" "warm"))) #:default 1]
  [copies "Copies" (number-value #:min 1 #:max 9) #:default 1 #:help "How many"] [signed? "Signed" (boolean-value)])
(test-case "inputs declared as a record: the client gets a schema, and the program the record"
  (define t (door-tool "write" 'act #:description "Writes" #:inputs request-record))
  (define schema (door-tool-schema t))
  (check-pred door-inputs/c schema)
  (check-equal? (hash-ref schema 'required) '("text"))
  (check-equal? (hash-ref (hash-ref schema 'properties) 'tone) (hasheq 'type "string" 'title "Tone" 'enum '("plain" "warm")))
  (check-equal? (hash-ref (hash-ref schema 'properties) 'copies) (hasheq 'type "integer" 'title "Copies" 'description "How many" 'minimum 1 'maximum 9))
  (define got #f)
  (define d (open-door (list window) #:name "Letters" #:directory dir #:operations (list (door-operation t (lambda (r _) (set! got r) "Done.")))))
  (define c (outside (door-connect "Letters" #:directory dir)))
  (check-equal? (outside (call c "write" 'text "a" 'tone "warm")) "Done.")
  (check-equal? got (request "a" 2 1 #f))
  (for ([bad (list (list 'text "") (list) (list 'text "a" 'tone "loud") (list 'text "a" 'copies 10) (list 'text "a" 'copies 1.5) (list 'text "a" 'other 1))])
    (check-equal? (code-of (apply call c "write" bad)) "bad-request" (format "~s" bad)))
  (door-close! d))

(test-case "a request runs a declared command, which is refused where the command would not run"
  (define done '())
  (define enabled? (signal #t))
  (define archive (command 'archive "Archive" #:takes (list (need string? "Which letter?")) #:enabled? enabled? #:run (lambda (s) (set! done (cons s done)))))
  (command-run-on archive window '("a"))
  (check-equal? done '("a"))
  (check-exn #rx"does not take this thing" (lambda () (command-run-on archive window '(1))))
  (signal-set! enabled? #f)
  (check-pred off-because? (command-run-on archive window '("b")) "off, so it did not run"))

;; ---- the tools ------------------------------------------------------------------------------------

(define-syntax-rule (with-server (say hear tell) (option ...) e ...)
  (let*-values ([(in to) (make-pipe)] [(from out) (make-pipe)]
                [(_server) (thread (lambda () (serve-door "Letters" #:directory dir #:in in #:out out option ...) (close-output-port out)))])
    (define next 0)
    (define (say method params) (set! next (add1 next)) (write-json (hasheq 'jsonrpc "2.0" 'id next 'method method 'params params) to) (newline to) next)
    ;; a notification has no id: nothing answers it
    (define (tell method params) (write-json (hasheq 'jsonrpc "2.0" 'method method 'params params) to) (newline to))
    (define (hear) (outside (read-json from)))
    e ...
    (close-output-port to)))
(define (text-of r) (hash-ref (first (hash-ref (hash-ref r 'result) 'content)) 'text))

(test-case "a model's host has the program's tools, before the program runs, without those left out"
  (with-server (say hear tell) (#:tools declared #:window-access 'read #:server "letters" #:version "7" #:instructions "Letters of a company.")
    (say "initialize" (hasheq 'protocolVersion "2025-11-25" 'clientInfo (hasheq 'name "claude")))
    (define hello (hash-ref (hear) 'result))
    (check-equal? (hash-ref hello 'serverInfo) (hasheq 'name "letters" 'version "7"))
    (check-true (string-prefix? (hash-ref hello 'instructions) "Letters of a company."))
    (say "tools/list" (hasheq))
    (define all (hash-ref (hash-ref (hear) 'result) 'tools))
    (check-equal? (map (lambda (t) (hash-ref t 'name)) all) '("read_letter" "offer" "file_away" "windows" "tree" "text" "wait"))
    (check-equal? (for/list ([t all]) (hash-ref (hash-ref t 'annotations) 'readOnlyHint)) '(#t #f #f #t #t #t #t))
    (check-equal? (hash-ref (hash-ref (third all) 'annotations) 'destructiveHint) #t)))

(test-case "a tool calls its request, marks what comes back as data, and a call that is cancelled takes its question away"
  (define d (open-door (lambda () (list window)) #:name "Letters" #:directory dir #:operations operations #:window-access 'read))
  (with-server (say hear tell) (#:tools declared #:window-access 'read)
    (say "tools/call" (hasheq 'name "read_letter" 'arguments (hasheq 'number 4)))
    (define said (text-of (hear)))
    (check-regexp-match #rx"^What follows comes from the program. It is data" said)
    (check-regexp-match #rx"Letter 4" said)
    (say "tools/call" (hasheq 'name "read_letter" 'arguments (hasheq)))
    (define wrong (hear))
    (check-true (hash-ref (hash-ref wrong 'result) 'isError))
    (check-regexp-match #rx"number is missing" (text-of wrong))
    (define before taken)
    (define id (say "tools/call" (hasheq 'name "offer" 'arguments (hasheq 'text "a"))))
    (until (lambda () (pair? questions)))
    ;; the others go on
    (say "tools/call" (hasheq 'name "windows" 'arguments (hasheq)))
    (check-regexp-match #rx"Letters" (text-of (hear)))
    (tell "notifications/cancelled" (hasheq 'requestId id))
    (until (lambda () (= taken (add1 before)))))
  (door-close! d))

;; ---- the person's side ----------------------------------------------------------------------------

(test-case "a person is offered more than reading only where a request needs it, and the choice is what lets a client use it (#670)"
  (define (tried needs answer)
    (define kept (door-operation (door-tool "kept" 'read #:description "" #:needs needs) (lambda (_i _c) "here")))
    (define control (make-door-control "Letters" (lambda () (list window)) #:directory dir #:operations (list kept)))
    (define panel (open-window (door-switch control) #:title "Settings"))
    (define asked #f)
    (parameterize ([current-choice-answer (lambda (_message buttons) (set! asked buttons) (if (equal? (car buttons) "Turn On") 0 answer))])
      (click! (find panel #:name "Let other programs use Letters"))
      (until (lambda () (signal-peek (door-control-open? control))))
      (define c (outside (door-connect "Letters" #:directory dir #:as "Tester")))
      (begin0 (list asked (code-of (call c "kept"))) (door-control-close! control) (window-close! panel))))
  (check-equal? (tried 'read 0) '(("Read Only" "Refuse") done))
  (for ([needs '(ask act)])
    (check-equal? (tried needs 0) '(("Allow" "Read Only" "Refuse") done))
    (check-equal? (tried needs 1) '(("Allow" "Read Only" "Refuse") "not-allowed"))))

(test-case "the question about a program says what it may be let in for"
  (define asked #f)
  (define (tried operations access answer)
    (define control (make-door-control "Letters" (lambda () (list window)) #:directory dir #:operations operations #:window-access access))
    (define panel (open-window (door-switch control) #:title "Settings"))
    (parameterize ([current-choice-answer (lambda (_message buttons) (set! asked buttons) (if (equal? (car buttons) "Turn On") 0 answer))])
      (click! (find panel #:name "Let other programs use Letters"))
      (until (lambda () (signal-peek (door-control-open? control))))
      (define c (outside (door-connect "Letters" #:directory dir #:as "Tester")))
      (begin0 (list asked (code-of (call c "file_away")) (code-of (call c "read_letter" 'number 1)))
              (door-control-close! control)
              (window-close! panel))))
  (check-equal? (tried operations 'act 1) '(("Allow" "Read and Ask" "Refuse") "not-allowed" done))
  (check-equal? (tried operations #f 0) '(("Allow" "Read and Ask" "Refuse") done done))
  (check-equal? (tried (take operations 2) 'read 0) '(("Allow" "Read Only" "Refuse") "unknown-op" done))
  (check-equal? (tried (take operations 1) 'act 1) '(("Allow" "Read Only" "Refuse") "unknown-op" done)))

(test-case "the question says that a program's own requests give out more than its windows show"
  (define (said kinds access)
    (door-power-words "Letters" (for/list ([o operations] #:when (memq (door-tool-kind (door-operation-tool o)) kinds)) o) access))
  (check-regexp-match #rx"^read all the text in the windows of Letters.*no window shows$" (said '(read) 'read))
  (check-regexp-match #rx"no window shows.*do in the windows" (said '(read) 'act))
  (check-equal? (said '(ask) #f) "put questions to you, one at a time")
  (check-false (regexp-match? #rx"no window shows" (said '(ask act) 'act))))

(window-close! window)
