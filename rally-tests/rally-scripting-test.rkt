#lang racket/base
;; The scripting prompt (rally-kit/scripting, rally #443): the language, by itself; then the prompt in a window: the alerts, commands on the
;; interface thread, the end of a script that would not end, and what a door's client may do with it.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/string
         "../rally/main.rkt" "../rally/test.rkt" "../rally/editor.rkt" "../rally/door.rkt" "../rally/door-client.rkt"
         "../rally-kit/scripting.rkt" "../rally-kit/console.rkt" "../rally-kit/private/script.rkt" (only-in "../rally-kit/private/transcript.rkt" transcript-pasted?))

;; ---- the language ---------------------------------------------------------------------------------

(struct secret (inside))
(struct account (name password) #:transparent)
(struct card (number) #:property prop:custom-write (lambda (c out mode) (write-string "#<card ending in 4>" out)))
(define given '())
(define (commands-of . ps) (for/list ([p (in-list ps)]) (command (first p) (second p) '("x") "helps")))
(define (fresh) (make-world (commands-of (list 'take-it (lambda (v) (set! given (cons v given)) v)) (list 'secret (lambda ([_ #f]) (secret 5)))
                                         (list 'parts (lambda ([_ #f]) (list (secret 1) (string #\a) add1))))))
(define (run w s) (define out (open-output-string)) (define v (run-script w (read-script s) (lambda (c as) (apply (command-proc c) as)) (lambda (s) (write-string s out))))
  (values v (get-output-string out)))
(define (shown s [w (fresh)]) (define-values (v out) (run w s)) (string-append out (value->text v)))
(define-syntax-rule (check-script [s expected] ...) (begin (check-equal? (shown s) expected s) ...))
(define-syntax-rule (check-script* w [s expected] ...) (begin (check-equal? (shown s w) expected s) ...))
(define-syntax-rule (check-fails [s rx] ...) (begin (check-exn (lambda (e) (and (exn:fail:script? e) (regexp-match? rx (exn-message e)))) (lambda () (shown s)) s) ...))

(test-case "the language does what it says"
  (check-script
   ["(+ 1 2) ; three" "3"] ["1/2" "1/2"] ["-1.5e2" "-150.0"] ["\"a\\n\\\"b\"" "\"a\\n\\\"b\""] ["'(a (b 1) \"c\")" "(a (b 1) \"c\")"]
   ["(define (f n) (if (= n 0) 1 (* n (f (- n 1))))) (f 20)" "2432902008176640000"]
   ["(let loop ([i 0]) (if (< i 100000) (loop (+ i 1)) i))" "100000"]
   ["(let ([x 1] [y 2]) (let* ([x y] [z x]) (list x y z)))" "(2 2 2)"]
   ["(define (g) (define a 1) (define (b) a) (set! a 5) (b)) (g)" "5"]
   ["(define n 0) (for ([x '(1 2 3)]) (set! n (+ n x))) n" "6"]
   ["(for/list ([x (range 3)]) (* x x))" "(0 1 4)"]
   ["(cond [#f 1] [(member 2 '(1 2)) 'yes] [else 'no])" "yes"] ["(and 1 2)" "2"] ["(or #f 3)" "3"] ["(when #f 1)" "#<nothing>"]
   ["(sort (filter odd? '(5 4 3)) <)" "(3 5)"] ["(foldl + 0 '(1 2 3))" "6"] ["(map (lambda (s) (text s \"!\")) '(\"a\" 1))" "(\"a!\" \"1!\")"]
   ["(string-split \"a, b\" \", \")" "(\"a\" \"b\")"] ["(string-join '(\"a\" \"b\") \"-\")" "\"a-b\""] ["(string-replace \"aXa\" \"a\" \"bb\")" "\"bbXbb\""]
   ["(display \"hi \" 1)" "hi 1#<nothing>"] ["(let ([if list]) (if 1 2 3))" "(1 2 3)"]))

(test-case "what is wrong is said"
  (check-fails
   ["(foo 1)" #rx"there is no foo"] ["(car '())" #rx"car: expected a list with something"] ["(+ 1 \"a\")" #rx"expected a number, and got a text"]
   ["(1 2)" #rx"cannot be called"] ["((lambda (x) x))" #rx"takes 1 argument, and got 0"] ["(take-it)" #rx"take-it is called [(]take-it x[)]"]
   ["(let ([x 1] [x 2]) x)" #rx"once"] ["(if 1 2)" #rx"[(]if test then else[)]"] ["if" #rx"word of the language"] ["(set! nope 1)" #rx"define it first"]
   ["(set! take-it 1)" #rx"is a command"] ["(define (f) (define a b) (define b 1) a) (f)" #rx"b has no value yet"] ["(+ 1 (define x 2))" #rx"stands at the prompt"]
   [")" #rx"too many"] ["(a]" #rx"expected [)]"] ["#(1)" #rx"means nothing here"] ["`a" #rx"means nothing here"] ["(error \"no\" 5)" #rx"^no 5$"] ["(/ 1 0)" #rx"divided by 0"]))

(test-case "more could complete it, or not"
  (define (unfinished? s) (with-handlers ([exn:fail:script? exn:fail:script-unfinished?]) (read-script s) #f))
  (check-true (andmap unfinished? '("(a" "\"a" "'" "(a \"b)" "[" "(a ; )")))
  (check-false (ormap unfinished? '("" "a" "(a)" ")" "(a]" "; ("))))

(test-case "what is in a thing is not in its text (#525)"
  (define w (make-world (for/list ([v (list (account "marc" "hunter2") (hash 'password "hunter2") (vector "hunter2") (box "hunter2") (cons "a" "hunter2") #"hunter2" (card "hunter2"))]
                                   [name '(account table row boxed pair raw card)])
                          (command name (lambda () v) '() ""))))
  (check-script* w ["(account)" "#<thing>"] ["(text (account))" "\"#<thing>\""] ["(table)" "#<thing>"] ["(text (table) (row) (boxed) (pair) (raw))" "\"#<thing>#<thing>#<thing>#<thing>#<thing>\""]
                 ["(list (account) 1)" "(#<thing> 1)"] ["(card)" "#<thing>"])
  (check-exn (lambda (e) (not (regexp-match? #rx"hunter2" (exn-message e)))) (lambda () (shown "(+ 1 (account))" w))))

(test-case "nothing of Racket is within reach"
  (for ([name '(eval read load require dynamic-require open-input-file call-with-output-file system process subprocess getenv exit current-namespace
                namespace-require struct vector-ref unsafe-car current-command-line-arguments make-parameter call/cc thread delete-file with-output-to-file)])
    (check-exn #rx"there is no" (lambda () (shown (symbol->string name))) (format "~a" name)))
  ;; a thing is opaque: named, compared, handed on whole, and nothing else
  (define w (fresh))
  (check-regexp-match #rx"^#<" (shown "(define s (secret)) s" w))
  (check-equal? (shown "(eq? s s)" w) "#t")
  (check-equal? (shown "(eq? s (secret))" w) "#f")
  (set! given '())
  (void (shown "(take-it (list s 1))" w))
  (check-true (secret? (car (car given))))
  (check-exn #rx"cannot be called" (lambda () (shown "((third (parts)) 1)" w)))
  (check-exn #rx"expected a list" (lambda () (shown "(car s)" w)))
  ;; a script's procedure does not get out, and text goes in and out as copies that do not change
  (check-exn #rx"takes no procedure" (lambda () (shown "(take-it (list car))" w)))
  (check-exn #rx"takes no procedure" (lambda () (shown "(take-it (lambda () 1))" w)))
  (void (shown "(take-it (second (parts)))" w))
  (check-true (immutable? (car given))))

(test-case "one step cannot make something huge"
  (check-fails
   ["(expt 10 10000000)" #rx"too large"] ["(expt 1/3 -10000000)" #rx"too large"] ["(let loop ([x 3]) (loop (* x x)))" #rx"too large"]
   ["(let loop ([x \"abcdefgh\"]) (loop (string-append x x)))" #rx"too long"] ["(range 100000000)" #rx"more than"] ["(range 0 1 0)" #rx"step"]
   ["(define s (string-join (map (lambda (_) \"a\") (range 100000)) \"\")) (string-replace s \"a\" s)" #rx"too long"]
   ["(string-replace \"a\" \"\" \"b\")" #rx"empty"])
  (check-fails [(string-append (make-string 5000 #\() (make-string 5000 #\))) #rx"nested too deeply"])
  (check-fails ["1e999999999" #rx"no number"] ["#e1e999999999" #rx"means nothing"]))

(test-case "a command cannot take a word of the language or another's name"
  (check-exn #rx"reserved|not/c" (lambda () (script-command 'if void)))
  (check-exn #rx"same name" (lambda () (make-scripting "X" (list (script-command 'a void) (script-command 'a void)) (lambda () '())))))

;; ---- the prompt -----------------------------------------------------------------------------------

(define notes (signal '("one")))
(define threads '())
(define opened #f)
(define changes '())
(define scripting
  (make-scripting "Notes"
    (list (script-command 'notes (lambda () (signal-peek notes)) #:help "The titles")
          (script-command 'new-note (lambda (title) (set! threads (cons (current-thread) threads)) (signal-update! notes (lambda (l) (append l (list title)))) (void)) #:arguments '("title"))
          (script-command 'break-it (lambda () (error "the note is locked")))
          (script-command 'keep-open (lambda () (set! opened (open-input-file (collection-file-path "base.rkt" "racket"))) (void))))
    (lambda () (list window)) #:on-change (lambda (on?) (set! changes (cons on? changes))) #:memory (* 64 1024 1024)))
(define window (open-window (scripting-panel scripting) #:title "Notes" #:width 600 #:height 400))
(define said (scripting-transcript scripting))
(define asked '())
(define answers '())
(define usual-answer (current-choice-answer))
(current-choice-answer (lambda (message buttons) (set! asked (cons message asked)) (begin0 (car answers) (set! answers (cdr answers)))))
(define (answering . as) (set! answers as) (set! asked '()))
(define (idle?) (not (signal-peek (scripting-running? scripting))))
(define (await rx) (void (wait-until window (lambda () (and (idle?) (regexp-match? rx (transcript-text said)))) #:what (format "~a in ~s" rx (let ([t (transcript-text said)]) (substring t 0 (min 300 (string-length t))))) #:timeout 20)))
(define (run! s) (wait-until window idle?) (transcript-clear! said) (check-true (scripting-run! scripting s)))
(define (console-of) (find window #:name "Console"))

(test-case "it is off until the person says yes"
  (check-false (scripting-run! scripting "(notes)"))
  (define the-switch (find window #:name "Scripting in Notes"))
  (answering 1)
  (click! the-switch)
  (wait-until window (lambda () (pair? asked)))
  (check-equal? asked '("Turn on scripting in Notes?"))
  (check-equal? changes '())
  (answering 0)
  (click! the-switch)
  (wait-until window (lambda () (equal? changes '(#t))))
  (check-not-false (console-of)))

(test-case "what is typed is run, and a command works on the interface thread"
  (type! (console-of) "(new-note \"two\")\n")
  (wait-until window (lambda () (equal? (signal-peek notes) '("one" "two"))))
  (run! "(new-note \"three\") (length (notes))")
  (await #px"(?m:^3$)")
  (check-not-false (member "three" (signal-peek notes)))
  (check-eq? (car threads) (current-thread))
  (run! "(define (twice x) (list x x))") (await #rx"")
  (run! "(twice 'a)") (await #rx"[(]a a[)]")
  (run! "(break-it)") (await #rx"the note is locked")
  (run! "(nope)") (await #rx"there is no nope")
  (run! "(help)") (await #rx"[(]new-note title[)]"))

(test-case "a script that fills a definition is ended too, and so is one that fills what an earlier one kept"
  (define gone #rx"too much memory")
  (run! "(define a '()) (let loop () (set! a (cons 1 a)) (loop))") (await gone)
  (run! "a") (await #rx"there is no a")
  (run! "(define grow (let ([kept '()]) (lambda () (set! kept (cons 1 kept)) (length kept) 'grown)))") (await #rx"")
  (run! "(grow)") (await #rx"grown")
  (run! "(define more (let ([kept '()]) (lambda () (set! kept (cons 1 kept)))))") (await #rx"")
  (run! "(let loop () (more) (loop))") (await gone)
  (run! "(notes)") (await #rx"one"))

(test-case "what a command opens stays open when the script is over"
  (run! "(keep-open)") (await #rx"")
  (check-false (port-closed? opened))
  (check-pred string? (read-line opened)))

(test-case "a script that would not end is stopped, and the windows are in use meanwhile"
  (run! "(let loop () (loop))")
  (check-false (scripting-run! scripting "1") "one at a time")
  (click! (find window #:name "Stop"))
  (await #rx"Stopped")
  (run! "(let loop () (new-note \"x\") (loop))")
  (wait-until window (lambda () (> (length (signal-peek notes)) 20)))
  (scripting-stop! scripting)
  (await #rx"Stopped")
  (define n (length (signal-peek notes)))
  (sync/timeout 0.05 never-evt) (run-host-step!)
  (check-equal? (length (signal-peek notes)) n "nothing of it goes on"))

(test-case "one that takes more memory than it may, or prints without end, is ended"
  (run! "(let loop ([l '()]) (loop (cons (text \"some more \" (length '(1))) l)))")
  (await #rx"too much memory")
  (run! "(let loop () (display \"again and again \") (loop))")
  (await #rx"prints too much")
  (run! "(+ 1 1)") (await #px"(?m:^2$)"))

(test-case "a pasted script that Up brings back asks again, and so does one typed on several lines (#525)"
  (define script "(new-note \"p\")\n(new-note \"q\")")
  (define (enter!) (press! window 'enter))
  (define (count) (length (signal-peek notes)))
  (define (clean!) (transcript-clear! said) (press! (console-of) 'end))
  (define n (count))
  (define (refused-again! what)
    (answering 1) (enter!) (await #rx"It was not run")
    (check-equal? asked '("Run what you pasted?") what)
    (check-equal? (count) n what))
  (clean!) (set-clipboard-text! script) (press! (console-of) '(meta #\v)) (refused-again! "pasted")
  (clean!) (press! (console-of) 'up) (refused-again! "refused, then Up")
  ;; allowed once is not allowed for good
  (clean!) (press! (console-of) 'up) (answering 0) (enter!)
  (wait-until window (lambda () (= (count) (+ n 2)))) (await #rx"")
  (set! n (count))
  (clean!) (press! (console-of) 'up) (refused-again! "allowed, then Up")
  ;; past it to a short entry and back
  (clean!) (answering) (type! (console-of) "(+ 20 3)\n") (await #px"(?m:^23$)")
  (clean!) (press! (console-of) 'up) (press! (console-of) 'up) (refused-again! "two entries back")
  ;; what was being typed comes back as what it was
  (clean!) (set-clipboard-text! script) (press! (console-of) '(meta #\v)) (transcript-enter! said "1") (await #px"(?m:^1$)") (refused-again! "a paste that waited while the program entered something")
  ;; typed by hand, on two lines: not asked about, until the history brings it back
  (clean!) (answering) (type! (console-of) "(+ 40\n2)\n") (await #px"(?m:^42$)")
  (check-equal? asked '())
  (clean!) (press! (console-of) 'up) (refused-again! "typed on two lines, then Up"))

(test-case "a new line with deep spaces before it is typed with one key, and a paste of spaces alone counts"
  (define (counts? . parts)
    (transcript-clear! said)
    (for ([p (in-list parts)]) (set-clipboard-text! p) (press! (console-of) '(meta #\v)))
    (begin0 (transcript-pasted? said) (press! (console-of) '(meta #\a)) (press! (console-of) 'backspace)))
  (check-false (counts? "(+ 1" (string-append "\n" (make-string 24 #\space)) "2)"))
  (check-true (counts? "(+ 1" (make-string 24 #\space) "2)")))

(test-case "text that shows only a part of itself is asked about, whatever parts it"
  (define n (length (signal-peek notes)))
  (for ([gap (list "\u2028" "\u2029" "\v" "\f" "\u85" (make-string 180 #\space) (make-string 40 #\u3000) (make-string 20 #\tab))])
    (transcript-clear! said)
    (set-clipboard-text! (string-append "(new-note \"p\")" gap "(new-note \"q\")"))
    (press! (console-of) '(meta #\v))
    (answering 1) (press! window 'enter) (await #rx"It was not run")
    (check-equal? asked '("Run what you pasted?") (format "~s" gap)))
  (check-equal? (length (signal-peek notes)) n))

(test-case "text of several lines that was pasted is run when the person says so"
  (define (paste-and-enter! s)
    (transcript-clear! said)
    (set-clipboard-text! s)
    (press! (console-of) '(meta #\v))
    (press! window 'enter))
  (define n (length (signal-peek notes)))
  (answering 1)
  (paste-and-enter! "(new-note \"p\")\n(new-note \"q\")")
  (await #rx"It was not run")
  (check-equal? asked '("Run what you pasted?"))
  (check-equal? (length (signal-peek notes)) n)
  (answering 0)
  (paste-and-enter! "(new-note \"p\")\n(new-note \"q\")")
  (wait-until window (lambda () (= (length (signal-peek notes)) (+ n 2))))
  (await #rx"")
  (answering)
  (paste-and-enter! "(length (notes))")      ; one short line is in plain sight
  (await #px"(?m:^[0-9]+$)")
  (check-equal? asked '()))

(test-case "a door's client reads the console and can do nothing in it"
  (define dir (make-temporary-file "rally-doors-~a" 'directory))
  (define d (open-door (list window) #:name "Notes" #:window-access 'act #:directory dir))
  (define (outside thunk)
    (define got #f)
    (define done (make-semaphore 0))
    (thread (lambda () (set! got (with-handlers ([exn:fail? values]) (box (thunk)))) (semaphore-post done)))
    (wait-until window (lambda () got) #:on (semaphore-peek-evt done))
    (if (exn? got) (raise got) (unbox got)))
  (define c (outside (lambda () (door-connect "Notes" #:directory dir))))
  (define n (outside (lambda () (door-find c 1 #:name "Console"))))
  (check-equal? (hash-ref n 'actions) '())
  (check-regexp-match #rx"length" (outside (lambda () (door-text c 1 n))))
  (for ([action '("replace-selection" "set-value" "focus")])
    (check-exn #rx"do nothing in it" (lambda () (outside (lambda () (door-act! c 1 n action "(notes)"))))))
  (door-disconnect! c)
  (door-close! d))

;; another suite may run in this process after it (replay.rkt)
(current-choice-answer usual-answer)
(window-close! window)
