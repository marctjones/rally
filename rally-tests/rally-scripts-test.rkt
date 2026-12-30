#lang racket/base
;; What was done, made into scripts that can be done again (rally/scripts, #741)
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/list racket/string json
         "../rally/app.rkt" "../rally/work.rkt" "../rally/scripts.rkt" "../rally/objects.rkt" "../rally/forms.rkt" "../rally/main.rkt"
         (only-in "../rally/test.rkt" find click! type! press! headless-close-box! run-host-step! window-run-frame! current-choice-answer))

(struct matter (id title due open?) #:transparent)
(define (put all m) (hash-set all (matter-id m) m))
(define matter-kind (kind 'matter matter? #:label matter-title #:key matter-id #:key-help "The number of a matter"
                          #:find (find-in-work (lambda (all id) (hash-ref all id #f)))))
(define one (need matter-kind "Which matter?"))
(define new
  (change-command 'new "&New Matter\u2026" #:gives matter-kind #:takes (list (value-need 'title "What is it called?" (text-value)))
                  (lambda (all title) (define m (matter (add1 (apply max 0 (hash-keys all))) title "never" #t)) (values (put all m) m))))
(define put-off
  (change-command 'put-off "Put Off\u2026" #:takes (list one (value-need 'due "Until when?" (choice-value '(1 2) #:label (lambda (n) (format "~a weeks" n)))))
                  (lambda (all m due) (put all (struct-copy matter m [due due])))))
(define close
  (change-command 'close "Close" #:takes (list one) #:enabled? (lambda (m) (or (matter-open? m) (off-because "It is closed already")))
                  (lambda (all m) (put all (struct-copy matter m [open? #f])))))
(define sent '())
(define send (command 'send "Send" #:takes (list one) #:run (lambda (m) (set! sent (cons (matter-title m) sent)))))
(define rename
  (change-command 'rename "Rename" #:takes (list one (value-need 'title "To what?" (text-value))) (lambda (all m t) (put all (struct-copy matter m [title t])))))
(define secret (change-command 'secret "Set Password" #:recorded? #f #:takes (list one (value-need 'word "Word" (text-value))) (lambda (all m w) (put all (struct-copy matter m [due w])))))
(define twice (command 'twice "Put Off and Close" #:takes (list one) #:run (lambda (m) (command-run-with put-off (current-place) (hasheq 'matter (matter-id m) 'due "2 weeks")) (command-run-with close (current-place) (hasheq 'matter (matter-id m))))))
(define commands (list new put-off close send rename secret twice))
(define (start) (hash 1 (matter 1 "Lease" "never" #t) 2 (matter 2 "Licence" "never" #t)))
(define matters
  (app "Matters" #:id "org.example.matters" #:start start #:commands commands
       #:view (lambda (o) (list-view #:grow 1 #:name "Matters" #:source (signal-map (lambda (all) (list-source (sort (hash-values all) < #:key matter-id) #:key matter-id #:label matter-title)) (opened-value o))))))
(define (value o) (signal-peek (opened-value o)))
(define (of o id what) (what (hash-ref (value o) id)))
(define (run c o . more) (command-run-with c o (apply hasheq more)))
(define (done o) (reverse (signal-peek (steps-done o))))
(define (said o) (map (lambda (d) (cons (done-step-title d) (done-step-shown d))) (done o)))
(define (labels o) (map work-step-label (work-steps (signal-peek (opened-work o)))))
(define-syntax-rule (with-app o body ...)
  (let ([o (app-open matters)]) (set! sent '()) body ... (window-close! (opened-window o))))
(define (back v) (data->script (string->jsexpr (jsexpr->string (script->data v)))))

(test-case "what was done is known afterwards, with what no command did and what changed nothing"
  (with-app o
    (run put-off o 'matter 1 'due "2 weeks")
    (run send o 'matter 1)
    (opened-change! o "Typing" (lambda (all) (put all (matter 5 "By hand" "never" #t))))
    (run close o 'matter 2)
    (check-true (off-because? (run close o 'matter 2)))
    (check-equal? (said o) '(("Put Off" "Lease" "2 weeks") ("Send" "Lease") ("Typing") ("Close" "Licence")))
    (check-equal? (map done-step-command (done o)) '(put-off send #f close))
    (signal-update! (opened-work o) work-undo)
    (check-equal? (map first (said o)) '("Put Off" "Send" "Typing") "one that was taken back is not among them")
    (signal-update! (opened-work o) work-redo)
    (check-equal? (length (said o)) 4)))

(test-case "a command that runs others is one"
  (with-app o
    (run twice o 'matter 1)
    (check-equal? (remove-duplicates (said o)) '(("Put Off and Close" "Lease")))
    (check-equal? (length (said o)) 1)
    (check-equal? (length (labels o)) 2)))

(test-case "a script does it again as one step, for another thing, and links what was made"
  (with-app o
    (run new o 'title "Will")
    (run put-off o 'matter 3 'due "1 weeks")
    (run put-off o 'matter 1 'due "1 weeks")
    (run close o 'matter 1)
    (define s (steps->script "Begin" (reverse (done o))))
    (check-equal? (map script-part-name (script-parts s)) '(title due matter due-2))
    (check-equal? (map script-part-shown (script-parts s)) '("Will" "1 weeks" "Lease" "1 weeks"))
    (define asking (back (script-ask (script-ask s 'matter #t) 'title #t)))
    (check-exn #rx"title is missing" (lambda () (script-run asking commands o #:with (hasheq 'matter 2))))
    (check-exn #rx"nothing called x" (lambda () (script-run asking commands o #:with (hasheq 'x 2))))
    (define before (length (labels o)))
    (define result (script-result asking commands o #:with (hasheq 'matter 2 'title "Trust")))
    (check-equal? (hash-ref result 4) (matter 4 "Trust" 1 #t))
    (check-false (hash-has-key? (value o) 4) "a trial changes nothing")
    (check-equal? (length (said o)) 4)
    (void (script-run asking commands o #:with (hasheq 'matter 2 'title "Trust") #:author (author 'client "Helper")))
    (check-equal? (value o) result)
    (check-equal? (length (labels o)) (add1 before))
    (check-equal? (first (labels o)) "Begin")
    (check-equal? (map done-step-author (drop (done o) 4)) (make-list 4 (author 'client "Helper")))
    (check-equal? (length (script-parts (steps->script "Again" (drop (done o) 4)))) 4 "what it did can be a script again")
    (signal-update! (opened-work o) work-undo)
    (check-false (hash-has-key? (value o) 4))
    (check-true (of o 2 matter-open?))))

(test-case "when a step can't be done, everything is as it was, and what can't be taken back is said"
  (with-app o
    (define (try . steps) (script-run (data->script (hasheq 'name "Plan" 'steps steps)) commands o))
    (define (st c . with) (hasheq 'command c 'with (apply hasheq with)))
    (define v (value o))
    (check-equal? (off-because-why (try (st "close" 'matter 1) (st "close" 'matter 1))) "Step 2, Close: It is closed already. What the steps before it changed was taken back.")
    (check-equal? (value o) v)
    (check-equal? (labels o) '())
    (check-equal? (said o) '())
    (check-equal? (off-because-why (try (st "close" 'matter 1) (st "send" 'matter 2) (st "close" 'matter 9))) "Step 3, Close: This is no longer there. What the steps before it changed here was taken back. This stays done: Send.")
    (check-equal? (said o) '(("Send" "Licence")))
    (check-regexp-match #rx"^Step 1, Put Off: due: expected one of" (off-because-why (try (st "put-off" 'matter 1 'due "soon"))))
    (check-regexp-match #rx"^Step 1, burn: There is no such command" (off-because-why (try (st "burn"))))
    (define breaks (command 'breaks "Breaks" #:run (lambda () (error "stuck"))))
    (check-exn #rx"stuck" (lambda () (script-run (data->script (hasheq 'name "P" 'steps (list (st "close" 'matter 1) (st "breaks")))) (list close breaks) o)))
    (check-equal? (value o) v)))

(test-case "what a script can't do again is said"
  (with-app o
    (opened-change! o "Typing" (lambda (all) (hash-remove all 2)))
    (run secret o 'matter 1 'word "hunter2")
    (define s (back (steps->script "Mixed" (done o))))
    (check-equal? (map cdr (script-problems s commands)) '("Step 1, Typing: This was done by hand, and no command does it." "Step 2, Set Password: This can\u2019t be done again by a script."))
    (check-true (off-because? (script-run s commands o)))
    (check-false (string-contains? (format "~s" (list (script->data s) (work->steps-data (signal-peek (opened-work o)) #:value->data (lambda (m) (matter-id m))))) "hunter2"))
    (define c (script->command s commands))
    (check-true (off-because? (command-run-with c o (hasheq))))))

(test-case "a script is a command: its questions are what it takes"
  (with-app o
    (run put-off o 'matter 1 'due "2 weeks")
    (run close o 'matter 1)
    (define s (script-ask (script-ask (steps->script "Put away" (done o)) 'due #t) 'matter #t))
    (define c (script->command (back s) commands))
    (check-equal? (list (command-id c) (command-title c)) '(put-away "Put away\u2026"))
    (check-equal? (map command-input-name (command-inputs c)) '(matter due))
    (check-equal? (map command-input-optional? (command-inputs c)) '(#f #t))
    (void (command-run-with c o (hasheq 'matter 2 'due "1 weeks")))
    (check-equal? (hash-ref (value o) 2) (matter 2 "Licence" 1 #f))
    (check-equal? (last (said o)) '("Put away" "Licence" "1 weeks"))
    (check-equal? (first (labels o)) "Put away")
    (define only (script->command (script-ask (steps->script "Shut" (list (second (done o)))) 'matter #t) commands))
    (check-equal? (off-because-why (command-run-with only o (hasheq 'matter 2))) "It is closed already" "it knows beforehand")))

(test-case "whose step it is, where a program has names of its own for people"
  (with-app o
    (run close o 'matter 1)
    (define s (script-ask (steps->script "Shut" (done o)) 'matter #t))
    (define (by) (work-step-author (first (work-steps (signal-peek (opened-work o))))))
    (define who "Ines Hollis")
    (void (command-run-with (script->command s commands #:author (lambda () who)) o (hasheq 'matter 2)))
    (check-equal? (list (by) (done-step-author (last (done o)))) (list who who))
    (signal-update! (opened-work o) work-undo)
    (void (script-run s commands o #:with (hasheq 'matter 2) #:author who))
    (check-equal? (by) who)
    (signal-update! (opened-work o) work-undo)
    (void (call-as-author (author 'client "Helper") (lambda () (command-run-with (script->command s commands) o (hasheq 'matter 2)))))
    (check-equal? (by) (author 'client "Helper"))))

(test-case "a script that comes to run itself is refused, and nothing is changed"
  (with-app o
    (define all commands)
    (define (every) all)
    (define a (data->script (hasheq 'name "A" 'steps (list (hasheq 'command "close" 'with (hasheq 'matter 1)) (hasheq 'command "b")))))
    (define b (data->script (hasheq 'name "B" 'steps (list (hasheq 'command "a")))))
    (set! all (append commands (list (command 'a "A" #:run (lambda () (script-run a (every) o))) (command 'b "B" #:run (lambda () (script-run b (every) o))))))
    (define before (value o))
    (define said (script-run a (every) o))
    (check-regexp-match #rx"runs itself" (off-because-why said))
    (check-equal? (value o) before)
    (check-equal? (labels o) '())))

(test-case "a change by hand can say which command it is, and typing comes to the last"
  (with-app o
    (define (typed! s) (define m (hash-ref (value o) 1)) (call-as-command rename (list m s) (lambda () (opened-change! o "Rename" #:group 'title (lambda (all) (put all (struct-copy matter (hash-ref all 1) [title s])))))))
    (for-each typed! '("L" "Lo" "Loan"))
    (check-equal? (length (labels o)) 1)
    (check-equal? (map done-step-command (done o)) '(rename))
    (check-equal? (last (first (said o))) "Loan")
    (define s (script-ask (steps->script "R" (done o)) 'matter #t))
    (void (script-run s commands o #:with (hasheq 'matter 2)))
    (check-equal? (of o 2 matter-title) "Loan")))

(test-case "steps in a file know their commands, and those of before still can be read"
  (define c (command 'add "Add" #:takes (list (value-need 'n "Which?" (number-value))) #:run (lambda (n) (signal-update! state (lambda (w) (work-change w "Add" (lambda (l) (cons n l))))))))
  (define state (signal (work '())))
  (define log (command-log))
  (void (command-run-with c #f (hasheq 'n 3)) (command-run-with c #f (hasheq 'n 4)))
  (define data (work->steps-data (signal-peek state)))
  (define (titles data) (map done-step-shown (signal-peek (steps-done #f (signal (work-restart (work '()) '(4 3) #:steps data))))))
  (check-equal? (titles (string->jsexpr (jsexpr->string data))) '(("4") ("3")))
  (check-equal? (titles (map (lambda (s) (take s 4)) data)) '(() ()))
  (check-equal? (length (work-steps (work-restart (work '()) '(4 3) #:steps (map (lambda (s) (take s 4)) data)))) 2)
  (check-equal? (length (signal-peek (steps-done log state))) 2 "no run is listed twice")
  (define alone (script-run (data->script (hasheq 'name "x" 'steps (list (hasheq 'command "add" 'with (hasheq 'n 1)) (hasheq 'command "add" 'with (hasheq 'n "a"))))) (list c) #f #:work #f))
  (check-regexp-match #rx"stays done" (off-because-why alone))
  (command-log-clear! log)
  (check-equal? (signal-peek (steps-done log #f)) '()))

(test-case "what an assistant writes is looked at, and it hears what a key looks like"
  (define (wrong rx d) (check-exn (lambda (e) (and (exn:fail:command-input? e) (regexp-match? rx (exn-message e)))) (lambda () (data->script d))))
  (wrong #rx"an object" 3)
  (wrong #rx"steps is missing" (hasheq 'name "x"))
  (wrong #rx"nothing to do" (hasheq 'name "x" 'steps '()))
  (wrong #rx"step 1: command is missing" (hasheq 'name "x" 'steps (list (hasheq))))
  (wrong #rx"earlier step" (hasheq 'name "x" 'steps (list (hasheq 'command "a" 'with (hasheq 'm (hasheq 'step 1))))))
  (wrong #rx"no part q" (hasheq 'name "x" 'steps (list (hasheq 'command "a" 'with (hasheq 'm (hasheq 'part "q"))))))
  (wrong #rx"not what a command" (hasheq 'name "x" 'steps (list (hasheq 'command "a" 'with (hasheq 'm (hasheq 'x 1))))))
  (define told (first (commands->data (list close))))
  (check-equal? (hash-ref told 'command) "close")
  (check-equal? (hash-ref (hash-ref (hash-ref (hash-ref told 'with) 'properties) 'matter) 'description) "The number of a matter")
  (check-true (jsexpr? told)))
