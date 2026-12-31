#lang racket/base
;; The language in Rhombus's notation (rally/rhombus, rally #597): the programs in rally-demo/rhombus, and where a mistake is shown. Rhombus is a
;; package of its own, which Rally doesn't need, so where it is not installed there is nothing to test
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" "rhombus.rkt" "language-start.rkt" "language-notes.rkt" (only-in "language-tasks.rkt" test-tasks) rackunit racket/file racket/port racket/runtime-path racket/string "../rally/main.rkt" "../rally/test.rkt")
(define-runtime-path programs "../rally-demo/rhombus")
(define (from program name) (dynamic-require (build-path programs program) name))
(define (labels w) (map (lambda (h) (accessibility-node-name (handle-node h))) (find-all w #:role 'label)))

;; The message of compiling a program of these lines, which has the place of the mistake
(define (mistake . lines)
  (define file (make-temporary-file "mistake-~a.rhm"))
  (display-lines-to-file (cons "#lang rally/rhombus" lines) file #:exists 'truncate)
  (define said (with-handlers ([exn:fail? exn-message]) (dynamic-require file #f) "no mistake"))
  (delete-file file)
  (string-replace said (path->string file) "FILE"))

(cond
  [(not rhombus?) (displayln "Rhombus is not installed")]
  [else
   (test-case "the loan: fields write to their state, and texts follow it"
     (define w ((from "loan.rhm" 'open-main-window)))
     (check-equal? (labels w) '("Years: 5" "189.0 a month"))
     (click! (find w #:role 'checkbox #:name "Fixed rate"))
     (check-equal? (cadr (labels w)) "184.0 a month")
     (click! (find w #:role 'button #:name "Clear"))
     (check-equal? (cadr (labels w)) "Type a number")
     (type! (find w #:name "Amount") "2000")
     (check-equal? (cadr (labels w)) "37.0 a month"))
   (test-case "a program has rally/startup before the rest is read, unless it says itself what comes first"
     (check-true (starts-with-startup? (build-path programs "loan.rhm")))
     (define own (make-temporary-file "own-~a.rhm"))
     (display-lines-to-file '("#lang rally/rhombus" "module configure_runtime ~lang rhombus:" "  println(\"mine\")" "window \"Own\":" "  text(\"Hello\")") own #:exists 'truncate)
     (check-equal? (with-output-to-string (lambda () (dynamic-require `(submod ,own configure-runtime) #f))) "mine\n")
     (delete-file own))
   (test-case "both notations in one program: state, parts and lists go both ways"
     (define w ((from "mixed.rkt" 'open-main-window)))
     (check-equal? (labels w) '("Your stars" "Food" "3 of 5" "Service" "4 of 5" "Votes" "Vote 3" "Vote 5" "Vote 4" "On average 4"))
     (for ([name '("More for Food" "More for Food" "More for Service" "Vote")]) (click! (find w #:name name)))
     (check-equal? (labels w) '("Your stars" "Food" "5 of 5" "Service" "5 of 5" "Thank you" "Votes" "Vote 3" "Vote 5" "Vote 4" "Vote 10" "On average 11/2")))
   (test-notes (from "notes.rhm" 'notes))
   (test-tasks (from "tutorial.rhm" 'open-main-window))

   (test-case "a mistake is shown at its place"
     (check-regexp-match #rx"FILE:4:19: rally: no option ~plaholder; did you mean ~placeholder[?]" (mistake "state name = \"\"" "window \"A\":" "  text_field(name, ~plaholder: \"x\")"))
     (check-regexp-match #rx"FILE:4:.*follows from state, and can't be set" (mistake "state n = 1" "derived twice = n * 2" "fun f(): twice := 3"))
     (check-regexp-match #rx"FILE:3:.*this reads n once.*in place of def," (mistake "state n = 1" "def twice = n * 2"))
     (check-regexp-match #rx"FILE:3:.*this reads n once.*derived for each name" (mistake "state n = 1" "def (a, b): values(n, 2)"))
     (check-regexp-match #rx"FILE:3:.*this reads n once.*derived for each name" (mistake "state n = 1" "def values(a, b) = values(n, 2)"))
     (check-regexp-match #rx"FILE:3:.*no option ~titel; did you mean ~title" (mistake "window \"A\":" "  ~titel: \"x\"" "  text(\"x\")"))
     (check-regexp-match #rx"FILE:3:.*missing" (mistake "window \"A\":" "  text(missing)")))])
