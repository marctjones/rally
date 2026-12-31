#lang racket/base
;; The prompt of a program that is being written (entry/prompt.rkt, rally #441): what it reads, evaluates and shows, and how Control-C ends
;; what it does. The program runs on the windowless host with a loop of its own, as it does under rally/live --prompt --hidden.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/port racket/string
         "../rally/main.rkt" "../rally/dev.rkt" "../rally/private/entry/prompt.rkt"
         (only-in "../rally/private/windows/window.rkt" current-host-loop) (only-in "../rally/private/runtime/root.rkt" root-pointer!))
(current-host-loop 'own)

(define dir (make-temporary-file "rally-prompt-~a" 'directory))
(define app (simplify-path (build-path dir "app.rkt")))
(define (write-app! label)
  (display-to-file #:exists 'truncate
    (string-append "#lang racket/base\n(require rally rally/dev)\n(provide w spinning)\n(define count (signal 0))\n(define secret 41)\n"
                   "(define (label n) (format \"" label " ~a\" n))\n"
                   "(define (panel) (column (text (signal-map (lambda (n) (label n)) count)) (button \"Add\" #:action (lambda () (signal-update! count add1)))))\n"
                   "(define-once w (open-window (reloadable 'panel (panel)) #:title \"Counter\" #:width 300 #:height 200))\n"
                   "(define-once spinning (make-semaphore 0))\n"
                   "(define (spin) (semaphore-post spinning) (let loop () (loop)))\n")
    app))
(write-app! "Count")

(define-values (typed to-prompt) (make-pipe))
(define-values (shown from-prompt) (make-pipe))
(define over (make-semaphore 0))
(define result #f)
(define prompt
  (thread (lambda ()
            (set! result
                  (run-prompt app #:in typed #:out from-prompt
                              (lambda (loaded!) (live-require app) (loaded!) (semaphore-wait over)))))))

;; What it says to line: up to the answer of a second expression, which marks the end
(define marks 0)
(define (type! line) (write-string line to-prompt) (newline to-prompt))
(define (heard-until rx)
  (define all (open-output-string))
  (let loop ()
    (define l (sync/timeout 8 (read-line-evt shown)))
    (cond [(not (string? l)) (error "the prompt said nothing more after" (get-output-string all))]
          [(regexp-match? rx l) (get-output-string all)]
          [else (write-string l all) (newline all) (loop)])))
(define (ask line)
  (set! marks (add1 marks))
  (define mark (format "mark-~a" marks))
  (type! line)
  (type! (format "'~a" mark))
  (string-trim (heard-until (regexp (string-append mark "$"))) "\n" #:left? #f))
(check-regexp-match #rx"evaluated in app.rkt" (begin (type! "'ready") (heard-until #rx"^'ready$")))

(test-case "an expression sees the module's own names, and may change them"
  (check-equal? (ask "secret") "41")
  (check-equal? (ask "(set! secret 42)") "")
  (check-equal? (ask "(label\n secret)") "\"Count 42\"")
  (check-equal? (ask "(define twice (* 2 secret)) twice") "84")
  (check-equal? (ask "(values 1 \"a\")") "1\n\"a\"")
  (check-equal? (ask "(signal-update! count add1)") "1")
  (check-equal? (ask "count") "a signal that holds 1"))

(test-case "elements and windows get numbers, which stay theirs"
  (check-equal? (ask ",windows") "$1 window “Counter”")
  (check-equal? (ask ",find button \"add\"") "$2 button “Add”")
  (check-equal? (ask "(list $2 $1)") "$2 button “Add”\n$1 window “Counter”")
  (check-equal? (ask ",find button \"nothing\"") "nothing")
  (check-regexp-match #rx"label “Count 1” [0-9]+\n *button “Add” [0-9]+ [(].*press" (ask ",tree"))
  (check-equal? (ask ",tree $1") (ask ",tree"))
  (check-regexp-match #rx"min-width +64 +[(]argument[)]" (ask ",props $2"))
  (check-regexp-match #rx"app.rkt:7" (ask ",source $2"))
  (check-regexp-match #rx"nothing has the number [$]99" (ask ",props $99")))

(test-case "what fails is said, and the prompt goes on"
  (check-regexp-match #rx"car: contract violation" (ask "(car 1)"))
  (check-regexp-match #rx"no-such-name" (ask "no-such-name"))
  (check-regexp-match #rx"unexpected" (ask ")"))
  (check-regexp-match #rx"there is no ,foo" (ask ",foo"))
  (check-regexp-match #rx",find ROLE" (ask ",find"))
  (check-equal? (ask "(+ 1 1)") "2"))

(test-case "a reload is seen, and what was a number stays one"
  (write-app! "Number")
  (check-regexp-match #rx"loaded .*app.rkt" (ask ",reload"))
  (check-equal? (ask "(label 1)") "\"Number 1\"")
  (check-equal? (ask "secret") "41")
  (check-regexp-match #rx"label “Number 1”" (ask ",tree"))
  (check-equal? (ask "$1") "$1 window “Counter”")
  (check-equal? (ask ",reload") "nothing changed"))

;; The program spins from a timer, and does by the time this returns: a machine that is slow, or busy with something else of the program's, is waited for.
(define (spin-after! ms)
  (define spinning (dynamic-require app 'spinning))
  (let loop () (when (semaphore-try-wait? spinning) (loop)))
  (check-equal? (ask (format "(void (call-after ~a spin))" ms)) "")
  (check-not-false (sync/timeout 30 spinning) "it spins"))
(define (break-soon!) (thread (lambda () (sleep 0.3) (break-thread prompt))))
(test-case "Control-C ends an evaluation, and the program goes on"
  (break-soon!)
  (check-regexp-match #rx"stopped|user break" (ask "(spin)"))
  (check-equal? (ask "(+ 2 2)") "4"))

(test-case "Control-C ends a wait for a program that is busy, and ,stop what it is busy with"
  (spin-after! 300)
  (break-soon!)
  (type! "(+ 3 3)")
  (check-regexp-match #rx"busy with timer" (heard-until #rx"^stopped"))
  (check-regexp-match #rx"^ended " (ask ",stop"))
  (check-equal? (ask "(+ 3 3)") "6")
  (check-regexp-match #rx"user break" (ask ",errors")))

(test-case ",stop ends a tight loop each time, wherever Racket had stopped it"
  (for ([_ 12])
    (spin-after! 20)
    (sleep 0.04)
    (check-regexp-match #rx"^ended " (ask ",stop"))))

(test-case ",pick gives the element that is pressed, and the window does not get the press"
  (define w (dynamic-require app 'w))
  (type! ",pick")
  (heard-until #rx"Click an element")
  (call-now (lambda () (root-pointer! (window-root w) 'pointer-down 10 30 #:button 'left)))
  (check-regexp-match #rx"^[$][0-9]+ button “Add”\n'picked$" (ask "'picked"))
  (check-equal? (ask "count") "a signal that holds 1"))

(test-case ",bg evaluates elsewhere, and says so when it is done"
  (type! ",bg (begin (sleep 0.05) (* 6 7))")
  (check-equal? (heard-until #rx"bg is done") "42\n"))

(test-case "the end of the input ends it"
  (type! ",quit")
  (check-not-false (sync/timeout 30 prompt))
  (check-eq? result 'quit))
