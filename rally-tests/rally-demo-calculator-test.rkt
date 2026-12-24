#lang racket/base
;; The calculator (rally-demo/apps/calculator.rkt) in a window of the headless host: its buttons, the keyboard, and Copy and
;; Paste. How it calculates is tested in the module itself.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/string "../rally-demo/apps/calculator.rkt" "../rally/private/windows/window.rkt" "../rally/private/entry/test-kit.rkt" "../rally/private/mechanisms/accessibility.rkt")

(define w (open-calculator))
(define (turns) (for ([_ 4]) (run-host-step!)))
(define (click-all! . names) (for ([n (in-list names)]) (click! (find w #:role 'button #:name n))))
(define (says? s) (pair? (find-all w #:role 'label #:name s)))

(test-case "the buttons"
  (click-all! "1" "2" "Add")
  (check-true (says? "12 +") "what waits is shown above")
  (click-all! "0" "Point" "5" "Equals")
  (check-true (says? "12.5"))
  (click-all! "Clear")
  (check-true (says? "0")))

(test-case "the keyboard, + as a main keyboard sends it, with Shift, and as a number pad does, before anything has the focus"
  (type! w "1200*2")
  (headless-window-key! w #\+ #:mods '(shift)) (type! w "7+1") (press! w 'backspace) (type! w "3") (press! w 'enter)
  (check-true (says? "2,410"))
  (press! w 'escape)
  (check-true (says? "0")))

(test-case "the memory's buttons wait until there is something in it"
  (define (ready? name) (null? (find-all w #:name name #:states '(disabled))))
  (check-false (ready? "Recall memory"))
  (click-all! "7" "Store in memory")
  (check-true (ready? "Recall memory"))
  (click-all! "Clear" "Recall memory")
  (check-true (says? "7"))
  (click-all! "Clear memory" "Clear")
  (check-false (ready? "Recall memory")))

(test-case "Copy gives the number without its commas; Paste takes one with them"
  (type! w "1234567") (press! w '(meta #\c)) (turns)
  (check-equal? (wait-for-answer request-clipboard-text) "1234567")
  (set-clipboard-text! " 2,000.5\n") (press! w '(meta #\v)) (turns)
  (check-true (says? "2,000.5"))
  (set-clipboard-text! "not a number") (press! w '(meta #\v)) (turns)
  (check-true (says? "2,000.5")))
