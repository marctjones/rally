#lang racket/base
;; Scripts in Fieldbook: its commands from the prompt, in the file and in a what-if.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/list (except-in "../rally/main.rkt" step-number) (except-in "../rally/test.rkt" state/c) "../rally/work.rkt" "../rally-kit/scripting.rkt" "../rally-kit/console.rkt"
         "../rally-demo/old-ideas/base/things.rkt" "../rally-demo/old-ideas/base/past.rkt" "../rally-demo/old-ideas/fieldbook/model.rkt" "../rally-demo/old-ideas/fieldbook/making.rkt" "../rally-demo/old-ideas/fieldbook/sample.rkt" "../rally-demo/old-ideas/fieldbook/book.rkt"
         "../rally-demo/old-ideas/fieldbook/worlds.rkt" "../rally-demo/old-ideas/fieldbook/scripts.rkt" "../rally-demo/old-ideas/fieldbook/fieldbook.rkt")

(define-values (ws w) (open-fieldbook (sample-fieldbook)))
(define b (worlds-file ws))
(define s (book-scripting b (lambda () (list w))))
(define answer 1)
(define asked 0)
(current-choice-answer (lambda (_message _buttons) (set! asked (add1 asked)) answer))
;; what the prompt said to a script, once it has ended
(define (said s script)
  (define idle? (lambda () (not (signal-peek (scripting-running? s)))))
  (transcript-clear! (scripting-transcript s))
  (check-true (scripting-run! s script))
  (wait-until w idle? #:what script #:timeout 30)
  (transcript-text (scripting-transcript s)))
(define (value b record label) (define v (now b)) (define t (table-called v "Repairs")) (record-text v (store-thing v (record-called v t record)) (field-called v t label)))
(define (steps b) (length (work-past (signal-peek (book-state b)))))

(test-case "no script runs before the person turned it on and said yes"
  (signal-set! (book-panel b) 'scripts)
  (define (the-switch) (find w #:name "Scripting in Fieldbook"))
  (check-false (scripting-run! s "(tables)"))
  (click! (the-switch))
  (wait-until w (lambda () (= asked 1)))
  (check-false (signal-peek (scripting-on? s)))
  (set! answer 0)
  (click! (the-switch))
  (wait-until w (lambda () (signal-peek (scripting-on? s))))
  (check-not-false (find w #:name "Console")))

(test-case "a script reads the file and changes nothing by it"
  (define before (now b))
  (check-regexp-match #rx"[(]\"Repairs\" \"Customers\" \"Parts\"[)]" (said s "(tables)"))
  (check-regexp-match #rx"\"Hourly rate\"" (said s "(fields \"Repairs\")"))
  (check-regexp-match #px"(?m:^8$)" (said s "(length (records \"Repairs\"))"))
  (check-regexp-match #px"(?m:^5$)" (said s "(length (records \"Repairs\" \"Status is not Done\"))"))
  (check-regexp-match #rx"276.65" (said s "(value-of '(\"Repairs\" \"New frets\") \"Total\")"))
  (check-regexp-match #rx"10.5" (said s "(value-of '(\"Repairs\" \"New frets\") \"Hours * 2\")"))
  (check-regexp-match #rx"nothing is called Hurry" (said s "(records \"Repairs\" \"Hurry\")"))
  (check-eq? (now b) before))

(test-case "a script does what the menus do, and is refused where they are"
  (define n (steps b))
  (said s "(for ([r (records \"Repairs\" \"Status is not Done\")]) (set-value r '(\"Repairs\" \"Hourly rate\") \"60\"))")
  (check-equal? (value b "New frets" "Hourly rate") "60")
  (check-not-equal? (value b "Loose neck" "Hourly rate") "60")
  (check-equal? (- (steps b) n) 5)
  (check-regexp-match #rx"The records are called by this field" (said s "(remove-field '(\"Repairs\" \"Repair\"))")))

(test-case "in a what-if a script changes that alone, and to keep it is one step"
  (define before (now b))
  (try-in-one! ws "By a script" (lambda (o) (new-record! o (table-called (now o) "Customers") "Juno Falk")))
  (define other (world-book (first (signal-peek (worlds-others ws)))))
  (define in-other (book-scripting other (lambda () (list w))))
  (check-true (signal-peek (scripting-on? in-other)))
  (said in-other "(for ([r (records \"Repairs\")]) (set-value r '(\"Repairs\" \"Hourly rate\") \"70\"))")
  (check-equal? (value other "Loose neck" "Hourly rate") "70")
  (check-eq? (now b) before)
  (define n (steps b))
  (keep-world! ws (first (signal-peek (worlds-others ws))))
  (check-equal? (value b "Loose neck" "Hourly rate") "70")
  (check-equal? (- (steps b) n) 1))
