#lang racket/base
;; The browser's window over a served card file, on a host without a screen.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list "../../../rally/main.rkt" "../../../rally/test.rkt" "browser.rkt" (except-in "protocol.rkt" menu document search info) "cards.rkt" "../card-file/sample.rkt")
(define cards (cards-answer (sample-store "2026-12-30" #:time 1798600000)))
(define asked '())
(define server (serve (lambda (s q) (set! asked (cons s asked)) (if (equal? s "/away") (list (item 'menu "Far away" "" "example.org" 70 #f)) (cards s q)))))
(define b (open-browser #:programs (list (item 'menu "Card File" "" "127.0.0.1" (server-port server) #f))))
(define w (browser-window b))
(define (list-named name) (first (find-all w #:name name #:role 'list)))
(define (choose! name label) (wait-until w (lambda () (pair? (find-all w #:name label)))) (click! (first (find-all (list-named name) #:name label))))
(define (shows? label) (wait-until w (lambda () (pair? (find-all w #:name label)))) #t)

(test-case "choosing shows what a line leads to, and Return goes there"
  (choose! "Here" "Card File")
  (check-true (shows? "People (3)"))
  (press! w 'enter)
  (choose! "Here" "People (3)")
  (check-true (shows? "Dana Reyes"))
  (press! w 'enter)
  (check-equal? (address-selector (signal-peek (browser-here b))) "/kind/person")
  (choose! "Here" "Dana Reyes")
  (check-true (shows? "[ ] Ask Dana Reyes for the nine Apache-2.0 notices by Monday"))
  (press! w '(meta #\[))
  (check-equal? (address-selector (signal-peek (browser-here b))) "")
  (press! w '(meta #\]))
  (check-equal? (address-selector (signal-peek (browser-here b))) "/kind/person"))

(test-case "a text shows with its reasons, and a search finds"
  (press! w '(meta #\[))
  (choose! "Here" "Search the cards")
  (define field (find w #:role 'text-input #:name "Search for"))
  (type! field "packet kite")
  (press! field 'enter)
  (check-true (shows? "Lena Vogt"))
  (choose! "Here" "What follows by rules")
  (check-true (shows? "Dana Reyes is in Fernhill firmware 3"))
  (press! w 'enter)
  (choose! "Here" "Dana Reyes is in Fernhill firmware 3")
  (check-true (wait-until w (lambda () (pair? (find-all w #:name #rx"because: Whoever is named in a matter's note")))) ))

(test-case "a line that leads to another computer is not asked"
  ((browser-go! b) (address "127.0.0.1" (server-port server) 'menu "/away" ""))
  (choose! "Here" "Far away")
  (check-true (shows? "This leads to another computer, example.org. It was not asked: turn on Ask Other Computers first.")))

(test-case "asking again asks the program anew, and a program that is gone is said so"
  (define before (length asked))
  (press! w '(meta #\r))
  (wait-until w (lambda () (> (length asked) before)))
  (server-close! server)
  (press! w '(meta #\r))
  (check-true (shows? (format "Nobody answers at 127.0.0.1:~a. Is that program running, and does it share?" (server-port server)))))
