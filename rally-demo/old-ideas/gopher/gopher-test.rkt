#lang racket/base
(require rackunit racket/list racket/port racket/string racket/tcp "protocol.rkt" "cards.rkt" "../base/store.rkt" "../card-file/sample.rkt" "../card-file/model.rkt" "records.rkt"
         (prefix-in r: "../records/sample.rkt") (only-in "../records/what-follows.rkt" propose-samples))
(define s (sample-store "2026-12-30" #:time 1798600000))
(define (id-of name) (thing-id (find-card s name)))
(define (labels r) (map item-label r))
(define (all-served store)       ; every page that can be reached from the first one, as one text
  (define answer (cards-answer store))
  (let loop ([left '("")] [seen (hash)] [out '()])
    (cond [(null? left) (string-join out "\n")]
          [(hash-ref seen (car left) #f) (loop (cdr left) seen out)]
          [else (define r (answer (car left) "Dana"))
                (loop (append (if (list? r) (for/list ([i r] #:unless (eq? 'info (item-type i))) (item-selector i)) '()) (cdr left)) (hash-set seen (car left) #t)
                      (append (if (list? r) (labels r) (list r)) out))])))

(test-case "a client walks the menus over TCP"
  (define server (serve (cards-answer s)))
  (define root (address "127.0.0.1" (server-port server) 'menu "" ""))
  (define top (fetch root))
  (define people (findf (lambda (i) (equal? "People (3)" (item-label i))) top))
  (define dana (car (fetch (item-address people root))))
  (check-equal? (item-label dana) "Dana Reyes")
  (define card (fetch (item-address dana root)))
  (check-not-false (member "[ ] Ask Dana Reyes for the nine Apache-2.0 notices by Monday" (labels card)))
  (check-equal? (fetch (struct-copy address root [type 'text] [selector (item-selector (findf (lambda (i) (equal? "Note" (item-label i))) card))]))
                "Dana Reyes\n\nKnows what is in the boot loader. Best before ten.")
  (check-equal? (cdr (labels (fetch (struct-copy address root [type 'search] [selector "/search"] [query "packet kite"])))) '("Lena Vogt" "Packet Kite relicensing"))
  (check-equal? (map item-type (fetch (struct-copy address root [selector "/nothing"]))) '(error))
  (server-close! server)
  (check-exn #rx"Nobody answers" (lambda () (fetch root))))

(test-case "a private card is nowhere in what is served"
  (check-true (string-contains? (all-served s) "Lena Vogt"))
  (define closed (set-card s (id-of "Lena Vogt") 'private #t))
  ;; other notes still say what their writers wrote in them; the card, its links, its lines and what follows from it are gone
  (define said (all-served closed))
  (check-false (string-contains? said "Maintains Packet Kite"))
  (check-equal? (length (regexp-match* #rx"Lena Vogt" said)) 1)
  (check-true (string-contains? said "People (2)")))

(test-case "what is only proposed is not told"
  (define line (thing-id (first (store-things s 'line))))
  (define s1 (suggest s line 'about (id-of "MIT License") "A guess" "Helper"))
  (check-equal? (all-served s1) (all-served s)))

(test-case "what follows has its reasons down to the cards"
  (define r ((cards-answer s) (format "/why/should-know/~a/~a" (id-of "Dana Reyes") (id-of "GNU GPL version 2")) ""))
  (check-regexp-match #rx"^Dana Reyes should know GNU GPL version 2\n" r)
  (check-regexp-match #rx"the note of Fernhill firmware 3 names Dana Reyes   \\(in the cards\\)" r)
  (check-false ((cards-answer s) "/why/kind/a/b" ""))
  (check-false ((cards-answer s) "/why/should-know/x/y" "")))

(test-case "a strange server can't put anything odd in a menu, and a slow one is given up"
  (define (answering bytes)
    (define l (tcp-listen 0 4 #t "127.0.0.1"))
    (define-values (_a port _b _c) (tcp-addresses l #t))
    (thread (lambda () (define-values (in out) (tcp-accept l)) (read-line in) (when bytes (write-bytes bytes out) (close-output-port out)) (unless bytes (sleep 5))))
    (address "127.0.0.1" port 'menu "" ""))
  (check-equal? (fetch (answering #"1ok\e[31m\t/a\t127.0.0.1\t70\r\n1bad\t/a\thost name\t70\r\n1bad\t/a\th\t99999\r\nnonsense\r\n1last\t/b\th\t70\r\n.\r\n1after\t/\th\t70\r\n"))
                (list (item 'menu "ok [31m" "/a" "127.0.0.1" 70 #f) (item 'menu "last" "/b" "h" 70 #f)))
  (check-exn #rx"too long" (lambda () (fetch (answering (make-bytes 1000100 65)))))
  (check-exn #rx"takes too long" (lambda () (fetch (answering #f) #:seconds 0.3))))

(test-case "a dot in a text is no end of it, and addresses are read back"
  (define server (serve (lambda (_s _q) "one\n.\n.two")))
  (check-equal? (fetch (address "127.0.0.1" (server-port server) 'text "/x" "")) "one\n.\n.two")
  (server-close! server)
  (for ([a (list (address "127.0.0.1" 7070 'menu "" "") (address "localhost" 70 'search "/search" "two words"))]) (check-equal? (string->address (address->string a)) a))
  (check-equal? (string->address "127.0.0.1:7070") (address "127.0.0.1" 7070 'menu "" ""))
  (check-false (string->address "http://example.org/")))

(test-case "a record is served as its form, with links to follow, and with what follows from it"
  (define store (propose-samples (r:sample-store)))
  (define server (serve (records-answer store)))
  (define (get selector [type 'menu]) (fetch (address "127.0.0.1" (server-port server) type selector "")))
  (define quarry (get (string-append "/record/" (r:record-named store "Quarry"))))
  (check-equal? (item-label (car quarry)) "Name: Quarry")
  (check-equal? (item-box (car quarry)) '(0 0 8 1))
  (define license (findf (lambda (i) (equal? "License: GPL-2.0-only" (item-label i))) quarry))
  (check-not-false (member "Quarry" (labels (get (item-selector license)))))                ; the license names it back
  (define ask (findf (lambda (i) (regexp-match? #rx"whole product come under" (item-label i))) quarry))
  (check-regexp-match #rx"because: When a strong copyleft component.*GPL-2.0-only.*\\(typed in the records\\)" (get (item-selector ask) 'text))
  ;; Harbor is only said by the assistant to be changed
  (define harbor (labels (get (string-append "/record/" (r:record-named store "Harbor")))))
  (check-not-false (member "We changed it: No" harbor))
  (check-equal? (map item-type (get "/why/nothing")) '(error))
  (server-close! server))
