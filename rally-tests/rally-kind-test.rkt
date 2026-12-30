#lang racket/base
;; Kinds of things (rally #706; docs/DESIGN.md section 11), through the public modules
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list rally/objects rally rally/owners (except-in rally/test text-run))

(struct bill (number client) #:transparent)
(define books (hash 'mine (list (bill 1 "Birch") (bill 2 "Okafor")) 'theirs (list (bill 1 "Voss"))))
(define (find-bill number place) (findf (lambda (b) (eqv? (bill-number b) number)) (hash-ref books place '())))
(define bills (kind 'bill bill? #:label bill-client #:key bill-number #:find find-bill))
(define birch (first (hash-ref books 'mine)))

(test-case "a thing has a label and a key, and the key leads back to it"
  (check-equal? (kind-name bills) 'bill)
  (check-true (kind-of? bills birch)) (check-false (kind-of? bills "Birch"))
  (check-equal? (kind-label bills birch) "Birch")
  (check-eq? (kind-find bills (kind-key bills birch) 'mine) birch)
  (check-false (kind-find bills 9 'mine)))
(test-case "the place says which document is meant"
  (check-equal? (bill-client (kind-find bills 1 'theirs)) "Voss"))
(test-case "without a key a kind is known on the screen alone"
  (define plain (kind 'plain bill?))
  (check-false (kind-keyed? plain)) (check-true (kind-keyed? bills))
  (check-exn #rx"has a #:key" (lambda () (kind-key plain birch)))
  (check-exn #rx"come together" (lambda () (kind 'half bill? #:key bill-number))))
(test-case "what is of another kind, and what the kind's own procedures get wrong, is said"
  (check-exn #rx"not of this kind" (lambda () (kind-label bills "Birch")))
  (check-exn #rx"#:find" (lambda () (kind-find (kind 'odd bill? #:key bill-number #:find (lambda (k p) "no bill")) 1 'mine)))
  (check-exn #rx"#:key" (lambda () (kind-key (kind 'odd bill? #:key values #:find find-bill) birch))))
(test-case "a key is plain data"
  (for ([v (list "a" 'a 1 1/2 2.5 #t '(1 ("a" b)))]) (check-true (key-data? v)))
  (for ([v (list +inf.0 +nan.0 1+2i birch (vector 1) (cons 1 2))]) (check-false (key-data? v))))
(test-case "its procedures run as the code that made it"
  (define o (make-owner "Add-on"))
  (define seen '())
  (define theirs (call-as-owner o (lambda () (kind 'theirs bill? #:label (lambda (b) (set! seen (cons (current-owner) seen)) "x")))))
  (kind-label theirs birch)
  (check-equal? seen (list o)))
(test-case "a command takes a thing of a kind"
  (define done '())
  (define pay (command 'pay "Pay" #:takes (list (need bills "Which bill?")) #:run (lambda (b) (set! done (cons b done)))))
  ;; in the program's own words for a place
  (command-run-on pay 'mine (list birch))
  (check-equal? done (list birch))
  (check-exn #rx"does not take this thing" (lambda () (command-run-on pay 'mine (list "Birch")))))

(test-case "what is shown may be old: the command gets the thing as it is now, and says so when it is gone"
  (define now (list (bill 1 "Birch & Sons")))
  (define seen '())
  (define places '())
  (define k (kind 'bill bill? #:key bill-number #:find (lambda (n place) (findf (lambda (b) (eqv? (bill-number b) n)) now))))
  (define pay (command 'pay "Pay" #:takes (list (need k "Which bill?")) #:enabled? (lambda (b) (set! seen (cons b seen)) (set! places (cons (current-place) places)) #t)
                       #:run (lambda (b) (set! places (cons (current-place) places)) (bill-client b))))
  (check-equal? (command-run-on pay 'here (list birch)) "Birch & Sons" "it gives what the procedure gives")
  (check-equal? (remove-duplicates seen) now)
  (check-equal? (remove-duplicates places) '(here))
  (set! now '())
  (check-equal? (off-because-why (command-run-on pay 'here (list birch))) "This is no longer there")
  (check-equal? (current-place) #f))

(define (labelled w name) (find w #:role 'button #:name name))
(test-case "a command goes where an action goes, and knows where it was run from"
  (define said '())
  (define hello (command 'hello "Hello" #:keys '((meta #\j)) #:help "Says hello" #:run (lambda () (set! said (cons (current-place) said)))))
  (check-true (action? hello))
  (check-equal? (command-help hello) "Says hello")
  (check-equal? (action-keys hello) '((meta #\j)))
  (define w (open-window (column (button "Go" #:action hello) (toolbar hello))))
  (set-menu-bar! (menu-bar (bar-menu "&Say" hello)))
  (click! (labelled w "Go"))
  (click! (labelled w "Hello"))
  (press! w '(meta #\j))
  (check-equal? (length said) 3)
  (check-true (andmap element? (take-right said 2)) "a button is a place")
  (window-close! w))
(test-case "in a button, a command works on the thing that the keyboard is on, and asks where there is none"
  (define paid '())
  (define pay (command 'pay "Pay" #:takes (list (need bill? "Which bill?")) #:run (lambda (b) (set! paid (cons (bill-client b) paid)))))
  (check-equal? (length (command-takes pay)) 1)
  (check-equal? (need-prompt (first (command-takes pay))) "Which bill?")
  (define w (open-window (column (list-view #:key 'bills #:name "Bills" #:height 80 #:source (list-source (hash-ref books 'mine) #:key bill-number #:label bill-client #:presents values) #:selected 2)
                                 (button "Pay it" #:action pay))))
  (click! (labelled w "Pay it"))
  (check-true (asking-for-object? w))
  (window-close! w))
