#lang racket/base
;; Kinds of things (rally #706; docs/DESIGN.md section 11), through the public modules
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list rally/objects rally rally/owners (except-in rally/test text-run))

(struct bill (number client) #:transparent)
(define books (hash 'mine (list (bill 1 "Birch") (bill 2 "Okafor")) 'theirs (list (bill 1 "Voss"))))
(define (find number place) (findf (lambda (b) (eqv? (bill-number b) number)) (hash-ref books place '())))
(define bills (kind 'bill bill? #:label bill-client #:key bill-number #:find find))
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
  (check-exn #rx"#:key" (lambda () (kind-key (kind 'odd bill? #:key values #:find find) birch))))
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
  (define w (open-window (column (text "x"))))
  (command-run-on pay w (list birch))
  (check-equal? done (list birch))
  (check-exn #rx"does not take this thing" (lambda () (command-run-on pay w (list "Birch"))))
  (window-close! w))
