#lang racket/base
(require "temp.rkt" rackunit racket/file racket/list "../rally-demo/old-ideas/card-file/store.rkt" "../rally-demo/old-ideas/card-file/file.rkt")
(define (by who s label f) (store-change s label f #:author who))
(define ada #f) (define note #f) (define link #f)
(define s1 (by "you" (empty-store) "New card" (lambda (s) (define-values (a i) (add-thing s 'person (hasheq 'name "Ada"))) (set! ada i) a)))
(define s2 (by "you" s1 "New note" (lambda (s) (define-values (a i) (add-thing s 'note (hasheq 'text "Ask Ada today"))) (set! note i) a)))
(define s3 (by "Helper" s2 "Link" (lambda (s) (define-values (a i) (add-fact s note 'mentions (ref ada) #:state 'proposed #:why "Her name" #:author "Helper" #:places (list (passage 'text 4 7 "Ada")))) (set! link i) a)))
(define (contents s) (list (store-things s) (store-facts s #:states '(proposed confirmed refused))))
(define (write-text s text #:by [who "you"] #:group [g #f]) (store-change s "Write" (lambda (s) (set-field s note 'text text)) #:author who #:group g))
(define (step-of s who) (step-id (findf (lambda (x) (equal? who (step-author x))) (store-steps s))))

(test-case "a link is known at both ends, and rules get it once it is confirmed"
  (check-equal? (map fact-id (store-facts s3 #:from note)) (list link))
  (check-equal? (map fact-id (store-facts s3 #:to ada)) (list link))
  (check-false (member (list note 'mentions ada) (store-triples s3)))
  (define s4 (by "you" s3 "Accept" (lambda (s) (set-fact-state s link 'confirmed))))
  (check-not-false (member (list note 'mentions ada) (store-triples s4)))
  (check-equal? link (fact-id-of note 'mentions (ref ada))))

(test-case "a passage moves with its text, and its link goes when it is written into"
  (define (place text) (define f (store-fact (write-text s3 text) link)) (and f (map (lambda (p) (list (passage-start p) (passage-end p))) (fact-places f))))
  (check-equal? (place "Please ask Ada today") '((11 14)))
  (check-equal? (place "Ask Ada tomorrow") '((4 7)))
  (check-false (place "Ask Aida today"))
  (check-false (place "")))

(test-case "undo and redo are steps, and go through all in turn"
  (define u1 (store-undo s3))
  (check-false (store-fact u1 link))
  (define u2 (store-undo u1))
  (check-false (store-thing u2 note))
  (define r1 (store-redo u2))
  (check-true (thing? (store-thing r1 note)))
  (define r2 (store-redo r1))
  (check-equal? (contents r2) (contents s3))
  (check-false (store-next-redo r2))
  (check-equal? (contents (store-undo (store-undo (store-undo r2)))) '(() ()))
  (check-equal? (map step-label (store-steps u1)) '("Undo: Link" "Link" "New note" "New card"))
  (check-false (store-next-redo (write-text u1 "x"))))

(test-case "one step from the middle is taken back, or it says what stands in the way"
  (define s4 (by "you" s3 "Rename" (lambda (s) (set-field s ada 'name "Ada Birch"))))
  (define t (store-take-back s4 (step-of s4 "Helper")))
  (check-false (store-fact t link))
  (check-equal? (thing-field (store-thing t ada) 'name) "Ada Birch")
  (check-equal? (store-take-back t (step-of s4 "Helper")) "It is taken back already.")
  (check-equal? (store-take-back s4 (step-id (last (store-steps s4)))) "A later step was built on it: Rename, by you.")
  (check-equal? (store-take-back s4 (step-id (third (store-steps s4)))) "A later step was built on it: Link, by Helper."))

(test-case "a text that was edited since does not hold a link's step in place, and the other way about"
  (define s4 (write-text s3 "Please ask Ada today"))
  (check-false (store-fact (store-take-back s4 (step-of s4 "Helper")) link))
  (define s5 (write-text s2 "Now ask Ada today"))
  (define s6 (by "Helper" s5 "Link" (lambda (s) (define-values (a i) (add-fact s note 'mentions (ref ada) #:places (list (passage 'text 8 11 "Ada")))) a)))
  (define back (store-take-back s6 (step-id (second (store-steps s6)))))
  (check-equal? (map passage-start (fact-places (store-fact back link))) '(4)))

(test-case "typing is one step, another author's is another"
  (define t (for/fold ([s s3]) ([x '("a" "ab" "abc")]) (write-text s x #:group 'typing)))
  (check-equal? (length (store-steps t)) 4)
  (check-equal? (contents (store-undo t)) (contents s3))
  (check-equal? (length (store-steps (write-text t "abcd" #:by "Helper" #:group 'typing))) 5))

(test-case "a thing goes with its links, and all comes back"
  (define gone (by "you" s3 "Delete" (lambda (s) (remove-entry s ada))))
  (check-false (store-fact gone link))
  (check-false (store-thing gone ada))
  (check-equal? (contents (store-undo gone)) (contents s3)))

(test-case "two copies make different ids for things, the same one for a fact, and know what they have seen"
  (define a (write-text s3 "Mine"))
  (define b (by "Ben" (store-fork s3) "New card" (lambda (s) (define-values (n _) (add-thing s 'person (hasheq 'name "Ben"))) n)))
  (check-not-equal? (step-id (car (store-steps a))) (step-id (car (store-steps b))))
  (check-equal? (step-seen (car (store-steps b))) (hash (store-copy s3) (step-number (car (store-steps s3)))))
  (check-equal? (contents (store-from-steps (reverse (store-steps b)))) (contents b)))

(test-case "a file gives back the same store, and refuses what is none"
  (define path (make-temporary-file "store~a.json"))
  (define s (store-undo s3))
  (write-store! s3 path)
  (check-equal? (contents (read-store path)) (contents s3))
  (write-store! s path)
  (check-true (store-same? (read-store path) s))
  (check-equal? (contents (store-redo (read-store path))) (contents s3))
  (display-to-file "[1, 2" path #:exists 'truncate)
  (check-exn #rx"can't be read" (lambda () (read-store path)))
  (define (one-change . fields) (format "{\"format\": \"rally-demo-store 2\", \"steps\": [{\"id\": \"a-1\", \"copy\": \"a\", \"number\": 1, \"seen\": {}, \"label\": \"\", \"author\": \"\", \"time\": 0, \"role\": \"change\", \"undoes\": null, \"changes\": [~a]}]}" (car fields)))
  (display-to-file (one-change "{\"id\": \"x\", \"field\": \"subject\", \"before\": null, \"after\": \"y\"}") path #:exists 'truncate)
  (check-exn #rx"subject of x is not right" (lambda () (read-store path)))
  (delete-file path))
