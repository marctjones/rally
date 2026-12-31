#lang racket/base
(require rackunit json racket/list racket/port "../rally/work.rkt" (only-in "../rally/main.rkt" off-because?) "../rally-demo/old-ideas/base/things.rkt")
(define-values (v1 a) (add-thing no-things 'card (hasheq 'title "Lease" 'pages 3)))
(define-values (v2 b) (add-thing v1 'note (hasheq 'title "Ask")))
(define-values (v3 c) (add-thing v2 'card (hasheq 'title "Deed")))
(define (titles v [kind #f]) (map (lambda (t) (thing-field t 'title)) (store-things v kind)))

(test-case "things come in the order in which they were made, by kind"
  (check-equal? (titles v3) '("Lease" "Ask" "Deed"))
  (check-equal? (titles v3 'card) '("Lease" "Deed"))
  (check-equal? (titles v3 '(note card)) '("Lease" "Ask" "Deed"))
  (check-equal? (store-thing v3 b) (thing b 'note (hasheq 'title "Ask")))
  (check-equal? (store-value v3 a 'none) 'absent)
  (check-false (store-thing (remove-thing v3 b) b)))
(test-case "what is set to what it holds is the very same value"
  (check-eq? (set-field v3 a 'pages 3) v3)
  (check-exn #rx"no such thing" (lambda () (set-field v3 "x" 'pages 3)))
  (check-exn exn:fail:contract? (lambda () (set-field v3 a 'kind "x"))))

(define w0 (work-change (work no-things) "One" (lambda (v) (let-values ([(v _) (add-thing v 'card (hasheq 'title "One"))]) v))))
(define one (thing-id (first (store-things (work-value w0)))))
(define w1 (work-change w0 "Two" (lambda (v) (let-values ([(v _) (add-thing v 'card (hasheq 'title "Two"))]) v)) #:author "Helper"))
(define w2 (work-change w1 "Rename" (lambda (v) (set-field v one 'title "First"))))
(define (step-of w label) (work-step-id (findf (lambda (s) (equal? label (work-step-label s))) (work-steps w))))
(test-case "an earlier step is taken back by itself, or says that a later one needs it"
  (check-equal? (titles (work-value (work-take-back w2 (step-of w2 "Two")))) '("First"))
  (check-true (off-because? (work-take-back-off w2 (step-of w2 "One")))))

(define (through j) (with-input-from-string (jsexpr->string j) read-json))
(test-case "the file has the things and the steps, and a copy without steps has no trace of them"
  (define back (jsexpr->work (through (work->jsexpr w2))))
  (check-equal? (work-value back) (work-value w2))
  (check-equal? (map work-step-label (work-steps back)) '("Rename" "Two" "One"))
  (check-equal? (titles (work-value (work-undo (work-undo back)))) '("One"))
  (define bare (jsexpr->string (work->jsexpr (work-forget-steps w2))))
  (check-false (regexp-match? #rx"One" bare))
  (check-equal? (work-steps (jsexpr->work (string->jsexpr bare))) '()))
(test-case "a file that is not right is refused in words, and steps that don't fit are left out"
  (define j (through (work->jsexpr w2)))
  (define (refused j) (with-handlers ([exn:fail:user? exn-message]) (jsexpr->work j)))
  (check-regexp-match #rx"does not say" (refused (hasheq)))
  (define things (hash-ref j 'things))
  (define (with t) (hash-set j 'things (list t)))
  (check-regexp-match #rx"twice" (refused (hash-set j 'things (append things things))))
  (check-regexp-match #rx"kind is missing" (refused (with (hash-remove (first things) 'kind))))
  (check-regexp-match #rx"order is not right" (refused (with (hash-set (first things) 'order "1"))))
  (check-regexp-match #rx"fields is not right" (refused (with (hash-set (first things) 'fields (hasheq 'kind "x")))))
  (check-equal? (work-steps (jsexpr->work (hash-set j 'things (list (first things))))) '())
  (check-exn #rx"Not that" (lambda () (jsexpr->work j #:check (lambda (_) "Not that.")))))
