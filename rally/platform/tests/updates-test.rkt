#lang racket/base
;; rally/platform/updates without a network: how versions compare, and what a release's file may hold.
(require rackunit rally/platform/updates)

(test-case "versions compare by their numbers"
  (check-true (version<? "1.9" "1.10"))
  (check-true (version<? "1" "1.0.1"))
  (check-false (version<? "1.0" "1"))
  (check-false (version<? "2.0" "1.9")))

(define (read-it s) (read-release (open-input-string s)))
(test-case "a release's file"
  (check-equal? (read-it "{\"version\": \"1.2\", \"page\": \"https://example.org/tasks\"}") (release "1.2" "https://example.org/tasks" ""))
  (for ([bad (in-list '("" "[]" "{\"version\": \"1.2\"}" "{\"version\": \"1.2\", \"page\": \"http://example.org\"}"
                        "{\"version\": \"new\", \"page\": \"https://example.org\"}" "{\"version\""))])
    (check-exn #rx"read-release" (lambda () (read-it bad)) bad)))
