#lang racket/base
;; What follows by rules, its reasons, and the sample rules for licenses.
(require rackunit racket/list "derive.rkt" "licenses.rkt")

(define-rule near "What is next to a place can be reached from it." (reach A B) (next A B))
(define-rule far "What can be reached from there can be reached from here." (reach A C) (next A B) (reach B C))

(test-case "everything that follows is found, and a circle ends"
  (define d (derive '((next a b) (next b c) (next c a)) (list near far)))
  (check-equal? (length (derived-facts d)) 9)
  (check-true (derived-fact? d '(reach a a)))
  (check-false (derived-fact? d '(next a b)) "what was stated does not follow"))
(test-case "the reasons are the shortest, and never lead back to the fact"
  (define d (derive '((next a b) (next b c) (next c a) (next a c)) (list near far)))
  (check-equal? (reason-from (why d '(reach a c))) '((next a c)))
  (define (walk f above)
    (check-false (member f above))
    (define r (why d f))
    (when r (for ([g (reason-from r)]) (walk g (cons f above)))))
  (for ([f (derived-facts d)]) (walk f '())))
(test-case "the stated facts behind one that follows"
  (define d (derive '((next a b) (next b c)) (list near far)))
  (check-equal? (stated-behind d '(reach a c)) '((next a b) (next b c))))
(test-case "nothing follows from nothing" (check-equal? (derived-facts (derive '() license-rules)) '()))

;; ---- licenses
(define (component id use license [changed #f] [product "app"]) `((product ,id ,product) (use ,id ,use) (license ,id ,license) (changed ,id ,changed)))
(define (license id reach [notice #t] [mark #f]) `((reach ,id ,reach) (notice ,id ,notice) (mark ,id ,mark)))
(define licenses (append (license "mit" "Nothing") (license "apache" "Nothing" #t #t) (license "mpl" "Its files") (license "gpl2" "The whole program" #t #t)
                         (license "agpl" "The whole program, also over a network" #t #t) (license "none" "Not known" #f)
                         '((clash-with "gpl2" "apache"))))
(define out '((handed-out "app" #t) (served "app" #f)))
(define at-home '((handed-out "app" #f) (served "app" #t)))
(define (follows . facts) (filter (lambda (f) (memq (car f) '(must ask clash))) (derived-facts (derive (apply append licenses facts) license-rules))))
(define (what facts) (sort (map last facts) string<?))

(test-case "a permissive license asks for its notice, and only when copies go out"
  (check-equal? (what (follows out (component "c" "Linked in" "mit"))) '("Include its copyright notice and license text"))
  (check-equal? (follows at-home (component "c" "Linked in" "mit" #t)) '())
  (check-equal? (follows out (component "c" "Only builds it" "gpl2" #t)) '()))
(test-case "a change is to be marked where the license asks for that"
  (check-equal? (what (follows out (component "c" "Linked in" "apache" #t))) '("Include its copyright notice and license text" "Say that you changed it"))
  (check-equal? (length (follows out (component "c" "Linked in" "mit" #t))) 1))
(test-case "strong copyleft: the source, and a question when it is linked in"
  (check-equal? (what (follows out (component "c" "Linked in" "gpl2")))
                '("Does the whole product come under its license?" "Include its copyright notice and license text" "Offer its complete source"))
  (check-equal? (what (follows out (component "c" "Runs beside it" "gpl2"))) '("Include its copyright notice and license text" "Offer its complete source")))
(test-case "over a network only a changed component counts"
  (check-equal? (follows at-home (component "c" "Linked in" "agpl" #f)) '())
  (check-equal? (what (follows at-home (component "c" "Linked in" "agpl" #t))) '("Offer the changed source to those who use it over the network"))
  (check-equal? (follows at-home (component "c" "Linked in" "gpl2" #t)) '()))
(test-case "two licenses that do not go together, in one product"
  (define both (append (component "a" "Linked in" "apache") (component "g" "Linked in" "gpl2")))
  (check-not-false (member '(clash "app" "g" "a") (follows out both)))
  (check-false (assq 'clash (follows out (component "a" "Linked in" "apache") (component "g" "Runs beside it" "gpl2")))))
(test-case "a license that is not known"
  (check-equal? (length (follows out (component "c" "Linked in" "none"))) 1))
