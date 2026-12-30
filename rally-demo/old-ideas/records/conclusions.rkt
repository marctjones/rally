#lang racket/base
;; What follows from the records by the license rules (../rules/licenses.rkt), and how it is said in words. No window.
(require racket/contract/base racket/list "../base/store.rkt" "../rules/derive.rkt" "../rules/licenses.rkt" "model.rkt")
(provide (contract-out
          [store-facts-for-rules (-> store? (listof list?))]
          [what-follows (-> store? derived?)]
          [conclusions (-> derived? (or/c #f string?) (listof list?))]
          [fact-words (-> store? list? string?)]))

;; ---- from records to facts and back to words --------------------------------------------------------------

;; What is typed in the fields of the records, and nothing else: what is only proposed is no field yet
(define (store-facts-for-rules s)
  (for*/list ([r (in-list (store-things s 'record))] [(k v) (in-hash (thing-fields r))] #:unless (or (eq? k 'table) (equal? v ""))) (list k (thing-id r) v)))
(define (what-follows s) (derive (store-facts-for-rules s) license-rules))

(define (conclusion? f) (memq (car f) '(must ask clash)))
;; What follows about a record: what names it, or for a license, what stands on it. With #f, all.
(define (conclusions d id)
  (define all (filter conclusion? (derived-facts d)))
  (define named (filter (lambda (f) (or (not id) (member id (cdr f)))) all))
  (define found (if (pair? named) named (filter (lambda (f) (ormap (lambda (g) (member id (cdr g))) (stated-behind d f))) all)))
  (append (filter (lambda (f) (not (eq? 'must (car f)))) found) (filter (lambda (f) (eq? 'must (car f))) found)))

(define (fact-words s f)
  (define (name id) (if (and (string? id) (store-thing s id)) (record-title s id) (format "~a" id)))
  (define-values (a b) (values (name (cadr f)) (and (pair? (cddr f)) (name (caddr f)))))
  (case (car f)
    [(must) (format "~a, in ~a: ~a" b a (uncapitalized (cadddr f)))]
    [(ask) (format "~a, in ~a: ~a" b a (uncapitalized (cadddr f)))]
    [(clash) (format "~a: may the licenses of ~a and ~a be joined in one program?" a b (name (cadddr f)))]
    [(goes-out) (format "~a goes out with ~a" b a)]
    [(strong) (format "~a is a strong copyleft license" a)]
    [else
     (define r (store-thing s (cadr f)))
     (define field (and r (findf (lambda (x) (eq? (car f) (field-key x))) (table-fields s (thing-field r 'table)))))
     (if field (format "~a, ~a: ~a" a (field-label field) (value-text s field (caddr f))) (format "~s" f))]))
(define (uncapitalized t) (string-append (string-downcase (substring t 0 1)) (substring t 1)))
