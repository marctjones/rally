#lang racket/base
;; The past of a work, and two copies brought together, without a window.
(require rackunit racket/list "../rally/work.rkt" "../rally-demo/old-ideas/base/things.rkt" "../rally-demo/old-ideas/base/past.rkt" "../rally-demo/old-ideas/base/copies.rkt")
(define-values (v0 a) (add-thing no-things 'card (hasheq 'title "Lease" 'note "")))
(define-values (v1 b) (add-thing v0 'card (hasheq 'title "Boat")))
(define start (work-change (work no-things) "Begin" (lambda (_) v1) #:author "Ann"))
(define (put w id field value who) (work-change w (format "Edit ~a" field) (lambda (v) (set-field v id field value)) #:author who))
(define (copy w) (jsexpr->work (work->jsexpr w)))      ; as another computer reads it

(test-case "each moment has the value as it was, also one that was taken back"
  (define w (put (put start a 'title "Rent" "Ann") a 'note "Soon" "Ben"))
  (check-equal? (map moment-label (work-past w)) '("Edit note" "Edit title" "Begin"))
  (check-equal? (store-value (moment-value (second (work-past w))) a 'note) "")
  (check-equal? (store-value (moment-before (second (work-past w))) a 'title) "Lease")
  (check-true (moment-changed? (second (work-past w)) a 'title))
  (check-false (moment-changed? (second (work-past w)) a 'note))
  (define w2 (work-take-back w (moment-id (second (work-past w)))))
  (check-equal? (map moment-stands? (work-past w2)) '(#f #t #f #t))
  (check-equal? (moment-undoes (first (work-past w2))) (list (moment-id (second (work-past w)))))
  (check-equal? (moment-touched (first (work-past w2))) (list a)))
(test-case "what only the other copy changed comes over, and what both changed is told"
  (define ours (put (put start a 'title "Rent" "Ann") a 'note "Ours" "Ann"))
  (define theirs (put (put (copy start) a 'title "Lease 2" "Ben") b 'title "Ship" "Ben"))
  (define-values (v n clashes) (bring-together ours theirs))
  (check-equal? n 2)
  (check-equal? (map (lambda (id f) (store-value v id f)) (list a a b) '(title note title)) '("Rent" "Ours" "Ship"))
  (check-equal? clashes (list (clash a 'title "Rent" "Lease 2" "Ben"))))
(test-case "a thing that one removed and the other changed is told, and one that nobody touched goes"
  (define ours (put start a 'title "Rent" "Ann"))
  (define theirs (work-change (copy start) "Delete" (lambda (v) (remove-thing (remove-thing v a) b)) #:author "Ben"))
  (define-values (v _ clashes) (bring-together ours theirs))
  (check-false (store-thing v b))
  (check-equal? (map (lambda (c) (list (clash-id c) (clash-field c) (clash-theirs c))) clashes) (list (list a #f 'absent))))
(test-case "the same copy again, and one with nothing in common"
  (define theirs (put (copy start) b 'title "Ship" "Ben"))
  (define-values (v _n _c) (bring-together start theirs))
  (define ours (work-change start "Bring in" (lambda (_) v) #:author "Ben"))
  (define-values (again _n2 c2) (bring-together ours theirs))
  (check-equal? again v) (check-equal? c2 '())
  (define-values (x id) (add-thing no-things 'card (hasheq 'title "Other")))
  (define-values (both n c) (bring-together ours (work-change (work no-things) "Begin" (lambda (_) x) #:author "Cy")))
  (check-equal? (length (store-things both)) 3) (check-equal? (list n c) '(1 ())))
