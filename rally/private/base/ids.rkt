#lang racket/base
;; Ids (layer 0; rally #780): one counter for all that Rally numbers in a process, elements and signals among them. Trees and signals may
;; be made on any thread, also on those that run beside the others on a core of their own, so the counter moves on in one step that
;; no two threads can take together. The ids of one thread grow in the order it made things.
;;
;;   (next-id!) -> exact-positive-integer?
(provide next-id!)

(define last (box 0))
;; On ARM box-cas! may fail with nobody else at the box (rally #511): the loop covers that too.
(define (next-id!)
  (define n (unbox last))
  (define next (add1 n))
  (if (box-cas! last n next) next (next-id!)))

(module+ test
  (require rackunit)
  (test-case "ids grow, and threads on cores of their own get no id twice"
    (define a (next-id!))
    (check-true (< a (next-id!)))
    (define each 50000)
    (define got (for/list ([_ 4]) (make-vector each 0)))
    (for-each thread-wait
              (for/list ([v (in-list got)])
                (thread #:pool 'own (lambda () (for ([i (in-range each)]) (vector-set! v i (next-id!)))))))
    (define seen (make-hasheqv))
    (for* ([v (in-list got)] [id (in-vector v)]) (hash-set! seen id #t))
    (check-equal? (hash-count seen) (* 4 each))))
