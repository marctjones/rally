#lang racket/base
;; Rows as AccessKit wants them (accesskit.rkt; rally #13). Rally tells the rows of a tree flat, each with its level, and each row says how
;; many it is one of. AccessKit asks the parent for that number, and NVDA counts a branch's level by its parents. So here the rows
;; of a tree are put under each other, and what holds rows says how many they are.
;;
;;   (make-sets) -> sets     what was told last
;;   (sets-update! s u) -> the nodes to send: those of the update u, and those whose rows or number changed with them
;;   (sets-children s n) (sets-size s n)    a node's children, and how many rows it has, or #f
;;
;; Only the rows in view are there. A row whose branch is out of view stands right under the tree.
(require racket/contract/base racket/list "../../mechanisms/accessibility.rkt" "../../runtime/accessibility-bridge.rkt")
(provide (contract-out [make-sets (-> sets?)]
                       [sets? (-> any/c boolean?)]
                       [sets-update! (-> sets? accessibility-update? (listof accessibility-node?))]
                       [sets-children (-> sets? accessibility-node? (listof exact-integer?))]
                       [sets-size (-> sets? accessibility-node? (or/c #f exact-nonnegative-integer?))]))

;; nodes: id -> node; parents: id -> the id of the node that holds it, for rows; shapes: id -> (cons children size), where that differs
;; from what the node says
(struct sets (nodes parents shapes))
(define (make-sets) (sets (make-hasheqv) (make-hasheqv) (make-hasheqv)))

(define holders '(list list-box tree menu tab-list))
(define (extra n k) (let ([x (assq k (accessibility-node-extras n))]) (and x (cdr x))))
(define (row? n) (and (extra n 'set-size) #t))

(define (sets-children s n)
  (define shape (hash-ref (sets-shapes s) (accessibility-node-id n) #f))
  (if shape (car shape) (accessibility-node-children n)))
(define (sets-size s n)
  (define shape (hash-ref (sets-shapes s) (accessibility-node-id n) #f))
  (and shape (cdr shape)))

(define (sets-update! s u)
  (define-values (nodes parents shapes) (values (sets-nodes s) (sets-parents s) (sets-shapes s)))
  (define sent (accessibility-update-nodes u))
  (for ([id (in-list (accessibility-update-removed u))])
    (for ([h (in-list (list nodes parents shapes))]) (hash-remove! h id)))
  (for ([n (in-list sent)]) (hash-set! nodes (accessibility-node-id n) n))
  (define (holder? n) (memq (accessibility-node-role n) holders))
  ;; what holds a row that changed is looked at again
  (define changed
    (remove-duplicates
     (for*/list ([n (in-list sent)]
                 [h (in-value (cond [(holder? n) n] [(row? n) (hash-ref nodes (hash-ref parents (accessibility-node-id n) #f) #f)] [else #f]))]
                 #:when h)
       h)
     #:key accessibility-node-id))
  (define there (for/hasheqv ([n (in-list sent)]) (values (accessibility-node-id n) #t)))
  (append sent
          (for*/list ([h (in-list changed)] [id (in-list (reshape! s h))] #:unless (hash-ref there id #f)) (hash-ref nodes id))))

;; The rows of h under each other, by their levels -> the ids of those whose children or number are now others
(define (reshape! s h)
  (define-values (nodes parents shapes) (values (sets-nodes s) (sets-parents s) (sets-shapes s)))
  (define id (accessibility-node-id h))
  (define rows (filter values (for/list ([k (in-list (accessibility-node-children h))]) (hash-ref nodes k #f))))
  (for ([r (in-list rows)]) (hash-set! parents (accessibility-node-id r) id))
  (define under (make-hasheqv))        ; id -> its rows, the last first
  (define tree? (eq? (accessibility-node-role h) 'tree))
  (for/fold ([open (list (cons 0 id))]) ([r (in-list rows)])      ; the branches that r may be in, the innermost first, with their levels
    (define level (or (and tree? (extra r 'level)) 1))
    (define in (dropf open (lambda (o) (and (>= (car o) level) (not (eqv? (cdr o) id))))))
    (hash-update! under (cdar in) (lambda (l) (cons r l)) '())
    (cons (cons level (accessibility-node-id r)) in))
  (for/list ([n (in-list (cons h (if tree? rows '())))]
             #:when (let* ([i (accessibility-node-id n)]
                           [mine (reverse (hash-ref under i '()))]
                           [others (if (eq? n h)
                                       (filter-not (lambda (k) (for/or ([r (in-list rows)]) (eqv? k (accessibility-node-id r)))) (accessibility-node-children n))
                                       (accessibility-node-children n))]
                           [shape (cons (append others (map accessibility-node-id mine)) (for/or ([r (in-list mine)]) (extra r 'set-size)))]
                           [before (hash-ref shapes i #f)])
                      (hash-set! shapes i shape)
                      (not (equal? shape before))))
    (accessibility-node-id n)))
