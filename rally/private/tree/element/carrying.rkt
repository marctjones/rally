#lang racket/base
;; What a person did to an element, carried to the one made in its place (rally #151).
(require racket/list "../signal.rkt" "type.rkt" "node.rkt" "writing.rkt")
(provide own-signal! carry-state! carry-children!)

;; ---- the person's state, when an element is made again (rally #151) --------------------------------
;;
;; A view that is run again from changed code makes new elements. What the person did to the old ones goes to those
;; made in their place: the properties a control changed itself (set-uncontrolled!), the signals it keeps
;; for a caller who gave none (own-signal!), and what its type #:keeps. A property or a signal goes only where the new
;; element was given the value that the old one was: other data, or another default in the code, wins (rally #308). Children are matched where their parents are, by key,
;; or as the next of their type without one; then what found no match there, since a view may put a field in a
;; new row, by key and type anywhere in it, in the order of the tree. paired is told of each two.
;; s holds what el was given, which is kept beside it.
(define (own-signal! el name s)
  (hash-set! (hash-ref! (element-data el) 'own-signals make-hasheq) name (cons s (signal-peek s))))
(define (carry-state! old new [paired void]) (carry-children! (list old) (list new) paired))
(define (carry-children! olds news paired)
  (define-values (left-old left-new) (carry-in-place! olds news paired))
  (define (whole els) (append-map (lambda (e) (cons e (element-descendants e))) els))
  (define others (whole left-old))
  (define-values (_o _n) (match-elements others (whole left-new) (lambda (o n) (carry-own! o n paired))))
  (for-each forget-older! others))
;; What an element that goes was to take over from the one before it goes with it. Without this each would keep the one before, and so on for as long as the program runs
(define (forget-older! old) (when (element-datum old 'carry-from #f) (hash-remove! (element-data old) 'carry-from)))
;; -> what found no match, of the old and of the new
(define (carry-in-place! olds news paired)
  (define below-old '()) (define below-new '())
  (define-values (left-old left-new)
    (match-elements olds news
      (lambda (o n)
        (carry-own! o n paired)
        (define-values (os ns) (carry-in-place! (element-children o) (element-children n) paired))
        (set! below-old (append below-old os))
        (set! below-new (append below-new ns)))))
  (values (append below-old left-old) (append below-new left-new)))
;; Calls (matched! old new) for each two of one type, those with one key first; -> those left over.
(define (match-elements olds news matched!)
  (define (pass olds news same?)
    (for/fold ([olds olds] [left '()] #:result (values olds (reverse left))) ([n (in-list news)])
      (define o (findf (lambda (o) (and (eq? (type-of o) (type-of n)) (same? (element-key o) (element-key n)))) olds))
      (cond [o (matched! o n) (values (remq o olds) left)]
            [else (values olds (cons n left))])))
  (define-values (olds1 news1) (pass olds news (lambda (a b) (and a (equal? a b)))))
  (pass olds1 news1 (lambda (a b) (not (or a b)))))
(define (carry-own! old new paired)
  (define was (or (element-data* old) (hasheq)))
  (define keeps (element-type-keeps (type-of new)))
  (for ([k (in-list keeps)] #:when (and (symbol? k) (hash-has-key? was k)))
    (hash-set! (element-data new) k (hash-ref was k)))
  (for ([(name given) (in-hash (hash-ref was 'touched (hasheq)))])
    (define v (hash-ref (element-locals old) name none))
    (define p (type-property (type-of new) name))
    (when (and p (not (eq? v none)) (equal? given (hash-ref (element-locals new) name none)))
      (set-uncontrolled! new name v)))
  (for ([carry! (in-list keeps)] #:when (procedure? carry!)) (carry! old new))
  (define mine (element-datum new 'own-signals (hasheq)))
  (for ([(name s) (in-hash (hash-ref was 'own-signals (hasheq)))])
    (define to (hash-ref mine name #f))
    (when (and to (equal? (cdr s) (cdr to))) (signal-set! (car to) (signal-peek (car s)))))
  ;; children that it makes only when it is laid out are matched then (set-children!). A place of the language that is empty now makes none (private/language/live.rkt)
  (forget-older! old)
  (when (and (null? (element-children new)) (pair? (element-children old)) (not (element-datum new 'chooses-its-child #f)))
    (hash-set! (element-data new) 'carry-from (cons (element-children old) paired)))
  (paired old new))
