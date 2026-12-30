#lang racket/base
;; What follows from facts by rules, and why. Racket's own Datalog finds everything that follows; the reasons are built here, because
;; Datalog gives answers without them.
;;
;; A fact is a list: a relation and its terms, as (license "lx-3" "lx-9"). A rule says, in words and as Datalog, when a fact follows:
;;
;;   (define-rule grandparent "A parent's parent is a grandparent." (grandparent A C) (parent A B) (parent B C))
;;
;; A capitalized name stands for anything, a string, a number or a boolean for itself.
;;
;; How the reasons are found: Datalog is asked for each rule by a relation of its own that holds all the rule's variables. Its answers are
;; the ways in which the rule applies. A fact that follows is then explained by the way that needs the fewest steps, so that no fact is
;; ever a reason for itself.
(require racket/contract/base racket/list datalog (for-syntax racket/base racket/list syntax/parse))
(provide define-rule
         (contract-out
          [rule? (-> any/c boolean?)]
          [rule-name (-> rule? symbol?)]
          [rule-words (-> rule? string?)]
          [rule-head (-> rule? list?)]
          [rule-body (-> rule? list?)]
          [derive (-> (listof fact/c) (listof rule?) derived?)]
          [derived? (-> any/c boolean?)]
          [derived-facts (-> derived? (listof fact/c))]
          [derived-fact? (-> derived? fact/c boolean?)]
          [struct reason ([rule rule?] [from (listof fact/c)])]
          [why (-> derived? fact/c (or/c #f reason?))]
          [stated-behind (-> derived? fact/c (listof fact/c))]))

(define fact/c (cons/c symbol? list?))

;; state!: puts the rule into a theory. ways: every way it applies there, as a hash from the variables to what they stand for
(struct rule (name words head body state! ways))
(define-syntax (define-rule stx)
  (define-syntax-class literal (pattern (relation:id term ...)))
  (define (variable? t) (and (identifier? t) (char-upper-case? (string-ref (symbol->string (syntax-e t)) 0))))
  (syntax-parse stx
    [(_ name:id words:str head:literal body:literal ...+)
     (define vars (remove-duplicates (filter variable? (append-map (lambda (l) (cdr (syntax->list l))) (syntax->list #'(body ...)))) #:key syntax-e))
     (define loose (findf (lambda (t) (and (variable? t) (not (memq (syntax-e t) (map syntax-e vars))))) (cdr (syntax->list #'head))))
     (when loose (raise-syntax-error #f "this stands in what follows and in none of the conditions" stx loose))
     (with-syntax ([(var ...) vars] [way (datum->syntax #'name (string->symbol (format "way of ~a" (syntax-e #'name))))])
       #'(define name
           (rule 'name words 'head '(body ...)
                 (lambda (theory) (datalog theory (! (:- head body ...)) (! (:- (way var ...) body ...))) (void))
                 (lambda (theory) (datalog theory (? (way var ...)))))))]))

(struct reason (rule from) #:transparent)
;; stated: the facts that were given, as a set. reasons: from each fact that follows to its shortest reason
(struct derived (stated order reasons))

(define (derive facts rules)
  (define theory (make-theory))
  (for ([f (in-list facts)]) (state-fact! theory f))
  (for ([r (in-list rules)]) ((rule-state! r) theory))
  (define stated (for/hash ([f (in-list facts)]) (values f #t)))
  (define ways
    (for*/list ([r (in-list rules)] [way (in-list ((rule-ways r) theory))])
      (cons (fill (rule-head r) way) (reason r (for/list ([l (in-list (rule-body r))]) (fill l way))))))
  ;; In rounds: a way counts once all that it needs is known, so the first reason that a fact gets is a shortest one
  (let loop ([known stated] [order '()] [reasons (hash)] [left ways])
    (define-values (ready later) (partition (lambda (w) (andmap (lambda (f) (hash-ref known f #f)) (reason-from (cdr w)))) left))
    (cond
      [(null? ready) (derived stated (reverse order) reasons)]
      [else
       (define news (remove-duplicates (for/list ([w (in-list ready)] #:unless (hash-ref known (car w) #f)) (car w))))
       (loop (for/fold ([k known]) ([f (in-list news)]) (hash-set k f #t))
             (append (reverse news) order)
             (for/fold ([h reasons]) ([w (in-list ready)] #:unless (or (hash-ref stated (car w) #f) (hash-has-key? h (car w))))
               (hash-set h (car w) (cdr w)))
             later)])))

(define (state-fact! theory f)
  (define relation (car f))
  (define terms (cdr f))
  ;; Datalog's forms are read when the program is compiled, so there is one for each number of terms
  (case (length terms)
    [(1) (let ([a (first terms)]) (datalog theory (! (#,relation #,a))))]
    [(2) (let ([a (first terms)] [b (second terms)]) (datalog theory (! (#,relation #,a #,b))))]
    [(3) (let ([a (first terms)] [b (second terms)] [c (third terms)]) (datalog theory (! (#,relation #,a #,b #,c))))]
    [else (raise-argument-error 'derive "a fact with one to three terms" f)])
  (void))
(define (fill literal way) (cons (car literal) (for/list ([t (in-list (cdr literal))]) (if (symbol? t) (hash-ref way t t) t))))

(define (derived-facts d) (derived-order d))
(define (derived-fact? d f) (hash-has-key? (derived-reasons d) f))
(define (why d f) (hash-ref (derived-reasons d) f #f))
;; The facts that were given and that f stands on
(define (stated-behind d f)
  (define r (why d f))
  (if r (remove-duplicates (append-map (lambda (g) (stated-behind d g)) (reason-from r))) (list f)))
