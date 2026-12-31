#lang racket/base
;; The names of Rally's most called procedures as a program gets them (layer 0; rally #785): a wrong argument is told in a few lines, with what
;; was called, which argument, what it takes, what it was given and where the call is, as a constructor tells it (tree/constructor.rkt). An option
;; that the procedure has not is an error where the program is compiled, with the name that was probably meant.
;;
;;   (define-called name procedure (argument ...) contract)   name: what a program calls. contract: the procedure's as contract-out has it,
;;                                 (-> c ... result), (-> c (... ...) result) or (->* (c ... #:key c ...) (#:key c ...) #:rest (listof c) result).
;;                                 The arguments are the names of the positional ones, the last that of the others where it takes any number
;;   (contract-words c)            what a contract asks for, for a message: its name, and for a callback how many arguments it takes, which is
;;                                 all that is looked at
;;   (refuse who what c v)         raises that who was given v for what, which does not meet c
;;
;; base/contract.rkt's contract-out writes these from #:called. What a callback gives back, and what the procedure itself does, isn't looked at.
(require racket/contract/base (only-in racket/contract/combinator contract-first-order) "site.rkt" (for-syntax racket/base "option-names.rkt"))
(provide define-called contract-words refuse)

(define (contract-words c) (name->words (if (contract? c) (contract-name c) (object-name c))))
(define (name->words n)
  (cond [(string? n) n]
        [(and (pair? n) (eq? (car n) '->) (list? n))
         (define count (- (length n) 2))
         (format "a procedure of ~a argument~a" (if (zero? count) "no" count) (if (= count 1) "" "s"))]
        [(and (pair? n) (eq? (car n) 'or/c) (list? n) (has-words? n))
         (apply string-append (name->words (cadr n)) (for/list ([m (in-list (cddr n))]) (string-append " or " (name->words m))))]
        [else (format "~s" n)]))
(define (has-words? n) (cond [(pair? n) (or (eq? (car n) '->) (has-words? (car n)) (has-words? (cdr n)))] [else (string? n)]))

(define (refuse who what c v) (placed (raise-argument-error who (format "~a for ~a" (contract-words c) what) v)))

;; What of c can be told of a value at once, without a wrapper around it
(define (test-of c) (if (flat-contract? c) (flat-contract-predicate c) (contract-first-order c)))

;; For one that takes options. fixed, options: a check of the positional arguments, and (keyword . test and contract) each
(define (with-options who procedure check! required options)
  (define table (make-hasheq options))
  (define all (sort (map car options) keyword<?))
  (define (check-options! names values)
    (unless (null? names)
      (define o (hash-ref table (car names)))
      (unless ((car o) (car values)) (refuse who (car names) (cdr o) (car values)))
      (check-options! (cdr names) (cdr values))))
  (define plain (procedure-rename (lambda arguments (check! arguments) (apply procedure arguments)) who))
  (define checked
    (make-keyword-procedure
     (lambda (names values . arguments)
       (check! arguments)
       (check-options! names values)
       (keyword-apply procedure names values arguments))
     plain))
  (procedure-rename (procedure-reduce-keyword-arity checked (procedure-arity procedure) (sort required keyword<?) all) who))

(define-syntax (define-called stx)
  (define (dots? s) (and (identifier? s) (free-identifier=? s (quote-syntax ...))))
  (define (any? c) (and (identifier? c) (free-identifier=? c #'any/c)))
  ;; -> the contracts by place, the keywords with theirs, and the contract of every other argument or #f
  (define (split items)
    (let loop ([l items] [places '()] [keys '()])
      (cond [(null? l) (values (reverse places) (reverse keys) #f)]
            [(keyword? (syntax-e (car l))) (loop (cddr l) places (cons (cons (car l) (cadr l)) keys))]
            [(and (pair? (cdr l)) (dots? (cadr l))) (values (reverse places) (reverse keys) (car l))]
            [else (loop (cdr l) (cons (car l) places) keys)])))
  (syntax-case stx ()
    [(_ name procedure (argument ...) contract)
     (let*-values
         ([(places required optional rest)
           (syntax-case #'contract (-> ->*)
             [(-> item ... _result) (let-values ([(p k r) (split (syntax->list #'(item ...)))]) (values p k '() r))]
             [(->* (item ...) (option ...) . more)
              (let-values ([(p k _) (split (syntax->list #'(item ...)))] [(_p o __) (split (syntax->list #'(option ...)))])
                (values p k o (syntax-case #'more () [(#:rest (_listof c) _result) #'c] [_ #f])))])]
          [(names) (syntax->list #'(argument ...))]
          [(who) (syntax-e #'procedure)])
       (define named (let loop ([n names] [p places]) (if (null? p) '() (cons (car n) (loop (cdr n) (cdr p))))))
       (define last-name (and rest (car (reverse names))))
       (define (check-of c v what test asked) (if (any? c) #'(void) #`(unless (#,test #,v) (refuse '#,who '#,what #,asked #,v))))
       (define tests (generate-temporaries places)) (define asked (generate-temporaries places))
       (define rest-check (if rest #`(for ([v (in-list others)]) #,(check-of rest #'v last-name #'rest-test #'rest-asked)) #'(void)))
       (define keywords (append required optional))
       (with-syntax ([(test ...) tests] [(place ...) places] [(arg ...) named] [others #'others]
                     [(check ...) (for/list ([c places] [n named] [t tests] [a asked]) (check-of c n n t a))] [(ask ...) asked]
                     [rest-test-contract (or rest #'any/c)] [rest-check rest-check]
                     [(key ...) (map car keywords)] [(key-contract ...) (map cdr keywords)] [(must ...) (map car required)]
                     [(option-name ...) (map (lambda (k) (string->symbol (keyword->string (syntax-e (car k))))) keywords)])
         #`(begin
             (define ask place) ...
             (define test (test-of ask)) ...
             (define rest-asked rest-test-contract)
             (define rest-test (test-of rest-asked))
             (define checked
               #,(cond
                   [(pair? keywords)
                    #`(with-options 'procedure procedure
                        (lambda (given) (apply (lambda (arg ... . others) check ... rest-check) given))
                        '(must ...) (list (cons 'key (let ([c key-contract]) (cons (test-of c) c))) ...))]
                   [rest #'(procedure-rename (lambda (arg ... . others) check ... rest-check (apply procedure arg ... others)) 'procedure)]
                   [else #'(procedure-rename (lambda (arg ...) check ... (procedure arg ...)) 'procedure)]))
             (define-syntax name (known-procedure #'checked '(option-name ...))))))]))
