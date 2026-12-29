#lang racket/base
;; TRIAL. What an application says about its own values once, and what follows from it. Nothing here is Rally's: it uses only
;; the functions of runtime/shown-objects.rkt, which take a predicate and never look into a value.
;;
;;   (define-object lawyer #:is-a person-kind #:noun "lawyer" #:title lawyer-name
;;     ([id "Number" exact-positive-integer?] [name "Name" string?] ...))
;;       the struct lawyer, its contract lawyer/c, its kind lawyer-kind and lawyer-form, a form over a signal of one. The first field is its key
;;   (kind-accepts? k v)     v passes k's contract. (kind-is? k other)   k is other, or declared to be one
;;   (command id title kind #:asks (list lawyer-kind) #:when proc #:by owner run)   (run value answer ...)
;;   (commands-for cs v)     those that take v now
;;   (perform-command! r c v #:now now #:say say)   asks for what is missing, by pointing, then runs it on the values as they are now;
;;                           (now v) -> v as it is at present, or #f when it is gone
(require (for-syntax racket/base racket/syntax syntax/parse) racket/contract/base racket/contract/region racket/list
         "../rally/main.rkt" "../rally/private/runtime/shown-objects.rkt")
(provide define-object (struct-out kind) make-kind kind-accepts? kind-is? command commands-for perform-command! (struct-out cmd) object-menu)

(struct kind (name noun test parent key title))
(define (make-kind name noun contract #:is-a [parent #f] #:key [key values] #:title [title (lambda (v) (format "~a" v))] #:examples [examples '()])
  (define test (flat-contract-predicate contract))
  ;; "a lawyer is a person" is declared, and held against examples: whether one contract implies another cannot be worked out in general
  (when parent
    (for ([e (in-list examples)] #:unless (and (test e) ((kind-test parent) e)))
      (raise-arguments-error 'make-kind "an example is not of the kind it is said to be" "kind" name "parent" (kind-name parent) "example" e)))
  (kind name noun test parent key title))
(define (kind-accepts? k v) (and ((kind-test k) v) #t))
(define (kind-is? k other) (or (eq? k other) (and (kind-parent k) (kind-is? (kind-parent k) other))))

(struct cmd (id title kind asks when? run owner))
(define (command id title kind #:asks [asks '()] #:when [when? (lambda (v) #t)] #:by [owner #f] #:gives [gives any/c] run)
  ;; what an extension gives is held to the command's contract, with the extension's name on its side of it
  (define checked
    (if owner
        (contract (dynamic->* #:mandatory-domain-contracts (cons (flat-named-contract (kind-noun kind) (kind-test kind))
                                                                 (for/list ([k (in-list asks)]) (flat-named-contract (kind-noun k) (kind-test k))))
                              #:range-contracts (list gives))
                  run (owner-name owner) 'the-application id #f)
        run))
  (cmd id title kind asks when? checked owner))
(define (commands-for cs v)
  (filter (lambda (c) (and (kind-accepts? (cmd-kind c) v) ((cmd-when? c) v))) cs))

(define (perform-command! r c v #:now now #:say say #:done [done void])
  (define (gone k) (say (format "This ~a no longer exists." (kind-noun k))))
  (define (run-as-its f) (if (cmd-owner c) (call-as-owner (cmd-owner c) f) (f)))
  (let ask ([left (cmd-asks c)] [answers '()])
    (cond
      [(pair? left)
       (define k (car left))
       (ask-for-object! r (kind-test k) #:prompt (format "~a: choose a ~a" (cmd-title c) (kind-noun k))
                        #:on-answer (lambda (a) (when a (ask (cdr left) (cons a answers)))))]
      [else
       ;; what was pointed at is a value of that moment: it is looked up again
       (define kinds (cons (cmd-kind c) (cmd-asks c)))
       (define current (map now (cons v (reverse answers))))
       (define lost (for/first ([x (in-list current)] [k (in-list kinds)] #:unless (and x (kind-accepts? k x))) k))
       (if lost (gone lost) (done (run-as-its (lambda () (apply (cmd-run c) current)))))])))

;; The entries of a value's context menu
(define (object-menu r commands #:now now #:say say #:done [done void])
  (lambda (v)
    (define cs (commands-for (commands) v))
    (and (pair? cs)
         (for/list ([c (in-list cs)])
           (action (cmd-id c) (string-append (cmd-title c) (if (pair? (cmd-asks c)) "\u2026" ""))
                   #:run (lambda () (perform-command! r c v #:now now #:say say #:done done)))))))

;; ---- one declaration ------------------------------------------------------------------------------

(define (entry-for c)
  (cond [(eq? c string?) (text-entry)] [(eq? c boolean?) (check-entry)]
        [(or (eq? c exact-nonnegative-integer?) (eq? c exact-positive-integer?)) (number-entry #:min 0)]
        [(list? c) (choice-entry c)] [else #f]))
(define (as-contract c) (if (list? c) (apply or/c c) c))

(define-syntax (define-object stx)
  (syntax-parse stx
    [(_ name:id (~optional (~seq #:is-a parent:expr)) #:noun noun:expr #:title title:expr ([part:id label:str c:expr] ...+))
     #:with kind-id (format-id #'name "~a-kind" #'name) #:with name/c (format-id #'name "~a/c" #'name)
     #:with form (format-id #'name "~a-form" #'name) #:with name? (format-id #'name "~a?" #'name)
     #:with (get ...) (for/list ([p (in-list (syntax->list #'(part ...)))]) (format-id #'name "~a-~a" #'name p))
     #:with first-get (car (syntax->list #'(get ...)))
     #:with (pred ...) (generate-temporaries #'(part ...))
     #'(begin
         (struct name (part ...) #:transparent)
         (define pred (flat-contract-predicate (as-contract c))) ...
         (define name/c (flat-named-contract 'name/c (lambda (v) (and (name? v) (pred (get v)) ...))))
         (define kind-id (make-kind 'name noun name/c (~? (~@ #:is-a parent)) #:key first-get #:title title))
         ;; a field whose contract has no known control is left out of the form, and so is the key
         (define (form current #:on-change on-change)
           (record-form (for/list ([f (in-list (list (let ([e (entry-for c)]) (and e (form-field label get (lambda (r v) (struct-copy name r [part v])) e #:key 'part))) ...))]
                                   [i (in-naturals)] #:when (and f (positive? i)))
                          f)
                        current #:on-change on-change)))]))
