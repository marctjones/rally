#lang racket/base
;; From Rhombus's notation to the forms of rally/language, for the macros of main.rhm. Each takes the syntax after the macro's name and gives a
;; form; the expressions of Rhombus's in it stay as they are, in rhombus-expression. Only what a program may see is looked at here: options,
;; blocks and branches.
(require rhombus/syntax racket/list syntax/parse (only-in "../private/base/nearest-name.rkt" nearest-name)
         (for-template rally/language rhombus/parse (only-in "../private/language/syntax.rkt" plain-value as-is checked-define checked-in-module known-options-of option-of window-options)))
(provide constructor-call state-definition derived-definition value-definition window-definition part-definition each-call snapshot-call signal-call module-body set-state is-state is-maker maker-call)

(define (terms tail) (define g (extract-group tail)) (if g (cdr (syntax->list g)) '()))
(define (wrong what name g) (raise-syntax-error (syntax-e name) (format "~a is wanted" what) g))
(define (expression g) (quasisyntax/loc g (rhombus-expression #,g)))
(define (block-expression ts) (expression #`(group #,@ts)))

;; ---- arguments --------------------------------------------------------------------------------------

(define (literal? t) (let ([v (syntax-e t)]) (or (string? v) (number? v) (boolean? v))))
;; g with its place, from its first term to its last: a group of a block has none of its own, and without one what it makes would be at the container's
(define (whole g)
  (define places
    (let in ([s g])
      (define d (syntax-e s))
      (cond [(pair? d) (append-map in (or (syntax->list s) '()))]
            [(and (syntax-position s) (syntax-span s) (positive? (syntax-span s))) (list s)]
            [else '()])))
  (cond [(null? places) g]
        [else
         (define from (argmin syntax-position places))
         (define end (apply max (map (lambda (s) (+ (syntax-position s) (syntax-span s))) places)))
         (datum->syntax g (syntax-e g) (vector (syntax-source from) (syntax-line from) (syntax-column from) (syntax-position from) (- end (syntax-position from))))]))
;; An expression as an argument of a control: a list of Rhombus's becomes one of Racket's, and if and cond show their branches
(define (argument g)
  (syntax-parse g
    #:datum-literals (group block alts parens if cond when unless fun op)
    [(group x) #:when (literal? #'x) (quasisyntax/loc #'x (quote #,(syntax->datum #'x)))]
    [(group x:id) (quasisyntax/loc #'x (plain-value x))]
    [(group fun . _) #`(as-is #,(expression g))]
    [(group if c ...+ (alts (block a) (block b))) (quasisyntax/loc (whole g) (if #,(block-expression (syntax->list #'(c ...))) #,(argument #'a) #,(argument #'b)))]
    [(group when c ...+ (alts (block a))) (quasisyntax/loc (whole g) (when #,(block-expression (syntax->list #'(c ...))) #,(argument #'a)))]
    [(group unless c ...+ (alts (block a))) (quasisyntax/loc (whole g) (unless #,(block-expression (syntax->list #'(c ...))) #,(argument #'a)))]
    [(group cond (alts (block (group c ... (block a))) ...))
     (quasisyntax/loc (whole g)
       (cond #,@(for/list ([c (in-list (syntax->list #'((c ...) ...)))] [a (in-list (syntax->list #'(a ...)))])
                  #`[#,(syntax-case c () [(k) (eq? (syntax-e #'k) '#:else) #'else] [ts (block-expression (syntax->list #'ts))]) #,(argument a)])))]
    [_ (quasisyntax/loc g (plain-value #,(expression g)))]))

;; A part written in this notation has its options as they are written there, with _; Rally's own, and those of a part in s-expressions, have -
;; An option of names: its keyword, as Racket has it, and its value. Within a block  ~name value  or  ~name: value
(define (option g names)
  (syntax-parse g
    #:datum-literals (group block)
    [(group k:keyword (block v)) (list (option-keyword #'k names) (argument #'v))]
    [(group k:keyword (block v ...+)) (list (option-keyword #'k names) #`(plain-value (let () (rhombus-top v ...))))]
    [(group k:keyword t ...+) (list (option-keyword #'k names) (argument #'(group t ...)))]
    [(group k:keyword) (list (option-keyword #'k names) (datum->syntax #f (string->symbol (keyword->string (syntax-e #'k))) #'k))]
    [_ #f]))
(define (option-keyword k names)
  (define written-name (string->symbol (keyword->string (syntax-e k))))
  (define name
    (if (and names (memq (option-of written-name names) names)) written-name (string->symbol (regexp-replace* #rx"_" (symbol->string written-name) "-"))))
  (when (and names (not (eq? name 'key)) (not (memq (option-of name names) names)))
    (define (written n) (regexp-replace* #rx"-" (regexp-replace #rx"[?]$" (symbol->string n) "") "_"))
    (define meant (nearest-name name names))
    (raise-syntax-error 'rally (string-append "no option ~" (written name) (if meant (string-append "; did you mean ~" (written meant) "?") "")) k))
  (datum->syntax k (string->keyword (symbol->string (option-of name names))) k k))

;; name(argument, ~option: value): child ...      either part may be left out
(define (arguments name tail names)
  (define ts (terms tail))
  (define-values (given block)
    (syntax-parse ts
      #:datum-literals (parens block)
      [((parens g ...)) (values (syntax->list #'(g ...)) '())]
      [((parens g ...) (block b ...)) (values (syntax->list #'(g ...)) (syntax->list #'(b ...)))]
      [((block b ...)) (values '() (syntax->list #'(b ...)))]
      [() (wrong (format "~a(...) or ~a: ..." (syntax-e name) (syntax-e name)) name name)]
      [_ (raise-syntax-error (syntax-e name) "nothing may follow its arguments and its block" (car ts))]))
  (append* (for/list ([g (in-list (append given block))]) (or (option g names) (list (argument g))))))
(define (form head args where) (datum->syntax #'here (cons head args) where where))

(define (constructor-call name real tail)
  (define target (or (racket-name real) real))
  (s-exp->expr-group (form target (arguments name tail (known-options-of target)) name)))
;; text_field is text-field
(define (racket-name id) (define r (datum->syntax #'here (string->symbol (regexp-replace* #rx"_" (symbol->string (syntax-e id)) "-")) id id)) (and (known-options-of r) r))

(define (the-name left) (syntax-parse (extract-group left) #:datum-literals (parsed) [(_ (parsed _ x:id)) #'x] [(_ x:id) #'x] [_ #f]))
(define (is-maker left) (define x (the-name left)) (and x (known-options-of x) #t))
(define (maker-call left tail)
  (define x (the-name left))
  (s-exp->expr-group (form x (arguments x tail (known-options-of x)) x)))

;; ---- state ------------------------------------------------------------------------------------------

(define (state-definition tail)
  (syntax-parse (terms tail)
    #:datum-literals (op = group block)
    [(x:id (op =) v ...+) (s-exp->defn-group #`(state x #,(block-expression (syntax->list #'(v ...)))))]
    [(x:id (block v)) (s-exp->defn-group #`(state x #,(expression #'v)))]
    [(x:id #:from v ...+) (s-exp->defn-group #`(state x #:from #,(block-expression (syntax->list #'(v ...)))))]
    [_ (raise-syntax-error 'state "state name = value is wanted, or state name ~from signal" (extract-group tail))]))
(define (derived-definition tail)
  (syntax-parse (terms tail)
    #:datum-literals (op = group block)
    [(x:id (op =) v ...+) (s-exp->defn-group #`(derived x #,(block-expression (syntax->list #'(v ...)))))]
    [(x:id (block v)) (s-exp->defn-group #`(derived x #,(expression #'v)))]
    [_ (raise-syntax-error 'derived "derived name = value is wanted" (extract-group tail))]))
;; What a module's block holds, and what Racket runs before it reads the rest of the program: Rhombus's own settings, and rally/startup, so that the window
;; comes sooner. A program that has a configure_runtime of its own keeps it
(define (module-body tail)
  (define groups
    (syntax-parse (terms tail)
      #:datum-literals (block)
      [((block g ...)) (syntax->list #'(g ...))]))
  (define (configures? g)
    (syntax-parse g
      #:datum-literals (group module configure_runtime)
      [(group module (~optional _:keyword) configure_runtime . _) #t]
      [_ #f]))
  (define added #'(group (parsed #:rhombus/decl (module configure_runtime '#%kernel (#%require rally/startup rhombus/runtime-config)))))
  #`(block #,@(if (ormap configures? groups) '() (list added)) #,@groups))
(define (is-state left) (define x (the-name left)) (and x (state-name? x)))
(define (state-name? id) (set!-transformer? (syntax-local-value id (lambda () #f))))
(define (set-state left right)
  (define x (the-name left))
  (s-exp->expr-group #`(set! #,x #,(expression (extract-group right)))))
(define (snapshot-call tail) (syntax-parse (terms tail) #:datum-literals (parens) [((parens g)) (s-exp->expr-group #`(snapshot #,(expression #'g)))] [_ (raise-syntax-error 'snapshot "snapshot(value) is wanted" (extract-group tail))]))
(define (signal-call tail)
  (syntax-parse (terms tail)
    #:datum-literals (parens group)
    [((parens (group x:id))) (s-exp->expr-group #'(signal-of x))]
    [((parens g)) (s-exp->expr-group #`(signal-of #,(expression #'g)))]
    [_ (raise-syntax-error 'signal_of "signal_of(value) is wanted" (extract-group tail))]))

;; ---- windows, parts and items -----------------------------------------------------------------------

;; The groups of a block as the forms of a body: definitions, looked at as a body's are, and at the end an element
(define (body-forms who groups)
  (when (null? groups) (raise-syntax-error who "it needs an element, after its definitions"))
  (append (for/list ([g (in-list (drop-right groups 1))]) (definition g)) (list (argument (last groups)))))
(define (definition g)
  (syntax-parse g
    #:datum-literals (group def op = block)
    [(group def x:id (op =) v ...+) #`(checked-define x #,(read-of #'(v ...)) (define x #,(block-expression (syntax->list #'(v ...)))))]
    [(group def x:id (block . v)) #`(checked-define x #,(read-of #'v) (rhombus-top #,g))]
    [(group def left ... (op =) v ...+) #:when (several-names? #'(left ...)) #`(checked-define values #,(read-of #'(v ...)) (rhombus-top #,g))]
    [(group def left ... (block . v)) #:when (several-names? #'(left ...)) #`(checked-define values #,(read-of #'v) (rhombus-top #,g))]
    [_ #`(rhombus-top #,g)]))
;; values(a, b) or (a, b) before the value, and not f(a, b), which is a pattern of the program's own
(define (several-names? left)
  (syntax-parse left #:datum-literals (parens values) [((~optional values) (parens _ _ ...)) #t] [_ #f]))
;; def at the top of a module
(define (value-definition original tail)
  (define (checked x v) (s-exp->defn-group #`(checked-in-module #,x #,(read-of v) (rhombus-top #,(extract-group original)))))
  (syntax-parse (terms tail)
    #:datum-literals (op = block)
    [(x:id (op =) v ...+) (checked #'x #'(v ...))]
    [(x:id (block . v)) (checked #'x #'v)]
    [(left ... (op =) v ...+) #:when (several-names? #'(left ...)) (checked #'values #'(v ...))]
    [(left ... (block . v)) #:when (several-names? #'(left ...)) (checked #'values #'v)]
    [_ original]))
;; What v reads when it is evaluated, for the check of a definition: without its procedures, and without the calls that follow what they are given
;; or that say snapshot. A name counts as Rally's here also where a program has one like it; the check when the program runs sees that
(define (read-of v)
  (define (without e)
    (cond
      [(syntax? e) (define d (syntax-e e)) (if (pair? d) (datum->syntax e (without (syntax->list e)) e) e)]
      [(null? e) '()]
      [(eq? (syntax-e (car e)) 'fun) '()]
      [(and (identifier? (car e)) (pair? (cdr e)) (follows? (car e)) (tagged? (cadr e) '(parens block)))
       (without (let past ([rest (cdr e)]) (if (and (pair? rest) (tagged? (car rest) '(parens block))) (past (cdr rest)) rest)))]
      [else (cons (without (car e)) (without (cdr e)))]))
  #`(quoted-groups #,@(without (syntax->list v))))
(define (tagged? t tags) (define d (syntax-e t)) (and (pair? d) (memq (syntax-e (car d)) tags) #t))
(define (follows? id) (or (memq (syntax-e id) '(snapshot signal_of)) (known-options-of id) (racket-name id)))
(define (parameters ps)
  (append* (for/list ([p (in-list ps)])
             (syntax-parse p
               #:datum-literals (group op = block)
               [(group x:id) (list #'x)]
               [(group x:id (op =) v ...+) (list #`[x #,(block-expression (syntax->list #'(v ...)))])]
               [(group k:keyword) (list #'k (datum->syntax p (string->symbol (keyword->string (syntax-e #'k))) #'k))]
               [(group k:keyword (op =) v ...+) (list #'k #`[#,(datum->syntax #'k (string->symbol (keyword->string (syntax-e #'k))) #'k) #,(block-expression (syntax->list #'(v ...)))])]
               [(group k:keyword (block (group x:id))) (list #'k #'x)]
               [(group k:keyword (block (group x:id (op =) v ...+))) (list #'k #`[x #,(block-expression (syntax->list #'(v ...)))])]
               [_ (raise-syntax-error #f "a parameter is a name, name = value, or ~keyword: name = value" p)]))))
(define (window-definition tail)
  (define-values (head block)
    (syntax-parse (terms tail)
      #:datum-literals (parens block)
      [(title:string (block b ...)) (values (list (datum->syntax #'here (syntax-e #'title) #'title)) (syntax->list #'(b ...)))]
      [((block b ...)) (values '() (syntax->list #'(b ...)))]
      [(x:id (parens p ...) (block b ...)) (values (list #`(x #,@(parameters (syntax->list #'(p ...))))) (syntax->list #'(b ...)))]
      [_ (raise-syntax-error 'window "window \"Title\": ... is wanted, or window name(parameter, ...): ..." (extract-group tail))]))
  (define-values (options rest) (splitf-at block (lambda (g) (keyword? (syntax-e (cadr (syntax->list g)))))))
  (define all (append head (append* (map (lambda (g) (option g window-options)) options)) (body-forms 'window rest)))
  (define its (form #'window all (extract-group tail)))
  (s-exp->defn-group
   (if (and (pair? head) (pair? (syntax-e (car head))))
       its
       (with-syntax ([open (datum->syntax its 'open-main-window)])
         #`(begin #,its (module+ main (void (open)) (wait-for-windows)))))))
(define (part-definition tail)
  (syntax-parse (terms tail)
    #:datum-literals (parens block)
    [(x (parens p ...) (block b ...)) (s-exp->defn-group (form #'part (cons #`(x #,@(parameters (syntax->list #'(p ...)))) (body-forms 'part (syntax->list #'(b ...)))) (extract-group tail)))]
    [_ (raise-syntax-error 'part "part name(parameter, ...): ... is wanted" (extract-group tail))]))
(define (each-call tail)
  (syntax-parse (terms tail)
    #:datum-literals (parens block group in)
    [((parens (group x:id in v ...+) o ...) (block b ...))
     (define options (append* (map (lambda (g) (or (option g #f) (raise-syntax-error 'each "an option is wanted" g))) (syntax->list #'(o ...)))))
     (s-exp->expr-group (form #'each (append (list #`([x (plain-value #,(block-expression (syntax->list #'(v ...))))])) options (body-forms 'each (syntax->list #'(b ...)))) (extract-group tail)))]
    [_ (raise-syntax-error 'each "each (name in items, ~key: key): ... is wanted" (extract-group tail))]))
