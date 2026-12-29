#lang racket/base
;; A trial, in no release (rally #597): a language in which a module is one window. `#lang rally-demo/trial/window` is racket/base and rally, and:
;;
;;   (state name value)       what the window keeps. The name is its value, and (set! name v) changes it
;;   (derived name value)     what follows from state; it can't be set
;;   (window title option ... element)     the module's window: once. racket opens it; another module gets it as open-window*
;;   (show expression)        an element that is made again when the state in it changes, for a part that comes and goes
;;
;; An argument of a constructor that names a state or a derived value follows it: (text (summary tasks)). A field, checkbox, slider or choice
;; that is given a state and no #:on-change writes to it. Both could be macros in a module of plain Racket too.
;;
;; Under rally/live, a saved change shows in the open window and state stays, with nothing written for it; plain Rally asks for a function that
;; makes the view, and (reloadable 'id (view)) around its call.
;;
;; How it is told: by the names in the argument, outside a lambda. A function that reads a state without being given it is not seen: (text (summary))
;; stays as it was when (define (summary) ... tasks ...) would now say something else. Nothing warns of it. trial-test.rkt shows it.
(require (for-syntax racket/base racket/list syntax/parse) racket/string racket/list (only-in "../../rally/dev.rkt" reloadable)
         (rename-in "../../rally/main.rkt" [text r:text] [button r:button] [text-field r:text-field] [checkbox r:checkbox] [row r:row] [column r:column]
                    [list-view r:list-view] [slider r:slider] [choice r:choice]))
(provide (except-out (all-from-out racket/base) #%module-begin define) (all-from-out racket/string racket/list)
         (except-out (all-from-out "../../rally/main.rkt") r:text r:button r:text-field r:checkbox r:row r:column r:list-view r:slider r:choice)
         (rename-out [module-begin #%module-begin] [define* define])
         state derived window show text button text-field checkbox row column list-view slider choice)
(module reader syntax/module-reader rally-demo/trial/window)

(begin-for-syntax
  ;; what a state's name stands for: the signal, and whether it may be set
  (struct live (signal set?)
    #:property prop:set!-transformer
    (lambda (self stx)
      (syntax-parse stx
        #:literals (set!)
        [(set! x v) (if (live-set? self)
                        (quasisyntax/loc stx (signal-set! #,(live-signal self) v))
                        (raise-syntax-error #f "it follows from state and can't be set" stx #'x))]
        [(x a ...) (quasisyntax/loc stx (#%app (signal-ref #,(live-signal self)) a ...))]
        [x:id (quasisyntax/loc stx (signal-ref #,(live-signal self)))])))
  ;; a constructor of an element
  (struct maker (transform) #:property prop:procedure (struct-field-index transform))
  (define (value-of id) (syntax-local-value id (lambda () #f)))
  (define (live-id? s) (and (identifier? s) (live? (value-of s))))
  (define (makes-element? s) (syntax-case s () [(h . _) (identifier? #'h) (or (maker? (value-of #'h)) (free-identifier=? #'h #'show))] [_ #f]))
  (define (names-live s)
    (let find ([s s])
      (cond [(live-id? s) s]
            [(identifier? s) #f]
            [(syntax->list s) => (lambda (all)
                                   (define h (and (pair? all) (identifier? (car all)) (car all)))
                                   (cond [(and h (or (free-identifier=? h #'lambda) (free-identifier=? h #'quote))) #f]
                                         [else (ormap find all)]))]
            [else #f])))
  (define (follow s)
    (cond [(makes-element? s) s]
          [(names-live s) (quasisyntax/loc s (computed (lambda () #,s)))]
          [else s]))
  (define ((make-maker real binds?) stx)
    (syntax-case stx ()
      [(_ a ...)
       (let* ([as (syntax->list #'(a ...))]
              [first-one (and binds? (for/first ([a (in-list as)] [before (in-list (cons #f as))]
                                                 #:unless (or (keyword? (syntax-e a)) (and before (keyword? (syntax-e before)))))
                                       a))]
              [on? (for/or ([a (in-list as)]) (eq? (syntax-e a) '#:on-change))]
              ;; where the state stands: first, or after the keyword
              [target (cond [(keyword? binds?) (for/first ([a (in-list as)] [v (in-list (append (cdr* as) (list #f)))] #:when (eq? (syntax-e a) binds?)) v)]
                            [else first-one])]
              [writes (if (and binds? (not on?) target (live-id? target) (live-set? (value-of target)))
                          (list '#:on-change (quasisyntax/loc target (lambda (v) (set! #,target v))))
                          '())])
         (quasisyntax/loc stx (#,real #,@(map follow as) #,@writes)))]
      [x (identifier? #'x) real]))
  (define (cdr* l) (if (null? l) l (cdr l))))

(define-syntax-rule (define-makers [name real binds?] ...)
  (begin (define-syntax name (maker (make-maker #'real binds?))) ...))
(define-makers
  [text r:text #f] [button r:button #f] [row r:row #f] [column r:column #f] [list-view r:list-view #f]
  [text-field r:text-field #t] [slider r:slider '#:value] [choice r:choice #t] [checkbox r:checkbox '#:checked?])

(define-syntax (state stx)
  (syntax-parse stx
    [(_ name:id v:expr) #'(begin (define s (signal v #:name 'name)) (define-syntax name (live #'s #t)))]))
(define-syntax (derived stx)
  (syntax-parse stx
    [(_ name:id v:expr)
     (unless (names-live #'v) (raise-syntax-error #f "it names no state, so it would never change: use define" stx #'v))
     #'(begin (define s (computed (lambda () v))) (define-syntax name (live #'s #f)))]))
(define-syntax-rule (define* . more) (define . more))
(define-syntax (show stx)
  (syntax-parse stx [(_ e:expr) (quasisyntax/loc stx (signal-view (computed (lambda () e) #:equal? eq?) values))]))

(define-syntax (window stx)
  (raise-syntax-error #f "a window is described once, outside every other form of its module" stx))
(define-syntax (module-begin stx)
  (syntax-parse stx
    [(_ form ...)
     (define (window? f) (syntax-case f () [(h . _) (identifier? #'h) (free-identifier=? #'h #'window)] [_ #f]))
     (define-values (windows others) (partition window? (syntax->list #'(form ...))))
     (syntax-parse windows
       [((~and w (_ title:expr (~seq k:keyword v:expr) ... body:expr)))
        #:with open (syntax-local-introduce (datum->syntax #f 'open-window*))
        #`(#%module-begin
           #,@others
           (define (view) body)
           (define (open) (open-window (reloadable 'window (view)) #:title title (~@ k v) ...))
           (provide open)
           (module+ main (void (open)) (wait-for-windows)))]
       [() (raise-syntax-error 'window "the module describes no window: (window title element)" stx)]
       [(_ again . _) (raise-syntax-error #f "the module has a window already" #'again)]
       [(w) (raise-syntax-error #f "(window title option ... element): one element, after the title and the options" #'w)])]))
