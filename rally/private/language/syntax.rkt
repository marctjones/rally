#lang racket/base
;; The forms of the language for interfaces (docs/LANGUAGE.md, rally #597): what they mean when a program runs is in live.rkt.
;;
;;   (state name value)  (state name #:from signal)    what a program keeps. The name is its value, and (set! name v) changes it
;;   (derived name value)                              what follows from state. It can't be set
;;   (window "Title" option ... body ... element)      the program's window: racket opens it, and another module with (open-main-window)
;;                                                     A title that changes is given as #:title in place of the string
;;   (window (name parameter ...) "Title" option ... body ... element)     a window that (name argument ...) opens. Its parameters are plain values
;;   (part (name parameter ...) body ... element)      a piece of a window. Its parameters follow what is given for them
;;   (each ([name items]) #:key key option ... body ... element)           an element for each item, kept while its key is there
;;   (snapshot value)                                  the value of now, on purpose
;;   (signal-of value)                                 a signal of it, for a procedure of plain Racket that wants one
;;   this-window                                       in a window's body: the window
;;   (kept name value #:label "Change the Name")       in a window's body: state with undo, which goes into the window's file (kept.rkt)
;;   this-work  this-document                          there: the work with its steps, as (work-steps this-work), and the document
;;   (step "Title" body ...)                           what body changes of it is one step with that name. By itself each set! is one
;;   (command (name [thing kind "Which?"] ...) "Title" option ... body ...)     what a person can do. In a window's body it is in the menus, and what it changes is one step
;;
;; A window's options are open-window's, and  #:document d (rally/documents)  #:menus (menu-bar ...)  #:focus element  #:on-open procedure
;;
;; An argument of a constructor follows the state that it reads, directly or through any function: #%app, which is the language's own, puts
;; it in a procedure (follow, live.rkt). base/option-names.rkt marks the call of a constructor for it, so that every constructor there
;; is, of Rally's or of a program's own, is followed without a list. What is plainly the same always, is given as it is.
(require (for-syntax racket/base racket/list syntax/parse "../base/option-names.rkt" "../base/nearest-name.rkt") racket/stxparam racket/runtime-path racket/treelist (only-in "../base/late.rkt" load-late)
         "live.rkt" (only-in "../base/site.rkt" followed-at-site) (only-in "../mechanisms/menu-bar.rkt" menu-label-text) "../tree/signal.rkt" (submod "../tree/signal.rkt" language) (only-in "../runtime/reload.rkt" reloadable)
         (only-in "../../main.rkt" slider list-view tree progress wrap-row grid stack scroll-area open-window focus! set-menu-bar! items-count items-ref items->list items-revision wait-for-windows row column text-field text-area number-field combo-box text button checkbox switch radio-group choice image icon-button) (prefix-in r: (only-in "../../main.rkt" action action-with items-filter items-sort open-window icon)))
(provide state derived window part each snapshot signal-of this-window
         kept command step this-work this-document
         plain-value as-is checked-define checked-in-module (for-syntax option-of known-options-of window-options following)      ; for the other notation (../../rhombus/)
         (rename-out [read-items-count items-count] [read-items-ref items-ref] [read-items->list items->list] [app #%app] [module-begin #%module-begin] [action* action] [action-with* action-with] [items-filter* items-filter] [items-sort* items-sort] [icon* icon]
                     [open-window* open-window]))

(begin-for-syntax
  ;; What the name of a state, a derived value or a parameter is bound to. variable: it holds the signal, or for a parameter perhaps a constant.
  ;; may-set: 'yes, 'no, or 'perhaps, which shows only when the program runs
  (struct live (variable may-set)
    #:property prop:set!-transformer
    (lambda (self stx)
      (syntax-parse stx
        #:literals (set!)
        [(set! x v)
         (when (eq? (live-may-set self) 'no) (raise-syntax-error #f "it follows from state, and can't be set" stx #'x))
         (quasisyntax/loc stx (live-set! 'x #,(live-variable self) v))]
        [(x a ...) (datum->syntax stx (cons (quasisyntax/loc #'x (live-ref #,(live-variable self))) #'(a ...)) stx)]
        [x:id (quasisyntax/loc stx (live-ref #,(live-variable self)))])))
  ;; a part: applied, its arguments are followed; anywhere else it is a procedure of plain values
  (struct part-name (variable names)
    #:property prop:procedure
    (lambda (self stx)
      (syntax-parse stx
        [(x a ...) (check-options! stx #'x (syntax->list #'(a ...)) (part-name-names self))
                   (quasisyntax/loc stx (without-reading (lambda () (#%app #,(part-name-variable self) #,@(follow-all (syntax->list #'(a ...)) (lambda (k) 'given))))))]
        [_ (part-name-variable self)])))

  ;; a procedure of Rally's of which these arguments may be a signal: keywords, and numbers of positional ones
  (struct following (real keys names)
    #:property prop:procedure
    (lambda (self stx)
      (syntax-case stx ()
        [(_ a ...) (quasisyntax/loc stx (#%app #,(following-real self) #,@(follow-all (syntax->list #'(a ...)) (lambda (k) (and (memv k (following-keys self)) 'value)))))]
        [_ (following-real self)])))

  (define window-options '(title edited? file width height theme follow-appearance can-close? on-close on-activate menu-bar? x y screen placement min-width min-height resizable? owner modal? icon document focus menus on-open))
  ;; and those of one that keeps something with undo: where that is kept
  (define keep-options '(id files file-name own-file folder read write check keep-steps? earlier-copies? on-load))
  (define (value-of id) (syntax-local-value id (lambda () #f)))
  (define (live-of s) (and (identifier? s) (let ([v (value-of s)]) (and (live? v) v))))
  (define (check-options! stx who args names)
    (for ([a (in-list args)] #:when (keyword? (syntax-e a)))
      (define given (string->symbol (keyword->string (syntax-e a))))
      (unless (memq given names)
        (define meant (nearest-name given names))
        (raise-syntax-error (syntax-e who) (if meant (format "no option ~s; did you mean #:~a?" (syntax-e a) meant) (format "no option ~s" (syntax-e a))) stx a))))

  (define-syntax-rule (is? id name ...) (or (free-identifier=? id #'name) ...))
  (define (head-of s) (define e (syntax-e s)) (and (pair? e) (identifier? (car e)) (car e)))
  ;; The first live name that s reads when it is evaluated: not in a procedure, nor where the program says snapshot
  (define (read-now s)
    (let find ([s s])
      (cond [(live-of s) s]
            [(identifier? s) #f]
            [(head-of s) => (lambda (h) (if (or (is? h lambda λ case-lambda quote quote-syntax snapshot signal-of) (makes-element? h) (following? (value-of h))) #f (or (find h) (find-in (cdr (syntax-e s)) find))))]
            [else (find-in (syntax-e s) find)])))
  (define (find-in e find)
    (cond [(pair? e) (or (find-in (car e) find) (find-in (cdr e) find))]
          [(syntax? e) (find e)]
          [else #f]))
  (define (constant? s)
    (cond [(identifier? s) (not (live-of s))]
          [(head-of s) => (lambda (h) (or (is? h lambda λ case-lambda quote snapshot as-is) (makes-element? h)))]
          [else (not (pair? (syntax-e s)))]))
  (define (makes-element? h) (define v (value-of h)) (or (known-constructor? v) (part-name? v)))

  ;; A procedure that evaluates e, for what follows s: an error in it tells where s is (../base/site.rkt). Not where s comes from a macro of another module,
  ;; whose lines are not this one's
  (define (thunk-of s [e s])
    (define from (syntax-source-module s))
    (define-values (other _base) (if (module-path-index? from) (module-path-index-split from) (values #f #f)))
    (if (and (syntax-line s) (syntax-column s) (not other) (not (symbol? from)))
        (quasisyntax/loc s (lambda () (followed-at-site #,(syntax-line s) #,(syntax-column s) #,e)))
        (quasisyntax/loc s (lambda () #,e))))
  ;; An argument. kind: 'value, or 'child for one that may be an element, or 'given for a part's, which gets a state itself, to set it
  (define (follow-one s kind)
    (cond
      [(constant? s) s]
      [(and (live-of s) (eq? kind 'given)) (live-variable (live-of s))]
      [(and (live-of s) (eq? kind 'value)) #`(follow-name #,(live-variable (live-of s)))]
      [(eq? kind 'given) (follow-one s 'value)]
      [(eq? kind 'value) (quasisyntax/loc s (follow #,(thunk-of s)))]
      [else (or (choice-of-children s kind) (quasisyntax/loc s (follow-child #,(thunk-of s) #,@(several kind))))]))
  ;; What puts several children of a row or a column in place of one: kind is its name and its options that say how they stand, or 'child
  (define (several kind)
    (if (pair? kind) (list #`(lambda (them) (#%app #,(car kind) #,@(cdr kind) them))) '()))
  (define (child-of who args)
    (if (is? who row column) (cons who (append* (for/list ([k '(#:gap #:align)]) (define v (after-keyword args k)) (if v (list (datum->syntax #f k) (follow-one v 'value)) '())))) 'child))
  ;; An if, cond, case, when or unless with one expression in each branch: what is shown stays while the branch does
  (define (choice-of-children s kind)
    (define (choose which branches)
      (quasisyntax/loc s (choose-child #,(thunk-of s which) (vector #,@(for/list ([b (in-list branches)]) #`(lambda () #,(follow-one b kind))))
                                   #,@(several kind))))
    (syntax-parse s
      #:literals (if when unless cond else case)
      [(if c a b) (choose #'(if c 0 1) (list #'a #'b))]
      [(when c a) (choose #'(if c 0 #f) (list #'a))]
      [(unless c a) (choose #'(if c #f 0) (list #'a))]
      [(cond [c a] ... [else b])
       #:with (n ...) (range (length (syntax->list #'(c ...))))
       (choose #`(cond [c 'n] ... [else '#,(length (syntax->list #'(c ...)))]) (append (syntax->list #'(a ...)) (list #'b)))]
      [(cond [c a] ...) #:with (n ...) (range (length (syntax->list #'(c ...)))) (choose #'(cond [c 'n] ... [else #f]) (syntax->list #'(a ...)))]
      [(case v [(d ...) a] ... (~optional [else b]))
       #:with (n ...) (range (length (syntax->list #'(a ...))))
       (choose #`(case v [(d ...) 'n] ... [else '#,(if (attribute b) (length (syntax->list #'(a ...))) #f)]) (append (syntax->list #'(a ...)) (if (attribute b) (list #'b) '())))]
      [_ #f]))
  ;; args: with keywords. kind-of: a keyword, or the number of a positional one -> 'value, 'child or #f, which leaves it as it is
  (define (follow-all args kind-of)
    (let loop ([as args] [n 0])
      (cond [(null? as) '()]
            [(and (keyword? (syntax-e (car as))) (pair? (cdr as)))
             (define kind (kind-of (syntax-e (car as))))
             (list* (car as) (if kind (follow-one (cadr as) kind) (cadr as)) (loop (cddr as) n))]
            [else (define kind (kind-of n))
                  (cons (if kind (follow-one (car as) kind) (car as)) (loop (cdr as) (add1 n)))])))
  (define (after-keyword args k)
    (cond [(null? args) #f] [(and (eq? (syntax-e (car args)) k) (pair? (cdr args))) (cadr args)] [else (after-keyword (cdr args) k)]))
  (define (first-positional args)
    (cond [(null? args) #f] [(keyword? (syntax-e (car args))) (and (pair? (cdr args)) (first-positional (cddr args)))] [else (car args)]))

  ;; What a control shows and a person changes, and the event that tells of it, when the program gave no such event itself
  (define shown-and-told '((#:checked? . #:on-change) (#:value . #:on-change) (#:selected . #:on-change) (#:selected . #:on-select) (#:position . #:on-change) (#:open? . #:on-dismiss)))
  (define (writes who names args stx)
    (define (has? event) (memq (string->symbol (keyword->string event)) names))
    (define-values (target event)
      (cond [(is? who text-field text-area number-field combo-box) (values (first-positional args) '#:on-change)]
            [else (define found (for/first ([p (in-list shown-and-told)] #:when (and (after-keyword args (car p)) (has? (cdr p)))) p))
                  (values (and found (after-keyword args (car found))) (and found (cdr found)))]))
    (define its (and target (live-of (bare target))))
    (cond
      [(or (not its) (not (has? event)) (after-keyword args event)) '()]
      [(let ([only (after-keyword args '#:read-only?)]) (and only (eq? #t (syntax-e (bare only))))) '()]       ; nobody enters anything there
      [(eq? (live-may-set its) 'no)
       (raise-syntax-error (syntax-e who) (format "~a follows from state, so nothing could keep what a person enters here; give a state, or say with ~s what happens" (syntax-e target) event) stx target)]
      [else (list (datum->syntax #f event)
                  (if (eq? event '#:on-dismiss) #`(closer #,(live-variable its)) #`(writer #,(live-variable its))))]))

  ;; Without the plain-value that the other notation puts around a value
  (define (bare s) (syntax-case s () [(h x) (and (identifier? #'h) (is? #'h plain-value)) #'x] [_ s]))
  ;; For the other notation: the names of the options that the head of a call takes, or #f; and the one that is meant by a name without its ?
  (define (known-options-of id)
    (define v (value-of id))
    (cond [(known-constructor? v) (known-names id)] [(part-name? v) (part-name-names v)] [(following? v) (following-names v)] [else #f]))
  (define (option-of name names)
    (define asked (string->symbol (format "~a?" name)))
    (if (and names (not (memq name names)) (memq asked names)) asked name))
  ;; Whether a name comes by a require of rally/objects. Asked of the binding, since a require for-label would load it with each program
  (define (from-objects? id)
    (define b (identifier-binding id))
    (and (list? b) (equal? (resolved-module-path-name (module-path-index-resolve (list-ref b 2))) (resolved-module-path-name (module-path-index-resolve (module-path-index-join (format "../../~a.rkt" 'objects) (syntax-source-module #'here)))))))
  ;; The forms of a body, whose definitions of plain values are looked at
  (define (checked-body forms)
    (for/list ([f (in-list forms)])
      (define h (head-of f))
      (when (and h (eq? (syntax-e h) 'command) (from-objects? h))
        (syntax-case f ()
          [(_ (name . _) . _) (identifier? #'name)
                              (raise-syntax-error 'command "here it is the procedure of rally/objects, which hides the language's own: (require (except-in rally/objects command)) leaves that" f)]
          [_ (void)]))
      (syntax-parse f
        [(d x:id v:expr) #:when (is? #'d define) (quasisyntax/loc f (checked-define x v #,f))]
        ;; racket/match is the program's to require, so its forms are known by their names alone
        [(d x v:expr) #:when (and (identifier? #'d) (or (is? #'d define-values) (memq (syntax-e #'d) '(match-define match-define-values)))) (quasisyntax/loc f (checked-define d v #,f))]
        [_ f]))))

(define (closer v) (define write! (writer v)) (and write! (lambda () (write! #f))))

;; What is wrong with a control however the program runs: found while it is compiled
(define-for-syntax (check-control! who names args stx)
  (define (say message at) (raise-syntax-error (syntax-e who) message stx at))
  (when (and (is? who text-field text-area number-field combo-box slider radio-group choice icon-button list-view tree progress)
             (not (after-keyword args '#:name)) (not (after-keyword args '#:labelled-by)))
    (say "it needs a #:name: what a screen reader calls it, which nothing else in the window tells" #f))
  (let loop ([as args])
    (cond [(null? as) (void)]
          [(and (keyword? (syntax-e (car as))) (pair? (cdr as)))
           (define h (head-of (cadr as)))
           (when (and h (is? h set!) (regexp-match? #rx"^(on-|action$)" (keyword->string (syntax-e (car as)))))
             (say (format "~s wants a procedure, and this would be done at once: (lambda () ~s)" (syntax-e (car as)) (syntax->datum (cadr as))) (cadr as)))
           (loop (cddr as))]
          [else (when (and (is? who row column wrap-row grid stack scroll-area) (or (string? (syntax-e (car as))) (number? (syntax-e (car as)))))
                  (say (format "~s is no element; to show it write (text ~s)" (syntax-e (car as)) (if (string? (syntax-e (car as))) (syntax-e (car as)) (format "~a" (syntax-e (car as))))) (car as)))
                (loop (cdr as))])))

;; ---- applications -----------------------------------------------------------------------------------

(define-for-syntax (changing-options args) (define o (first-positional args)) (and o (not (constant? o)) o))
(define-syntax (app stx)
  (define call (cdr (syntax-e stx)))
  (define its (and (syntax? call) (syntax-property call 'rally-constructor)))
  (cond
    [(and its (is? (car its) choice radio-group) (pair? (syntax->list call)) (changing-options (cdr (syntax->list call))))
     => (lambda (options)       ; it is made with its options, so others make another one: when they or what they are called have changed
          (define args (cdr (syntax->list call)))
          (define label (after-keyword args '#:label))
          (with-syntax ([(them) (generate-temporaries #'(options))])
            (quasisyntax/loc stx
              (let ([following (derived-of #,(thunk-of options #`(let ([them #,options]) (cons them #,(if label #`(map #,label them) #'#f)))) #f)])
                (follow-child (lambda () (let ([them (car (signal-ref following))])
                                           #,(datum->syntax call (cons (car its) (let swap ([as args]) (if (eq? (car as) options) (cons #'them (cdr as)) (cons (car as) (swap (cdr as)))))) call))))))))]
    [its
     (define who (car its))
     (define args (cdr (syntax->list call)))
     (check-control! who (cdr its) args (datum->syntax call (cons who args) call))      ; as it is written, for the message
     ;; what these show first is no element. Any other may hold some, which shows when it runs
     (define first-kind (if (is? who text checkbox switch text-field text-area number-field combo-box radio-group choice image icon-button) 'value (child-of who args)))
     (define child-kind (child-of who args))
     (quasisyntax/loc stx
       (without-reading (lambda () (#%app #,(car (syntax-e call)) #,@(follow-all args (lambda (k) (cond [(keyword? k) (if (eq? k '#:key) #f 'value)] [(eqv? k 0) first-kind] [else child-kind])))
                                          #,@(writes who (cdr its) args call)))))]
    [else (syntax-case stx () [(_ . more) (syntax/loc stx (#%app . more))])]))

;; Procedures of Rally's of which some arguments may be a signal: those follow too
(define-syntax action* (following #'r:action '(#:enabled? #:checked?) '(run keys enabled? checked? icon edit)))
(define-syntax action-with* (following #'r:action-with '(#:enabled? #:checked?) '(id title run keys enabled? checked? icon edit)))
(define-syntax items-filter* (following #'r:items-filter '(0) '()))
(define-syntax items-sort* (following #'r:items-sort '(0) '(key)))
(define-syntax icon* (following #'r:icon '(0 #:size #:name #:foreground) (append (known-names #'image) '(size))))
(define-syntax open-window* (following #'r:open-window '(#:title #:edited? #:file) window-options))
;; What the other notation puts around an argument: a list of its own becomes one of Racket's. as-is: what never changes
(define (plain-value v) (if (treelist? v) (map plain-value (treelist->list v)) v))
(define-syntax-rule (as-is e) e)
;; original, which defines x: looked at where it stands at the top of a module, and nowhere else
(define-syntax (checked-in-module stx)
  (syntax-case stx () [(_ x v original) (if (eq? (syntax-local-context) 'module) #'(checked-define x v original) #'original)]))

;; What is read of items follows them, as a state's name does
(define (read-revision! xs) (define r (items-revision xs)) (when r (live-ref r)) (void))
(define (read-items-count xs) (read-revision! xs) (items-count xs))
(define (read-items-ref xs i) (read-revision! xs) (items-ref xs i))
(define (read-items->list xs) (read-revision! xs) (items->list xs))

;; ---- definitions ------------------------------------------------------------------------------------

(define-syntax (state stx)
  (syntax-parse stx
    [(_ name:id #:from s:expr) #'(begin (define its (state-from 'name s)) (define-syntax name (live #'its 'perhaps)))]
    [(_ name:id v:expr) #'(begin (define its (signal v #:name 'name)) (define-syntax name (live #'its 'yes)))]
    [(_ name:id) (raise-syntax-error #f "a state needs a value to begin with" stx)]))
(define (state-from name s)
  (unless (signal? s) (raise-argument-error 'state "signal?" s))
  s)
(define-syntax (derived stx)
  (syntax-parse stx
    [(_ name:id v:expr) #`(begin (define its (derived-of #,(thunk-of #'v) 'name)) (define-syntax name (live #'its 'no)))]))
(define-syntax-rule (snapshot e) (value-now (lambda () e)))
(define-syntax (signal-of stx)
  (syntax-parse stx
    [(_ x:id) #:when (live-of #'x) #`(a-signal #,(live-variable (live-of #'x)))]
    [(_ e:expr) (quasisyntax/loc stx (derived-of #,(thunk-of #'e) #f))]))
(define-for-syntax several-names '(define-values match-define match-define-values values))
(define (a-signal v) (if (signal? v) v (computed (lambda () v))))

;; (define x v) among the definitions of a module, a window or a part, or one that defines several names: x is then what it begins with, as define-values.
;; original: the form as it is written
(define-syntax (checked-define stx)
  (syntax-parse stx
    [(_ x v original)
     (define h (head-of #'v))
     (cond
       [(read-now #'v)
        => (lambda (s)
             (define-values (define-name snapshot-form) (if (and h (eq? (syntax-e h) 'quoted-groups)) (values "def" "snapshot(...)") (values "define" "(snapshot ...)")))     ; Rhombus's (translate.rkt)
             (define instead (if (memq (syntax-e #'x) several-names) "derived for each name" (format "derived in place of ~a" define-name)))
             (raise-syntax-error #f (format "this reads ~a once, and would not follow it: write ~a, or ~a around the value to keep what it is now" (syntax-e s) instead snapshot-form) #'original s))]
       [(or (not (pair? (syntax-e #'v))) (and h (is? h lambda λ case-lambda quote snapshot signal-of))) #'original]
       [else
        (define where (format "~a:~a:~a" (let ([s (syntax-source #'original)]) (if (path? s) (let-values ([(_b name _d) (split-path s)]) name) s)) (syntax-line #'original) (syntax-column #'original)))
        #`(begin (define-values () (begin (start-noting!) (values)))
                 original
                 (define-values () (begin (stop-noting! 'x #,where) (values))))])]))

;; ---- windows and parts ------------------------------------------------------------------------------

;; A menu's title as the name of a step
(define (step-title title) (regexp-replace* #rx"\u2026" (menu-label-text title) ""))
(define-syntax (kept stx) (raise-syntax-error #f "it stands in the body of a window, among its definitions: what it keeps is that window's" stx))
(define-syntaxes (this-work this-document)
  (let ([wrong (lambda (stx) (raise-syntax-error #f "it is known only in the body of a window that keeps something with (kept name value)" stx))]) (values wrong wrong)))
;; What body changes of what is kept is one step, with this name
(define-syntax (step stx)
  (syntax-parse stx
    [(_ label:expr (~alt (~optional (~seq #:group group:expr)) (~optional (~seq #:author author:expr))) ... form:expr ...+)
     #'(call-as-step label (~? group #f) (lambda () form ...) (~? (~@ #:author author)))]))

;; ---- commands ---------------------------------------------------------------------------------------

(begin-for-syntax
  ;; A command's name: (close m) does it to m, and by itself it is the command, for a button, a menu or a toolbar
  (struct command-name (variable run)
    #:property prop:procedure
    (lambda (self stx)
      (syntax-parse stx
        [(x a ...+) (quasisyntax/loc stx (#%app #,(command-name-run self) a ...))]
        [(x) (quasisyntax/loc stx (#%app #,(command-name-variable self)))]
        [_ (command-name-variable self)])))
  (define (mentions? s id)
    (let look ([s s]) (cond [(identifier? s) (free-identifier=? s id)] [(syntax? s) (look (syntax-e s))] [(pair? s) (or (look (car s)) (look (cdr s)))] [else #f])))
  (define-splicing-syntax-class option (pattern (~seq k:keyword v:expr)))
  (define-syntax-class thing #:attributes (name kind prompt [more 1])
    (pattern [name:id kind:expr prompt:expr more ...]))
  (define command-options '(keys enabled? press icon help gives)))
;; (command (name [thing kind "Which one?"] ...) "Title" option ... body ...+)
(define-syntax (command stx)
  (syntax-parse stx
    [(_ (name:id t:thing ...) title:expr o:option ... form:expr ...+)
     (define things (syntax->list #'(t.name ...)))
     (define options (append* (map list (syntax->list #'(o.k ...)) (syntax->list #'(o.v ...)))))
     (check-options! stx #'command (syntax->list #'(o.k ...)) command-options)
     (define enabled (after-keyword options '#:enabled?))
     (define rest (let loop ([os options]) (cond [(null? os) '()] [(eq? (syntax-e (car os)) '#:enabled?) (loop (cddr os))] [else (list* (car os) (cadr os) (loop (cddr os)))])))
     (with-syntax ([bring (if (eq? (syntax-local-context) 'module) #'require #'local-require)])
       (quasisyntax/loc stx
         (begin (bring (only-in rally/private/language/command make-command asks))
                (define run (let ([name (lambda (t.name ...) (call-as-step (step-title title) #f (lambda () form ...) #:open? #t))]) name))
                (define its (make-command 'name title run (list (asks 't.name t.kind t.prompt t.more ...) ...) #,@rest
                                          #,@(cond [(not enabled) '()]
                                                   [(and (pair? things) (mentions? enabled (car things))) #`(#:enabled? (lambda (#,(car things)) #,enabled))]
                                                   [else #`(#:enabled? #,(follow-one enabled 'value))])))
                (define-syntax name (command-name #'its #'run)))))]
    [_ (raise-syntax-error #f "(command (name [thing kind \"Which one?\"] ...) \"Title\" option ... body ...) is wanted" stx)]))

(define-syntax-parameter this-window
  (lambda (stx) (raise-syntax-error #f "it is known only in the body of a window" stx)))
(define (the-window now)
  (or now (raise-arguments-error 'this-window "the window is not open yet; read it in a procedure that runs later")))

(begin-for-syntax
  ;; a parameter as a procedure's, and what its name is bound to in the body
  (define-splicing-syntax-class parameter
    #:attributes (name variable [formal 1] keyword)
    (pattern (~seq (~optional k:keyword) (~or* name:id [name:id default:expr]))
             #:with variable (car (generate-temporaries #'(name)))
             #:attr keyword (and (attribute k) (string->symbol (keyword->string (syntax-e #'k))))
             #:with (formal ...) #`(#,@(if (attribute k) (list #'k) '()) #,(if (attribute default) #'[variable default] #'variable)))))

;; Its forms, then its element, which follows state as an argument does
(define-syntax (body stx)
  (syntax-parse stx
    [(_ form ...)
     (define forms (syntax->list #'(form ...)))
     #`(let () #,@(checked-body (drop-right forms 1)) (child #,(last forms)))]))
(define-syntax (child stx) (syntax-case stx () [(_ e) (follow-one #'e 'child)]))
(define-syntax-rule (with-parameters ([name variable] ...) e)
  (let-syntax ([name (live #'variable 'perhaps)] ...) e))

(define-syntax (part stx)
  (syntax-parse stx
    [(_ (name:id p:parameter ...) form:expr ...+)
     #:with (keyword ...) (filter values (attribute p.keyword))
     (quasisyntax/loc stx
       (begin (define its (let ([name (lambda (p.formal ... ...) (with-parameters ([p.name p.variable] ...) (body form ...)))]) name))
              (define-syntax name (part-name #'its '(keyword ...)))))]
    [(_ (name:id p:parameter ...)) (raise-syntax-error #f "a part needs an element, after its definitions" stx)]))

;; The names of the commands that forms declare, in their order; and an element in which they are
(define-for-syntax (commands-of forms)
  (filter values (for/list ([f (in-list forms)])
                   (syntax-case f () [(c (name . _) . _) (and (identifier? #'c) (is? #'c command) (identifier? #'name)) #'name] [_ #f]))))
(define-for-syntax (with-commands forms element)
  (define names (commands-of forms))
  (if (null? names) element #`(add-commands #,element (list #,@names))))
;; What the main submodule calls
(define-for-syntax (run-name stx) (datum->syntax stx '|run the window|))
(define-for-syntax (keeps? f) (define h (head-of f)) (and h (is? h kept)))

;; A window that keeps something with undo (kept.rkt) -> its application, an expression, and the definitions that go before. All of it is made here and in
;; no macro of its own: only so can its names be those that the (require) brings
(define-for-syntax (kept-window stx title options forms parameters variables place)
  (define (named k) (string->symbol (keyword->string (syntax-e k))))
  (define (pick-options keep?) (let loop ([os options]) (cond [(null? os) '()] [(keep? (named (car os))) (list* (car os) (cadr os) (loop (cddr os)))] [else (loop (cddr os))])))
  (for ([o (in-list options)] #:when (and (keyword? (syntax-e o)) (memq (named o) '(document title edited? file))))
    (raise-syntax-error 'window (format "this window keeps something with undo, and ~s follows from that: say with #:files or #:own-file where it is kept" (syntax-e o)) stx o))
  (define (given k) (after-keyword options k))
  (define-values (names firsts labels)
    (for/lists (ns fs ls) ([f (in-list (filter keeps? forms))])
      (syntax-parse f
        [(_ name:id v:expr (~optional (~seq #:label label:expr))) (values #'name #'v (if (attribute label) #'label #`(change-of 'name)))]
        [_ (raise-syntax-error 'kept "(kept name value) is wanted, or (kept name value #:label \"Change the Name\")" f)])))
  (define body
    (for/list ([f (in-list (drop-right forms 1))])
      (syntax-parse f
        [(_ name:id . _) #:when (keeps? f) (with-syntax ([label (for/first ([n names] [l labels] #:when (free-identifier=? n #'name)) l)]
                                                           [its (car (generate-temporaries #'(name)))])
                                             #`(begin (define its (kept-signal o '#,names 'name label)) (define-syntax name (live #'its 'yes))))]
        [_ f])))
  (define plain (pick-options (lambda (k) (not (memq k (append keep-options '(focus menus on-open)))))))
  (with-syntax ([this-work* (datum->syntax stx 'this-work)] [this-document* (datum->syntax stx 'this-document)]
                [(parameter ...) parameters] [(variable ...) variables])
    (values
     #`(with-parameters ([parameter variable] ...)
         (kept-app #,title '#,names (lambda () (list #,@firsts)) (lambda (o b) (reloadable #,place (view o b variable ...)))
                 #,@(pick-options (lambda (k) (and (memq k keep-options) (not (eq? k 'on-load)))))))
     (list
      #'(require (only-in rally/private/language/kept kept-app kept-signal open-kept run-kept change-of made opened-window opened-work opened-document))
      #`(define (view o b parameter ...)
          (in-window (opened-window o)
            (let ()
              (define work (opened-work o))
              (define-syntax this-work* (live #'work 'yes))
              (define this-document* (opened-document o))
              #,@(checked-body body)
              (define element (child #,(last forms)))
              (set-box! b (made (list #,@(commands-of forms))
                                #,(or (given '#:menus) #'#f)
                                (lambda (now)
                                  #,(if (given '#:focus) #`(focus! #,(given '#:focus) now) #'(void))
                                  #,(if (given '#:on-open) #`(#,(given '#:on-open)) #'(void)))
                                #,(or (given '#:on-load) #'void)
                                (list #,@(let loop ([os plain]) (if (null? os) '() (cons #`(cons '#,(car os) #,(cadr os)) (loop (cddr os))))))))
              element)))))))
(define-syntax (window stx)
  (unless (memq (syntax-local-context) '(module module-begin))
    (raise-syntax-error #f "a window is described at the top of a module, outside every other form" stx))
  (define-values (options forms)
    (syntax-parse stx
      [(_ (~optional (_:id . _)) (~optional _:string) o:option ... form:expr ...) (values (append* (map list (syntax->list #'(o.k ...)))) (syntax->list #'(form ...)))]
      [_ (raise-syntax-error #f "(window \"Title\" option ... definition ... element) is wanted, or (window (name parameter ...) \"Title\" option ... definition ... element)" stx)]))
  (define keeping (filter keeps? forms))
  (check-options! stx #'window options (append window-options keep-options))
  (when (null? keeping)
    (for ([o (in-list options)] #:when (memq (string->symbol (keyword->string (syntax-e o))) keep-options))
      (raise-syntax-error 'window (format "~s says where a window has what it keeps, and this one keeps nothing: (kept name value) in it does" (syntax-e o)) stx o)))
  (when (null? forms) (raise-syntax-error #f "a window needs an element, after its title, its options and its definitions" stx))
  (syntax-parse stx
    [(_ (name:id p:parameter ...) title:string o:option ... form:expr ...+)
     #:when (pair? keeping)
     (define-values (its-app definitions) (kept-window stx (attribute title) (append* (map list (syntax->list #'(o.k ...)) (syntax->list #'(o.v ...)))) forms #'(p.name ...) #'(p.variable ...) #''name))
     (quasisyntax/loc stx
       (begin #,@definitions
              (define (name p.formal ... ...) (open-kept #,its-app #f))))]
    [(_ title:string o:option ... form:expr ...+)
     #:when (pair? keeping)
     #:with open (datum->syntax stx 'open-main-window)
     #:with run (run-name stx)
     (define-values (its-app definitions) (kept-window stx (attribute title) (append* (map list (syntax->list #'(o.k ...)) (syntax->list #'(o.v ...)))) forms #'() #'() #''main))
     (quasisyntax/loc stx
       (begin #,@definitions
              (define its #,its-app)
              (define (open [path #f]) (open-kept its path))
              (define (run) (run-kept its))
              (provide open)))]
    [_ #:when (pair? keeping) (raise-syntax-error #f "a window that keeps something with undo needs a title: the name of the program, for its menus and its folder" stx)]
    [(_ (name:id p:parameter ...) (~optional title:string) o:option ... form:expr ...+)
     (quasisyntax/loc stx
       (begin (define (view w p.name ...) (let () (window-body w ((~? (~@ #:title title)) (~@ o.k o.v) ...) form ...)))
              (define (name p.formal ... ...) (opened (w) (reloadable 'name (view w p.variable ...))))))]
    [(_ (~optional title:string) o:option ... form:expr ...+)
     #:with open (datum->syntax stx 'open-main-window)
     #:with run (run-name stx)
     (quasisyntax/loc stx
       (begin (define (run) (void (open)) (wait-for-windows))
              (define (view w) (window-body w ((~? (~@ #:title title)) (~@ o.k o.v) ...) form ...))
              (define (open) (opened (w) (reloadable 'main (view w))))
              (provide open)))]))
;; The options are inside the body, so that they can name its definitions. The window is not open yet when they are evaluated: they are kept in w
(define-syntax (window-body stx)
  (syntax-parse stx
    [(_ w (option ...) form ...)
     (define forms (syntax->list #'(form ...)))
     (define options (syntax->list #'(option ...)))
     (define (given k) (after-keyword options k))
     (define plain (let loop ([os options]) (cond [(null? os) '()] [(memq (syntax-e (car os)) '(#:document #:focus #:menus #:on-open)) (loop (cddr os))] [else (list* (car os) (cadr os) (loop (cddr os)))])))
     #`(in-window (window-now w)
         (let ()
           #,@(checked-body (drop-right forms 1))
           (define element #,(with-commands (drop-right forms 1) #`(child #,(last forms))))
           (set-opening-how! w (lambda (content)
                                 #,(if (given '#:menus) #`(set-menu-bar! #,(given '#:menus)) #'(void))
                                 #,(let ([options (follow-all plain (lambda (k) (and (memq k '(#:title #:edited? #:file)) 'value)))])
                                     (if (given '#:document)
                                         #`((document-window) #,@options #,(given '#:document) content)
                                         #`(open-window #,@options content)))))
           (set-opening-then! w (lambda (now)
                                  #,(if (given '#:focus) #`(focus! #,(given '#:focus) now) #'(void))
                                  #,(if (given '#:on-open) #`(#,(given '#:on-open)) #'(void))))
           element))]))
;; window: once it is open. how: what opens it with its content. then: what follows
(struct opening ([window #:mutable] [how #:mutable] [then #:mutable]))
(define (window-now w) (opening-window w))
(define-syntax-rule (in-window now e) (syntax-parameterize ([this-window (lambda (stx) (syntax-case stx () [x (identifier? #'x) #'(the-window now)]))]) e))
(define-syntax-rule (opened (w) content)
  (without-reading (lambda ()
    (define w (opening #f #f #f))
    (define made content)
    (define now ((opening-how w) made))
    (set-opening-window! w now)
    ((opening-then w) now)
    now)))
;; loaded only for a window with a document, whose program has loaded it
(define-runtime-module-path-index documents "../windows/documents.rkt")
(module compiled-too racket/base (require (for-label (only-in "../windows/documents.rkt"))))
(define (document-window) (load-late documents 'open-document-window))

(define-syntax (each stx)
  (syntax-parse stx
    [(_ ([x:id items:expr]) #:key key:expr o:option ... form:expr ...+)
     #:when (not (mentions? #'key #'x))
     (raise-syntax-error #f (format "the key says nothing of the item, so all of them would have the same: write it with ~a, as (~a ~a)" (syntax-e #'x) (if (identifier? #'key) (syntax-e #'key) "task-id") (syntax-e #'x)) stx #'key)]
    [(_ ([x:id items:expr]) #:key key:expr o:option ... form:expr ...+)
     (quasisyntax/loc stx
       (without-reading (lambda ()
         (each-child #,(follow-one #'items 'value) (lambda (x) key) (lambda (variable) (let-syntax ([x (live #'variable 'no)]) (body form ...)))
                     '(o.k ...) (list #,@(for/list ([v (in-list (syntax->list #'(o.v ...)))]) (follow-one v 'value)))))))]
    [(_ ([x:id items:expr]) . _) (raise-syntax-error #f "an item needs a #:key, first of all: what tells it from the others while the list changes, as (task-id t)" stx)]
    [_ (raise-syntax-error #f "(each ([name items]) #:key key option ... element) is wanted" stx)]))

;; ---- the module -------------------------------------------------------------------------------------

(define-syntax (module-begin stx)
  (syntax-parse stx
    [(_ form ...)
     (define forms (syntax->list #'(form ...)))
     (define (main-window? f)
       (syntax-case f () [(h second . _) (and (identifier? #'h) (free-identifier=? #'h #'window) (not (pair? (syntax-e #'second)))) #t] [_ #f]))
     (define mains (filter main-window? forms))
     (when (> (length mains) 1)
       (raise-syntax-error 'window "the module has a window that opens by itself already; give this one a name: (window (name) \"Title\" ...)" (cadr mains)))
     (define (configures? f) (syntax-case f () [(h name . _) (and (identifier? #'h) (memq (syntax-e #'h) '(module module*)) (eq? (syntax-e #'name) 'configure-runtime)) #t] [_ #f]))
     #`(#%module-begin
        ;; Racket runs this one before it reads the rest of the program that it is started with, so the window comes sooner (rally/startup.rkt). racket/base's own
        ;; is the same without rally/startup; a program that writes one keeps it
        #,@(if (ormap configures? forms) '() (list (quote-syntax (module configure-runtime '#%kernel (#%require rally/startup racket/runtime-config) (configure #f)))))
        #,@(checked-body forms)
        #,@(if (null? mains) '() (with-syntax ([run (run-name (car mains))]) (list #'(module+ main (run))))))]))
