#lang racket/base
;; What the sources say of foreign functions, messages, structures and numbers, held against the system's own headers (rally #987).
;; A wrong width or a wrong place in a structure corrupts memory in silence, and Racket cannot see it: a C++ compiler can.
;;
;;   racket rally-tools/foreign-check.rkt --emit <system> <folder>    system: linux, windows, macos, or rally for the Rust libraries.
;;       writes <system>.cpp (.mm for macos), to be compiled and never run, and says what it covers and what it does not
;;
;; The compiler then says the module and the line in it that is wrong. docs/RELEASING.md, "Foreign calls against the headers", has the commands.
;;
;; What is read, all of it from the sources as they are written:
;;   (define-gtk name (_fun ...) #:c-id other), (get-ffi-obj "name" lib (_fun ...)), and any form of a module's own of either shape
;;   (com-call 9 'ITaskbarList3::SetProgressValue type ...), com-method and spelling-windows.rkt's method; com-class's methods
;;   (c-type "WNDPROC" (_fun ...))              a function's type that the header has a name for
;;   (define-cstruct _MSG (...))                its size and each field
;;   (define-abi-fact name value #:c "...")     a number and the C expression it is
;;   (define WM_PAINT #x000F)                   a number under the header's own name. One that is Rally's has a dash in its name
;;   (tell receiver message: #:type type value), tellv, define-callback-class and the blocks of host/cocoa/ffi.rkt
(require racket/cmdline racket/file racket/list racket/match racket/path racket/runtime-path racket/string)
(provide systems emit)
(define-runtime-path root "..")
(define-runtime-path here "foreign")

(define systems '(linux windows macos rally))

;; ---- which sources ---------------------------------------------------------------------------------

(define (source-files)
  (sort (for/list ([p (in-directory (build-path root "rally") (lambda (d) (not (member (path->string (file-name-from-path d)) '("compiled" "tests" "tools" "scribblings")))))]
                   #:when (path-has-extension? p #".rkt"))
          (simplify-path p))
        path<?))
(define (relative p) (string-join (map path->string (explode-path (find-relative-path (simplify-path (path->complete-path root)) p))) "/"))
;; The systems whose headers a module's calls are held against
(define (systems-of file)
  (cond
    [(regexp-match? #rx"/host/win32/|-windows[.]rkt$" file) '(windows)]
    [(regexp-match? #rx"/host/cocoa/|-macos[.]rkt$|/drawing/metal[.]rkt$" file) '(macos)]
    [(regexp-match? #rx"/host/gtk/|-unix[.]rkt$" file) '(linux)]
    [(regexp-match? #rx"/c-memory[.]rkt$" file) '(linux)]
    [(regexp-match? #rx"/skia/library[.]rkt$|/native/accesskit[.]rkt$" file) '(rally)]
    [(regexp-match? #rx"/icu[.]rkt$" file) '(linux windows)]          ; Apple gives no headers for its ICU
    [(regexp-match? #rx"/sqlite-ffi[.]rkt$" file) '(linux macos)]     ; Windows has none
    [else '(linux macos windows)]))
;; One function of a module that is for more systems than the function is
(define functions-elsewhere
  (hash "FlushFileBuffers" '(windows) "open" '(linux macos) "close" '(linux macos) "fsync" '(linux macos) "fcntl" '(macos)
        "chdir" '(linux macos) "getcwd" '(linux macos) "malloc_trim" '(linux)))
(define constants-elsewhere (hash "F_FULLFSYNC" '(macos)))

;; What the header calls a structure or a field that Racket calls otherwise
(define records (hash "graphene_point" "graphene_point_t" "cups_dest" "cups_dest_t"))
(define fields (hash "REASON_CONTEXT.text" "Reason.SimpleReasonString" "REASON_CONTEXT.more1" #f "REASON_CONTEXT.more2" #f "GTypeQuery.name" "type_name"
                     "PangoAttribute.class" "klass" "PangoAttribute.start" "start_index" "PangoAttribute.end" "end_index"
                     "EventTypeSpec.class" "eventClass" "EventTypeSpec.kind" "eventKind"
                     "CREDENTIALW.LastWrittenLow" "LastWritten.dwLowDateTime" "CREDENTIALW.LastWrittenHigh" "LastWritten.dwHighDateTime"))
;; Arguments that are right and that the compiler would refuse: (function . argument) -> why
(define accepted
  (hash '("CreateDIBSection" . 2) "a BITMAPINFO begins with its header, and 32-bit pixels have no colours after it"))

;; ---- reading a module ------------------------------------------------------------------------------

(struct place (file line))
(struct entry (place kind name text unknown))        ; text: the C++; unknown: the types in it that say nothing, or '()

(define (read-module path)
  (parameterize ([read-accept-reader #t] [read-accept-lang #t])
    (call-with-input-file path (lambda (in) (port-count-lines! in) (read-syntax path in)))))
(define (datum s) (if (syntax? s) (syntax->datum s) s))
(define (kids s) (or (syntax->list s) '()))
(define (head s) (let ([l (syntax->list s)]) (and (pair? l) (let ([h (syntax-e (car l))]) (and (symbol? h) h)))))
(define (line-of s) (or (syntax-line s) 1))
;; (visit form parents), outermost first; parents: the nearest first
(define (walk s visit [parents '()])
  (define l (syntax->list s))
  (when l
    (visit s parents)
    (for ([k (in-list l)]) (walk k visit (cons s parents)))))
(define (sub-forms s) (define found '()) (walk s (lambda (f parents) (set! found (cons f found)))) (reverse found))

;; The names of C types that a module defines, and those of the modules it requires: name -> its form, or (record file name)
(struct record (id fields packed?))
(define modules (make-hash))        ; path -> its types
(define (types-of path)
  (hash-ref! modules path
    (lambda ()
      (hash-set! modules path (hasheq))              ; modules in a circle
      (define s (read-module path))
      (define forms (sub-forms s))
      (define required
        (for*/fold ([all (hasheq)])
                   ([f (in-list forms)] #:when (eq? (head f) 'require)
                    [w (in-list (flatten (datum f)))] #:when (and (string? w) (regexp-match? #rx"[.]rkt$" w))
                    [p (in-value (simplify-path (build-path (path-only path) w)))] #:when (file-exists? p))
          (for/fold ([all all]) ([(k v) (in-hash (types-of p))]) (hash-set all k v))))
      (for/fold ([all required]) ([f (in-list forms)])
        (match (datum f)
          [(list 'define (? type-name? id) form) (hash-set all id (if (hash-has-key? base-types id) (hash-ref all id form) form))]
          [(list-rest 'define-cstruct (? type-name? id) said options)
           (define name (substring (symbol->string id) 1))
           (hash-set all id (record (format "of_~a_~a" (regexp-replace* #rx"[^A-Za-z0-9]" (path->string (path-replace-extension (file-name-from-path path) #"")) "_") name)
                                    said (and (memq '#:alignment options) #t)))]
          [_ all])))))
(define (type-name? s) (and (symbol? s) (regexp-match? #rx"^_[A-Za-z]" (symbol->string s))))

;; ---- types -----------------------------------------------------------------------------------------

;; Racket's own types: what check.hpp says for one, and the C type of a field
(define base-types
  (let ([int (lambda (c) (cons (format "Int<~a>" c) c))] [text (lambda (n) (cons (format "Text<~a>" n) "void *"))] [pointer (cons "Pointer" "void *")])
    (hasheq '_int8 (int "int8_t") '_sint8 (int "int8_t") '_uint8 (int "uint8_t") '_byte (int "uint8_t") '_sbyte (int "int8_t")
            '_int16 (int "int16_t") '_uint16 (int "uint16_t") '_int32 (int "int32_t") '_uint32 (int "uint32_t") '_int64 (int "int64_t") '_uint64 (int "uint64_t")
            '_short (int "short") '_ushort (int "unsigned short") '_int (int "int") '_uint (int "unsigned") '_long (int "long") '_ulong (int "unsigned long")
            '_llong (int "long long") '_ullong (int "unsigned long long") '_size (int "size_t") '_ssize (int "ptrdiff_t")
            '_intptr (cons "Address<intptr_t>" "intptr_t") '_uintptr (cons "Address<uintptr_t>" "uintptr_t")
            '_bool (cons "Truth" "int") '_stdbool (cons "Bool" "bool") '_float (cons "Real<float>" "float") '_double (cons "Real<double>" "double")
            '_void (cons "Nothing" "void") '_pointer pointer '_gcpointer pointer '_bytes pointer '_bytes/nul-terminated pointer
            '_fpointer (cons "AnyFunction" "void *") '_f64vector (cons "Items<Real<double>>" "void *")
            '_string (text 1) '_string/utf-8 (text 1) '_string/locale (text 1) '_string/latin-1 (text 1) '_path (text 1) '_file (text 1) '_string/utf-16 (text 2)
            ;; ffi/unsafe/objc's
            '_id pointer '_NSString pointer '_Class pointer '_SEL pointer '_Protocol pointer '_BOOL (cons "Bool" "bool"))))

(define arrows '(-> f:->))
(define function-heads '(_fun _wfun _cprocedure _icu))
(define (function-type? v types)
  (cond [(and (pair? v) (memq (car v) function-heads)) v]
        [(and (type-name? v) (hash-ref types v #f)) => (lambda (form) (and (not (record? form)) (function-type? form types)))]
        [(and (pair? v) (eq? (car v) 'c-type)) (function-type? (caddr v) types)]
        [else #f]))

(define unknown (make-parameter #f))      ; a box of the types that could not be told
(define (unknown! v) (when (unknown) (set-box! (unknown) (cons v (unbox (unknown))))) "Unknown")

;; v, a type as it is written -> the type for check.hpp
(define (said v types)
  (match v
    [(? symbol?)
     (cond
       [(hash-ref types v #f) => (lambda (form) (if (record? form) (format "Record<~a>" (record-id form)) (said form types)))]
       [(hash-ref base-types v #f) => car]
       [(regexp-match #rx"^(_.*)-pointer(/null)?$" (symbol->string v))
        => (lambda (m) (define r (hash-ref types (string->symbol (cadr m)) #f)) (if (record? r) (format "To<Record<~a>>" (record-id r)) (unknown! v)))]
       [else (unknown! v)])]
    [(list '_ptr _ t _ ...) (format "To<~a>" (said t types))]
    [(list (or '_list '_vector) _ t _ ...) (format "Items<~a>" (said t types))]
    [(list '_bytes _ ...) "Pointer"]
    [(list 'make-ctype t _ ...) (said t types)]
    [(list (or '_or-null '_gcable) t) (said t types)]
    [(list '_cpointer _ ...) "Pointer"]
    [(list 'c-type _ t) (said t types)]
    [(cons (? (lambda (h) (memq h function-heads))) _)
     (define-values (fixed result arguments) (signature v types))
     (format "Function<~a>" (string-join (cons result arguments) ", "))]
    [_ (unknown! v)]))
;; the C type of a field, before its name and after it
(define (declared v types)
  (match v
    [(list '_array t n) (define-values (before after) (declared t types)) (values before (format "[~a]~a" n after))]
    [(? symbol?)
     (define form (hash-ref types v #f))
     (cond [(record? form) (values (record-id form) "")]
           [form (declared form types)]
           [(hash-ref base-types v #f) => (lambda (b) (values (cdr b) ""))]
           [else (unknown! v) (values "void *" "")])]
    [_ (values "void *" "")]))

;; A function's type -> how many arguments come before "...", or -1; its result; its arguments
(define (signature v types)
  (match v
    [(list-rest '_cprocedure arguments result _)
     (values -1 (said result types)
             (match arguments
               [(list 'list t ...) (for/list ([t (in-list t)]) (said t types))]
               [_ (list (unknown! arguments))]))]
    [(cons kind parts)
     (define-values (fixed plain)
       (let loop ([l parts] [fixed -1] [kept '()])
         (match l
           ['() (values fixed (reverse kept))]
           [(list-rest '#:varargs-after n more) (loop more n kept)]
           [(list-rest (? keyword?) _ more) (loop more fixed kept)]
           [(cons a more) (loop more fixed (cons a kept))])))
     (define-values (before after) (splitf-at plain (lambda (p) (not (memq p arrows)))))
     (define arguments (for/list ([a (in-list before)]) (said (its-type a) types)))
     (values fixed
             (if (pair? after) (said (its-type (cadr after)) types) (unknown! v))
             ;; icu.rkt's own form: where the status goes comes last
             (if (eq? kind '_icu) (append arguments (list "To<Int<int32_t>>")) arguments))]))
;; (id : type = value), (id : type), (type = value) or the type
(define (its-type a)
  (match a
    [(list _ ': t _ ...) t]
    [(list t '= _ ...) t]
    [_ a]))

;; ---- what a module says ----------------------------------------------------------------------------

(define (with-unknown thunk) (define b (box '())) (define text (parameterize ([unknown b]) (thunk))) (values text (reverse (unbox b))))

(define (c-name? s) (regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*$" s))
(define (said-name v) (match v [(? string?) v] [(list 'quote (? symbol? s)) (symbol->string s)] [(list 'if _ _ (? string? v)) v] [_ #f]))
(define (method-name v) (match v [(list 'quote (? symbol? s)) (regexp-match #px"^(\\w+)::(\\w+)$" (symbol->string s))] [_ #f]))
(define (number-of v)
  (match v
    [(? real?) v]
    [(list '- (? real? a)) (- a)]
    [(list '- (? real? a) (? real? b)) (- a b)]
    [(list 'expt (? real? a) (? real? b)) (expt a b)]
    [(list 'sub1 a) (let ([n (number-of a)]) (and n (sub1 n)))]
    [(list '- a) (let ([n (number-of a)]) (and n (- n)))]
    [(list 'arithmetic-shift a b) (let ([a (number-of a)] [b (number-of b)]) (and a b (arithmetic-shift a b)))]
    [(list 'bitwise-ior a ...) (let ([l (map number-of a)]) (and (andmap values l) (apply bitwise-ior l)))]
    [_ #f]))
(define (literal n)
  (cond [(not (exact-integer? n)) (number->string (exact->inexact n))]
        [(> n #x7FFFFFFFFFFFFFFF) (format "(long long)~aULL" n)]
        [(= n (- (expt 2 63))) "(-9223372036854775807LL - 1)"]
        [else (format "~aLL" n)]))
;; Under the header's own name: a module's numbers with a small letter at the start, or a dash, are its own
(define (header-name? name system)
  (and (c-name? name)
       (or (regexp-match? #px"^[A-Z][A-Z0-9]*_[A-Za-z0-9_]+$|^[A-Z][A-Z0-9]{3,}$" name)
           (and (eq? system 'macos) (regexp-match? #px"^(NS|UN|CF|CG|MTL|k[A-Z])[A-Za-z0-9]+$" name))
           (and (eq? system 'windows) (regexp-match? #px"^(JobObject|PowerRequest)[A-Za-z]+$" name)))))

;; -> entries for one system, and the function types that are nowhere told of
(define (entries-of path system)
  (define file (relative path))
  (define here? (memq system (systems-of file)))
  (define s (and here? (read-module path)))
  (define types (if here? (types-of path) (hasheq)))
  (define found '())
  (define left '())
  (define (add! at kind name make)
    (define-values (text unknown) (with-unknown make))
    (when text (set! found (cons (entry (place file (line-of at)) kind name text unknown) found))))
  (define seen (make-hasheq))
  (define (function! at name type)
    (when (memq system (hash-ref functions-elsewhere name (systems-of file)))
      (add! at 'function name
            (lambda ()
              (define-values (fixed result arguments) (signature type types))
              (define said (for/list ([a (in-list arguments)] [i (in-naturals 1)]) (if (hash-ref accepted (cons name i) #f) "Pointer" a)))
              (format "RALLY_FUNCTION(~a, ~a, ~a);" name fixed (string-join (cons result said) ", "))))))
  (define (method! at interface name index result arguments)
    (add! at 'method (format "~a::~a" interface name)
          (lambda () (format "RALLY_METHOD(~a, ~a, ~a, ~a);" interface name index
                             (string-join (list* (if (string? result) result (said result types)) "Pointer" (for/list ([a (in-list arguments)]) (if (string? a) a (said a types)))) ", ")))))
  (when s
    ;; what is inside a type is told of with it
    (define (inside-type? parents) (for/or ([p (in-list parents)]) (memq (head p) function-heads)))
    (walk s
      (lambda (f parents)
        (define h (head f))
        (define d (datum f))
        (match d
          ;; ---- functions
          [(cons (? (lambda (h) (memq h function-heads))) _)
           (unless (or (inside-type? parents) (pair? (filter (lambda (p) (memq (head p) '(define-syntax-rule define-syntax syntax-case with-syntax))) parents)))
             (define p (car parents))
             (define pd (datum p))
             (define named
               (match pd
                 [(list-rest (? (lambda (h) (and (symbol? h) (regexp-match? #rx"^define-" (symbol->string h))))) (? symbol? id) more)
                  (define other (memq '#:c-id more))
                  (or (and other (symbol->string (cadr other))) (ormap said-name more) (symbol->string id))]
                 [(list 'define _ ...) #f]
                 [(list-rest (or 'callback-type 'cast 'c-type 'objc-block) _) #f]
                 [(list _ ...) (let ([names (filter-map said-name pd)]) (and (pair? names) (last names)))]      ; its library may be named before it
                 [_ #f]))
             (cond
               [(and named (c-name? named)) (function! f named d)]
               [(eq? (head p) 'c-type) (void)]
               [(ormap method-name (if (pair? pd) pd '()))
                => (lambda (m)
                     (define index (findf exact-nonnegative-integer? pd))
                     (define-values (_f result arguments) (signature d types))
                     (method! f (cadr m) (caddr m) index result (cdr arguments)))]
               [else (set! left (cons (list file (line-of f) (match pd [(list 'define id _ ...) id] [_ (or (head p) '?)]) d) left))]))]
          [(list 'c-type (? string? name) type)
           (add! f 'type name
                 (lambda () (define form (function-type? type types))
                            (define-values (fixed result arguments) (signature form types))
                            (format "RALLY_TYPE(~a, ~a, ~a);" name fixed (string-join (cons result arguments) ", "))))]
          ;; ---- COM
          [(list (or 'com-call 'com-method) (? exact-nonnegative-integer? index) name arguments ...)
           (define m (method-name name))
           (when m (method! f (cadr m) (caddr m) index "Int<int32_t>" arguments))]
          [(list 'method _ (? exact-nonnegative-integer? index) name (? symbol? type))
           (define m (method-name name))
           (define form (function-type? type types))
           (when (and m form)
             (define-values (_f result arguments) (signature form types))
             (method! f (cadr m) (caddr m) index result (cdr arguments)))]
          [(list 'com-class _ parts ...)
           (let loop ([parts parts] [index 3])
             (match parts
               [(list-rest name _ (list 'com-type arguments ...) more)
                (define m (method-name name))
                (when m (method! f (cadr m) (caddr m) index "Int<int32_t>" arguments))
                (loop more (add1 index))]
               [_ (void)]))]
          ;; ---- structures and numbers
          [(list-rest 'define-cstruct (? type-name? id) said-fields options)
           (add! f 'record (substring (symbol->string id) 1) (lambda () (record-text (hash-ref types id) (substring (symbol->string id) 1) types)))]
          [(list 'define-abi-fact name value '#:c (? string? c))
           (add! f 'fact (symbol->string name) (lambda () (format "RALLY_NUMBER((~a), ~a);" c (literal (number-of value)))))]
          [(list 'define (? symbol? name) value)
           (define word (symbol->string name))
           (define n (number-of value))
           (when (and n (header-name? word system) (memq system (hash-ref constants-elsewhere word (systems-of file))))
             (add! f 'number word (lambda () (format "RALLY_NUMBER((~a), ~a);" word (literal n)))))]
          [_ (void)])))
    (when (eq? system 'macos)
      (for ([e (in-list (messages-of s file types))]) (set! found (cons e found)))))
  (values (reverse found) (reverse left)))

(define (record-text r name types)
  (define c (hash-ref records name name))
  (define mirror (record-id r))
  (define packed? (record-packed? r))
  (define lines
    (for/list ([f (in-list (record-fields r))])
      (define-values (before after) (declared (cadr f) types))
      (format "~a f_~a~a;" before (regexp-replace* #rx"-" (symbol->string (car f)) "_") after)))
  (define checks
    (for*/list ([f (in-list (record-fields r))]
                [own (in-value (regexp-replace* #rx"-" (symbol->string (car f)) "_"))]
                [theirs (in-value (hash-ref fields (format "~a.~a" name (car f)) own))] #:when theirs)
      (match (cadr f)
        [(list '_array _ ...) (format "static_assert(offsetof(~a, ~a) == offsetof(~a, f_~a), \"where ~a.~a is\");" c theirs mirror own c theirs)]
        [t (format "RALLY_FIELD(~a, ~a, ~a, f_~a, rally::~a);" c theirs mirror own (said t types))])))
  (string-join (append (list (format "~astruct ~a { ~a };~a" (if packed? "RALLY_PACKED " "") mirror (string-join lines " ") (if packed? " RALLY_UNPACKED" ""))
                             (format "RALLY_MIRROR(~a, ~a);" c mirror))
                       checks)
               " "))

;; ---- messages to Cocoa's objects -------------------------------------------------------------------

;; The method's own words, as "initWithFrame:", and what is given for each
(define (words-of parts)
  (let loop ([l parts] [words '()] [given '()])
    (match l
      ['() (values (reverse words) (reverse given))]
      [(list word) (values (reverse (cons word words)) (reverse given))]
      [(list-rest word '#:type t v more) (loop more (cons word words) (cons (cons t v) given))]
      [(list-rest word v more) (loop more (cons word words) (cons (cons '_id v) given))])))
(define (message-parts d)
  (match d
    [(list 'tell '#:type t receiver parts ...) (values t receiver parts)]
    [(list 'tell receiver parts ...) (values '_id receiver parts)]
    [(list 'tellv receiver parts ...) (values #f receiver parts)]
    [_ (values #f #f #f)]))

;; The blocks that host/cocoa/ffi.rkt makes: what each is, without the block itself, its first argument
(define (block-kind v types)
  (match v
    [(list 'completion-block _ ...) "Function<Nothing, Int<long>>"]
    [(list 'file-block _ ...) "Function<Nothing, Pointer, Pointer>"]
    [(list 'consent-block _ ...) "Function<Nothing, Bool, Pointer>"]
    [_ #f]))

(define (messages-of s file types)
  (define found '())
  (define (add! at name make)
    (define-values (text unknown) (with-unknown make))
    (set! found (cons (entry (place file (line-of at)) 'message name text unknown) found)))
  (define classes
    (for*/hasheq ([f (in-list (sub-forms s))] #:when (memq (head f) '(import-class define-callback-class define-objc-class)) [d (in-value (datum f))]
                  #:when (and (symbol? (cadr d)) (or (eq? (car d) 'import-class) (pair? (cddr d))))
                  [name (in-list (if (eq? (car d) 'import-class) (cdr d) (list (cadr d))))])
      (values name (if (eq? (car d) 'import-class) name (caddr d)))))
  ;; A receiver as an expression of the header's own type; (id)0 where the source does not tell.
  ;; near: the forms round it, in which a name may be defined by a message
  (define (receiver v near depth)
    (match v
      [(? symbol?)
       (cond
         [(hash-ref classes v #f) => (lambda (c) (if (eq? c v) (symbol->string v) (symbol->string c)))]
         [(hash-ref receivers (cons file v) #f) => (lambda (c) (format "((~a)0)" c))]
         [(> depth 4) "((id)0)"]
         [else
          (define values-of
            (remove-duplicates
             (for*/list ([f (in-list near)] [d (in-value (datum f))]
                         [e (in-value (match d
                                        [(list 'define (== v) e) e]
                                        [(list (== v) (and e (list-rest (or 'tell 'retain 'and) _))) e]
                                        [_ #f]))]
                         #:when e)
               (receiver e near (add1 depth)))))
          (if (= (length values-of) 1) (car values-of) "((id)0)")])]
      [(list 'retain e) (receiver e near depth)]
      [(list 'and _ ... e) (receiver e near depth)]
      [(list (or 'tell) _ ...)
       (define-values (type to parts) (message-parts v))
       (define-values (words given) (words-of parts))
       (cond
         [(and (memq type '(_id)) (or (null? given) (= (length words) (length given))))
          (define inner (receiver to near depth))
          ;; alloc and the inits answer instancetype, or id in older classes: the class is told here
          (define class (match to [(? symbol?) (hash-ref classes to #f)] [(list 'tell (? symbol? c) 'alloc) (hash-ref classes c #f)] [_ #f]))
          (cond [(and class (regexp-match? #rx"^(alloc|new|init)" (symbol->string (car words)))) (format "((~a *)0)" class)]
                [else (message inner words given #f)])]
         [else "((id)0)"])]
      [_ "((id)0)"]))
  (define (message to words given near)
    (format "[~a ~a]" to
            (if (null? given) (car words)
                (string-join (for/list ([w (in-list words)] [g (in-list given)])
                               (format "~a rally::given<rally::~a>()" w (or (block-kind (cdr g) types) (said (car g) types))))
                             " "))))
  (walk s
    (lambda (f parents)
      (define d (datum f))
      (match d
        [(list (or 'tell 'tellv) _ _ ...)
         (unless (for/or ([p (in-list parents)]) (memq (head p) '(define-syntax-rule define-syntax)))
           (define-values (type to parts) (message-parts d))
           (define-values (words given) (words-of parts))
           (when (and (pair? words) (andmap symbol? words) (or (null? given) (= (length words) (length given))))
             ;; the definition the message is in, at the top of the module
             (define near (let ([l (reverse parents)]) (if (> (length l) 2) (sub-forms (list-ref l 2)) '())))
             (add! f (string-append* (map symbol->string words))
                   (lambda ()
                     (format "RALLY_MESSAGE(~a, ~a);" (if type (format "rally::~a" (said type types)) "rally::Unread") (message (receiver to near 0) words given near))))))]
        [(list-rest (or 'define-callback-class 'define-objc-class) name super more)
         (for ([m (in-list (kids f))])
           (match (datum m)
             [(list '-a (? keyword?) ... result (list parts ...) _ ...) (method! add! m result parts types)]
             [(list '-a '#:while-waiting result (list parts ...) _ ...) (method! add! m result parts types)]
             [_ (void)]))]
        [_ (void)])))
  (reverse found))
;; A method that AppKit calls, as the header of some class or protocol has it. One of Rally's own begins with "rally"
(define (method! add! at result parts types)
  (define-values (words given)
    (let loop ([l parts] [words '()] [given '()])
      (match l
        ['() (values (reverse words) (reverse given))]
        [(list-rest word (list t _) more) (loop more (cons word words) (cons t given))]
        [(cons word more) (loop more (cons word words) given)])))
  (define name (string-append* (map symbol->string words)))
  (unless (regexp-match? #rx"^rally" name)
    (add! at name
          (lambda ()
            (format "RALLY_MESSAGE(rally::~a, [((id)0) ~a]);" (said result types)
                    (if (null? given) (car words)
                        (string-join (for/list ([w (in-list words)] [t (in-list given)]) (format "~a rally::given<rally::~a>()" w (said t types))) " ")))))))

;; What a name in a module is, where the message alone fits methods of several classes that differ
(define receivers (hash))

;; ---- Rust ------------------------------------------------------------------------------------------

;; What Rally's own libraries give out, from their sources, as C declares it
(define (rust-declarations)
  (define seen (make-hash))
  (string-join
   (for*/list ([crate (in-list '("rally-skia" "rally-accesskit"))]
               [p (in-directory (build-path root "native" crate "src"))] #:when (path-has-extension? p #".rs")
               [m (in-list (regexp-match* #px"pub\\s+(?:unsafe\\s+)?extern\\s+\"C\"\\s+fn\\s+(\\w+)\\s*\\(([^)]*)\\)\\s*(?:->\\s*([^{]+?))?\\s*\\{" (file->string p) #:match-select cdr))]
               #:unless (hash-ref seen (car m) #f))
     (hash-set! seen (car m) #t)
     (format "~a ~a(~a);" (rust->c (or (caddr m) "()")) (car m)
             (string-join (for/list ([a (in-list (string-split (cadr m) ","))] #:when (regexp-match? #rx":" a)) (rust->c (string-trim (cadr (regexp-match #rx":(.*)$" a))))) ", ")))
   "\n"))
(define (rust->c t)
  (match (string-trim t)
    [(regexp #px"^\\*(?:const|mut)\\s+(.*)$" (list _ to)) (string-append (rust->c to) " *")]
    [(regexp #px"::(\\w+)$" (list _ name)) (rust->c name)]
    [name (hash-ref (hash "()" "void" "c_int" "int" "c_char" "char" "c_void" "void" "u8" "uint8_t" "u32" "uint32_t" "i32" "int32_t" "u64" "uint64_t" "i64" "int64_t" "f32" "float"
                          "f64" "double" "usize" "size_t" "isize" "ptrdiff_t" "bool" "bool" "RallyAk" "struct RallyAk")
                    name (lambda () (error 'foreign-check "a Rust type that this does not know: ~a" name)))]))

;; ---- writing ---------------------------------------------------------------------------------------

(define (emit system folder)
  (make-directory* folder)
  (define-values (entries left)
    (for/fold ([entries '()] [left '()]) ([p (in-list (source-files))])
      (define-values (e l) (entries-of p system))
      (values (append entries e) (append left l))))
  (define out-file (build-path folder (format "~a.~a" system (if (eq? system 'macos) "mm" "cpp"))))
  (copy-file (build-path here "check.hpp") (build-path folder "check.hpp") #t)
  (with-output-to-file out-file #:exists 'truncate
    (lambda ()
      (printf "// Written by rally-tools/foreign-check.rkt. A line that does not compile is one of Rally's sources that says something else than the header.\n")
      (display (file->string (build-path here (format "~a.hpp" system))))
      (when (eq? system 'rally) (printf "extern \"C\" {\nstruct RallyAk;\n~a\n}\n" (rust-declarations)))
      (printf "namespace rally {\n")
      ;; structures first, those of a module before its functions
      (define-values (first rest) (partition (lambda (e) (eq? (entry-kind e) 'record)) entries))
      (let loop ([left first])
        (define-values (now later) (partition (lambda (e) (not (for/or ([other (in-list left)]) (and (not (eq? other e)) (uses? e other))))) left))
        (for ([e (in-list now)]) (put e))
        (cond [(null? later) (void)]
              [(null? now) (error 'foreign-check "structures that hold each other: ~a" (map entry-name later))]
              [else (loop later)]))
      (printf "}\nusing namespace rally;\n")
      (for ([e (in-list rest)]) (put e))))
  (values entries left out-file))
;; Whether one structure holds another
(define (uses? e other) (regexp-match? (regexp (string-append "[{;] " (cadr (regexp-match #rx"struct (of_[A-Za-z0-9_]+) " (entry-text other))) " ")) (entry-text e)))
(define (put e)
  (printf "#line ~a \"~a\"\n~a\n" (place-line (entry-place e)) (place-file (entry-place e)) (entry-text e)))

(define (report system entries left)
  (define kinds '((function "functions") (method "methods of COM") (type "types of callbacks") (message "messages and methods of Cocoa") (record "structures") (fact "sizes and places") (number "numbers under the header's name")))
  (printf "~a:\n" system)
  (for ([k (in-list kinds)])
    (define of-kind (filter (lambda (e) (eq? (entry-kind e) (car k))) entries))
    (define whole (filter (lambda (e) (null? (entry-unknown e))) of-kind))
    (when (pair? of-kind) (printf "  ~a of ~a ~a\n" (length whole) (length of-kind) (cadr k))))
  (define partly (filter (lambda (e) (pair? (entry-unknown e))) entries))
  (when (pair? partly)
    (printf "Not told whole:\n")
    (for ([e (in-list partly)]) (printf "  ~a:~a ~a: ~s\n" (place-file (entry-place e)) (place-line (entry-place e)) (entry-name e) (entry-unknown e))))
  (when (pair? left)
    (printf "Types of functions that no header is asked about:\n")
    (for ([l (in-list left)]) (printf "  ~a:~a ~a ~s\n" (car l) (cadr l) (caddr l) (cadddr l)))))

(module+ main
  (define-values (system folder)
    (command-line #:program "foreign-check" #:once-each ["--emit" "write the file for a system: linux, windows, macos or rally" (void)]
                  #:args (system folder) (values (string->symbol system) folder)))
  (unless (memq system systems) (raise-user-error 'foreign-check "one of ~a" systems))
  (define-values (entries left file) (emit system folder))
  (report system entries left)
  (printf "Written: ~a\n" file))
