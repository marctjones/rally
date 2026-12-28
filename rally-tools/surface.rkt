#lang racket/base
;; Rally's public surface (rally #29): which names a program may rely on, and the module that gives each.
;;
;; rally-tools/surface.rktd is the table: every public name, under the module of Rally's own that exports it, with the public modules
;; it goes to and whether it is settled; and the renames. What a module exports and the table does not list is internal. This tool reads
;; what the modules export today and applies the table, so it can run on whatever the tree is at that moment, again and again:
;;
;;   racket rally-tools/surface.rkt check            what rally-tests/rally-surface-test.rkt checks; prints what is wrong
;;   racket rally-tools/surface.rkt list             every public name: public module, name, status, where it is defined
;;   racket rally-tools/surface.rkt counts           names per public module
;;   racket rally-tools/surface.rkt unlisted         what Rally's own modules export and the table does not list, which is internal
;;   racket rally-tools/surface.rkt facades          writes the public modules (main.rkt, editor.rkt ...) as re-exports
;;   racket rally-tools/surface.rkt rewrite FILE ... rewrites a program's requires of Rally's own modules by path to the public
;;                                                   modules, and the renamed names it uses. A path of before 0.14 is followed to
;;                                                   where the module is now (docs/moved-modules.rktd)
;;
;; A name is one binding: two modules that export the same binding (a re-export) export one name, and a contract
;; put on a re-export makes another.
(require racket/contract/base racket/list racket/match racket/path racket/string racket/file racket/set racket/port)
(provide
 (contract-out
  [rally-root path?]
  [read-table (-> table?)]
  [table? (-> any/c boolean?)]
  [table-with-rename (-> table? string? symbol? symbol? table?)]
  [module-exports (-> string? (listof export?))]
  [struct export ([module string?] [name symbol?] [origin (cons/c string? symbol?)] [syntax? boolean?])]
  [struct public ([facade symbol?] [name symbol?] [status symbol?] [export export?])]
  [surface (-> table? (values (listof public?) (listof string?)))]
  [facade-file (-> table? symbol? string?)]
  [facade-names (-> table? (listof symbol?))]
  [gone-names (-> table? symbol? (listof symbol?))]
  [facade-source (-> table? (listof public?) symbol? string?)]
  [write-facades! (-> table? void?)]
  [rewrite-program! (-> table? (listof public?) path-string? (listof string?))]))

(define rally-root (simplify-path (build-path (path-only (variable-reference->module-source (#%variable-reference))) 'up)))
;; "/" between the parts on every system, as the table has them
(define (slashed p) (string-replace (path->string p) "\\" "/"))
;; Whether a listing goes into the folder d: not into what is compiled, nor into one whose name starts with a dot, such as git's
;; own and .claude, which can hold other checkouts of Rally (rally #408).
(define (own-folder? d) (not (regexp-match? #rx"^(compiled$|[.])" (path->string (file-name-from-path d)))))
(define (rel p) (slashed (find-relative-path rally-root (simplify-path p))))

;; ---- what the modules export today ----------------------------------------------------------------------------

;; Every module of Rally's own: what a public module may take its names from.
(define (own-modules)
  (sort (for*/list ([folder (in-list '("rally" "rally-text"))]
                    [p (in-directory (build-path rally-root folder) own-folder?)]
                    #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                    #:unless (regexp-match? #rx"^rally/(scribblings|platform)/|/(tests|bench)/|/info[.]rkt$" (rel p))
                    #:unless (generated? p))
          (rel p))
        string<?))

;; A public module this tool wrote says so on its second line.
(define marker ";; Written by rally-tools/surface.rkt from rally-tools/surface.rktd")
(define (generated? p) (call-with-input-file p (lambda (in) (read-line in 'any) (equal? (read-line in 'any) marker))))

(struct export (module name origin syntax?) #:transparent)

;; The module is declared, never run: a host's module would otherwise load its libraries.
(define (module-exports module)
  (define path `(file ,(path->string (build-path rally-root module))))
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (namespace-require `(for-label ,path))
    (define-values (variables syntaxes) (module->exports path))
    (define (names l) (for*/list ([phase (in-list l)] #:when (eqv? (car phase) 0) [b (in-list (cdr phase))]) (car b)))
    (define (origin name)
      (match (identifier-binding (namespace-symbol->identifier name) #f)
        [(list* source-module source-name _)
         (define r (resolved-module-path-name (module-path-index-resolve source-module)))
         (cons (cond [(path? r) (rel r)] [(pair? r) (format "~a" (cons (if (path? (car r)) (rel (car r)) (car r)) (cdr r)))] [else (format "~a" r)])
               source-name)]
        [_ (cons module name)]))
    (append (for/list ([n (in-list (names variables))]) (export module n (origin n) #f))
            (for/list ([n (in-list (names syntaxes))]) (export module n (origin n) #t)))))

;; The names that a module gives with their contracts, in its submodule `checked`: what a program gets. The module itself gives them as they are, for
;; Rally's own modules (rally #490).
(define checked-names
  (let ([known (make-hash)])
    (lambda (module)
      (hash-ref! known module
                 (lambda ()
                   (define path (build-path rally-root module))
                   (define sub `(submod (file ,(path->string path)) checked))
                   (parameterize ([current-namespace (make-base-empty-namespace)])
                     (cond [(and (file-exists? path) (module-declared? sub #t))
                            (namespace-require `(for-label ,sub))
                            (define-values (variables syntaxes) (module->exports sub))
                            (for*/seteq ([phase (in-list (append variables syntaxes))] #:when (eqv? (car phase) 0) [b (in-list (cdr phase))]) (car b))]
                           [else (seteq)])))))))
;; Where a public module takes an export from: -> the module, and whether from its submodule `checked`. A module that passes on another's name has
;; no contract for it, so the one that defines it is asked too.
(define (export-home e)
  (define (has? m) (set-member? (checked-names m) (export-name e)))
  (define from (car (export-origin e)))
  (cond [(has? (export-module e)) (values (export-module e) #t)]
        [(has? from) (values from #t)]
        [else (values (export-module e) #f)]))

;; ---- the table -------------------------------------------------------------------------------------------------

;; names: (module ((facade ... status) name ...) ...)
(struct table (facades names renames gone base-ok) #:transparent)
(define (read-table)
  (define data (call-with-input-file (build-path rally-root "rally-tools" "surface.rktd") read))
  (define (section key) (cdr (or (assq key data) (list key))))
  (table (section 'facades) (section 'names)
         (for/hash ([r (in-list (section 'renames))]) (values (cons (car r) (cadr r)) (caddr r)))
         (section 'gone) (section 'shadows-racket-base)))

;; The table with one more rename: for the test that a clash is seen.
(define (table-with-rename t module name new) (struct-copy table t [renames (hash-set (table-renames t) (cons module name) new)]))
(define (facade-names t) (map car (table-facades t)))
(define (facade-file t facade) (cadr (assq facade (table-facades t))))
(define (gone-in t facade) (sort (for/list ([g (in-list (table-gone t))] #:when (eq? (car g) facade)) (cdr g)) symbol<? #:key car))
(define (gone-names t facade) (map car (gone-in t facade)))
(define statuses '(settled may-change))
(define (listed t module) (append* (map cdr (cdr (or (assoc module (table-names t)) (list module))))))

(struct public (facade name status export) #:transparent)

;; -> the public names, and what is wrong with the table for today's tree (strings; none when all is well).
(define (surface t)
  (define problems '())
  (define (problem! fmt . args) (set! problems (cons (apply format fmt args) problems)))
  (define facades (facade-names t))
  (define used-renames (mutable-set))
  (define (rule-ok? r)
    (match r
      [(list (? (lambda (f) (memq f facades))) ..1 (? (lambda (s) (memq s statuses)))) #t]
      [_ #f]))
  (let ([twice (check-duplicates (map car (table-names t)))]) (when twice (problem! "the table has ~a twice" twice)))
  (define publics
    (for*/list ([entry (in-list (table-names t))]
                [m (in-value (car entry))]
                #:when (or (file-exists? (build-path rally-root m)) (begin (problem! "the table names ~a, which is no module" m) #f))
                [exports (in-value (for/hasheq ([e (in-list (module-exports m))]) (values (export-name e) e)))]
                [group (in-list (cdr entry))]
                #:when (or (rule-ok? (car group)) (begin (problem! "~a: ~s is not (facade ... settled|may-change)" m (car group)) #f))
                [name (in-list (cdr group))]
                [e (in-value (hash-ref exports name #f))]
                #:when (or e (begin (problem! "the table lists ~a of ~a, which does not export it" name m) #f))
                [facade (in-list (drop-right (car group) 1))])
      (define key (cons m name))
      (define new (hash-ref (table-renames t) key #f))
      (when new (set-add! used-renames key))
      (public facade (or new name) (last (car group)) e)))
  (for ([k (in-hash-keys (table-renames t))] #:unless (set-member? used-renames k))
    (problem! "the table renames ~a of ~a, which is no public name" (cdr k) (car k)))
  (for ([g (in-list (table-gone t))])
    (match g
      [(list (? (lambda (f) (memq f facades))) (? symbol? name) (? string?))
       (when (for/or ([p (in-list publics)]) (eq? (public-name p) name)) (problem! "~a is gone by the table, and yet a public name" name))]
      [_ (problem! "the table's gone name ~s is not (facade name what-to-write-instead)" g)]))
  ;; one name, one meaning, over all the public modules: a program requires several of them
  (define by-name (make-hasheq))
  (for ([p (in-list publics)]) (hash-update! by-name (public-name p) (lambda (l) (cons p l)) '()))
  (for ([(name ps) (in-hash by-name)])
    (define origins (remove-duplicates (map (lambda (p) (export-origin (public-export p))) ps)))
    (unless (null? (cdr origins))
      (problem! "~a means ~a things: ~a" name (length origins)
                (string-join (for/list ([p (in-list (remove-duplicates ps #:key (lambda (p) (export-origin (public-export p)))))])
                               (format "~a from ~a (in ~a)" (export-name (public-export p)) (export-module (public-export p)) (public-facade p)))
                             "; ")))
    (define status (remove-duplicates (map public-status ps)))
    (unless (null? (cdr status)) (problem! "~a is settled in one public module and may change in another" name)))
  ;; a name that racket/base has, with another meaning, must be allowed by name in the table
  (define base (parameterize ([current-namespace (make-base-empty-namespace)])
                 (namespace-require '(for-label racket/base))
                 (define-values (v s) (module->exports 'racket/base))
                 (for*/seteq ([l (in-list (list v s))] [phase (in-list l)] #:when (eqv? (car phase) 0) [b (in-list (cdr phase))]) (car b))))
  (for ([name (in-hash-keys by-name)] #:when (set-member? base name) #:unless (memq name (table-base-ok t)))
    (problem! "~a is also a name of racket/base: rename it, or list it under shadows-racket-base with the reason" name))
  (values (sort (remove-duplicates publics #:key (lambda (p) (cons (public-facade p) (public-name p))))
                (lambda (a b) (string<? (format "~a ~a" (public-facade a) (public-name a)) (format "~a ~a" (public-facade b) (public-name b)))))
          (sort (remove-duplicates problems) string<?)))

;; ---- the public modules, written ---------------------------------------------------------------------------------

(define (as-require-string from-dir to) (slashed (find-relative-path (simplify-path from-dir) (simplify-path to))))

(define (facade-source t publics facade)
  (define mine (remove-duplicates (filter (lambda (p) (eq? (public-facade p) facade)) publics) #:key public-name))
  (define (home p) (call-with-values (lambda () (export-home (public-export p))) cons))
  (define by-home (sort (group-by home mine) string<? #:key (lambda (ps) (format "~a" (home (car ps))))))
  (define file (facade-file t facade))
  (define dir (path-only (build-path rally-root file)))
  (define out (open-output-string))
  (parameterize ([current-output-port out])
    (printf "#lang racket/base\n~a\n" marker)
    (printf ";; ~a: for ~a.\n;; Change the table and run `racket rally-tools/surface.rkt facades`; do not edit this file.\n" facade (caddr (assq facade (table-facades t))))
    (printf "(require")
    ;; before all others, since its body is to run first: private/base/memory.rkt says why
    (when (eq? facade 'rally) (printf "\n (only-in ~s)" (as-require-string dir (build-path rally-root "rally" "private" "base" "memory.rkt"))))
    (for ([ps (in-list by-home)])
      (define from (home (car ps)))
      (define path (as-require-string dir (build-path rally-root (car from))))
      (printf "\n (only-in ~s" (if (cdr from) `(submod ,path checked) path))
      (for ([p (in-list (sort ps symbol<? #:key public-name))])
        (define old (export-name (public-export p)))
        (if (eq? old (public-name p)) (printf " ~a" old) (printf " [~a ~a]" old (public-name p))))
      (printf ")"))
    (define gone (gone-in t facade))
    (unless (null? gone) (printf "\n ~s" (as-require-string dir (build-path rally-root "rally" "private" "base" "gone.rkt"))))
    (printf ")\n(provide")
    (for ([p (in-list (sort mine symbol<? #:key public-name))]) (printf "\n ~a" (public-name p)))
    (printf ")\n")
    (unless (null? gone)
      (printf ";; no longer here: using one is an error that says what to write instead\n(provide-gone")
      (for ([g (in-list gone)]) (printf "\n [~a ~s]" (car g) (cadr g)))
      (printf ")\n")))
  (get-output-string out))

(define (write-facades! t)
  (define-values (publics problems) (surface t))
  (unless (null? problems) (error 'surface "the table does not fit the tree:\n  ~a" (string-join problems "\n  ")))
  (for ([f (in-list (facade-names t))])
    (display-to-file (facade-source t publics f) (build-path rally-root (facade-file t f)) #:exists 'truncate)))

;; ---- a program's requires ---------------------------------------------------------------------------------------

;; A program's text with the paths and names of modules of before 0.14 put to where the modules are now (#455).
(define (follow-moves text dir)
  (define moved   ; the old path from the repository's root -> the new
    (for/hash ([m (in-list (call-with-input-file (build-path rally-root "docs" "moved-modules.rktd") read))]) (values (car m) (cadr m))))
  (define (module-name file) (substring file 0 (- (string-length file) (string-length ".rkt"))))
  (define names   ; the same for (require rally/signal)
    (for/hash ([(old new) (in-hash moved)]
               #:unless (string-prefix? old "rally-platform/"))
      (values (string-append "rally/" (module-name old)) (module-name new))))
  (define by-path
    (regexp-replace* #rx"\"([^\" \n]*[.]rkt)\"" text
                     (lambda (all inner)
                       (define there (and (relative-path? inner) (simplify-path (build-path dir inner))))
                       (define to (and there (string-prefix? (path->string there) (path->string rally-root)) (hash-ref moved (rel there) #f)))
                       (if to (format "~s" (as-require-string dir (build-path rally-root to))) all))))
  (regexp-replace* #px"(?<![\\w/.-])rally/[a-z0-9/-]+(?![\\w/.-])" by-path (lambda (name) (hash-ref names name name))))

;; Rewrites the file's requires of Rally's modules to the public modules that hold the names it uses, and the
;; names the public modules give another name. Textual in what it writes, by export lists in what it decides; the
;; compiler is the check. -> notes for a person (what it left alone)
(define (rewrite-program! t publics file)
  (define path (simplify-path (path->complete-path file)))
  (define dir (path-only path))
  (define text (follow-moves (file->string path) dir))
  (define notes '())
  (define (note! fmt . args) (set! notes (cons (apply format fmt args) notes)))
  (define forms
    (call-with-input-string text
      (lambda (in)
        (port-count-lines! in)
        (parameterize ([read-accept-reader #t] [read-accept-lang #t]) (read-syntax path in)))))
  ;; every symbol the program writes
  (define tokens (mutable-seteq))
  (let walk ([v (syntax->datum forms)])
    (cond [(symbol? v) (set-add! tokens v)] [(pair? v) (walk (car v)) (walk (cdr v))] [(vector? v) (for-each walk (vector->list v))] [else (void)]))
  (define facade-paths (for/hash ([f (in-list (facade-names t))]) (values (simplify-path (build-path rally-root (facade-file t f))) f)))
  ;; a require spec's Rally module, or #f
  (define (spec-module d)
    (define p
      (cond [(string? d) (simplify-path (build-path dir d))]
            [(eq? d 'rally) (build-path rally-root "rally" "main.rkt")]
            [(and (symbol? d) (regexp-match #rx"^rally/(.*)$" (symbol->string d)))
             => (lambda (m) (simplify-path (build-path rally-root "rally" (string-append (cadr m) ".rkt"))))]
            [else #f]))
    (and p (file-exists? p) (string-prefix? (path->string p) (path->string rally-root))
         (not (regexp-match? #rx"^(rally-tests|rally-demo|rally-tools|rally/platform|rally/scribblings)/" (rel p)))
         p))
  ;; (stx module-path only except), for the specs this rewrites
  (define specs
    (let ([body (syntax->list forms)])
      (for*/list ([form (in-list (let ([mb (and body (>= (length body) 4) (syntax->list (cadddr body)))]) (or (and mb (cdr mb)) '())))]
                  [l (in-value (syntax->list form))]
                  #:when (and l (pair? l) (eq? (syntax-e (car l)) 'require))
                  [spec (in-list (cdr l))]
                  [d (in-value (syntax->datum spec))]
                  [found (in-value (match d
                                     [(or (? string?) (? symbol?)) (and (spec-module d) (list (spec-module d) #f '()))]
                                     [(list 'only-in m ids ...) (and (spec-module m) (list (spec-module m) (map (lambda (i) (if (pair? i) (car i) i)) ids) '()))]
                                     [(list 'except-in m ids ...) (and (spec-module m) (list (spec-module m) #f ids))]
                                     [_ #f]))]
                  #:when found
                  #:unless (hash-has-key? facade-paths (car found)))
        (cons spec found))))
  (define by-origin   ; a binding -> the public names for it, whichever module the program took it from
    (for/fold ([h (hash)]) ([p (in-list publics)])
      (hash-update h (export-origin (public-export p)) (lambda (l) (cons p l)) '())))
  (define needed '())      ; lists of publics: one of each list's facades must be required
  (define renames (make-hasheq))
  (define replaced '())    ; spec syntaxes to take out
  (for ([s (in-list specs)])
    (match-define (list stx module only except) s)
    (define m (rel module))
    (define used (for/list ([e (in-list (module-exports m))]
                            #:when (set-member? tokens (export-name e))
                            #:when (or (not only) (memq (export-name e) only))
                            #:unless (memq (export-name e) except))
                   e))
    (define internal (filter (lambda (e) (not (hash-has-key? by-origin (export-origin e)))) used))
    (cond
      [(pair? internal)
       (note! "kept ~a: it uses names that are not public (~a)" m (string-join (map (lambda (e) (symbol->string (export-name e))) internal) " "))]
      [else
       (set! replaced (cons stx replaced))
       (for ([e (in-list used)])
         (define ps (hash-ref by-origin (export-origin e)))
         (set! needed (cons ps needed))
         (unless (eq? (public-name (car ps)) (export-name e)) (hash-set! renames (export-name e) (public-name (car ps)))))]))
  ;; the fewest public modules that hold every name: the application's first, then whichever holds the most
  (define chosen
    (let loop ([left needed] [chosen '()])
      (define open (filter (lambda (ps) (not (ormap (lambda (p) (memq (public-facade p) chosen)) ps))) left))
      (cond [(null? open) (reverse chosen)]
            [else
             (define best (argmax (lambda (f) (+ (count (lambda (ps) (ormap (lambda (p) (eq? (public-facade p) f)) ps)) open)
                                                 (if (eq? f (car (facade-names t))) 0.5 0)))
                                  (facade-names t)))
             (loop open (cons best chosen))])))
  (cond
    [(null? replaced)
     (display-to-file text path #:exists 'truncate)   ; what moved is followed all the same
     (reverse notes)]
    [else
     ;; take the old specs out, last first, and put the public modules where the first one was
     (define spans (sort (for/list ([stx (in-list replaced)]) (cons (sub1 (syntax-position stx)) (+ (sub1 (syntax-position stx)) (syntax-span stx)))) > #:key car))
     (define first-at (apply min (map car spans)))
     ;; A public module gives more names than the modules it stands for did. Where one of them is also a name of
     ;; another module the program requires (its own helper, say), only the names the program uses are taken.
     (define replaced-modules (for/list ([s (in-list specs)] #:when (memq (car s) replaced)) (cadr s)))
     (define others
       (for*/seteq ([form (in-list (let* ([body (syntax->list forms)] [mb (and body (>= (length body) 4) (syntax->list (cadddr body)))]) (or (and mb (cdr mb)) '())))]
                    [l (in-value (syntax->list form))]
                    #:when (and l (pair? l) (eq? (syntax-e (car l)) 'require))
                    [spec (in-list (cdr l))]
                    [d (in-value (syntax->datum spec))]
                    #:when (string? d)
                    [there (in-value (simplify-path (build-path dir d)))]
                    #:when (and (file-exists? there) (not (member there replaced-modules)) (not (hash-has-key? facade-paths there))
                                (string-prefix? (path->string there) (path->string rally-root)))
                    [e (in-list (module-exports (rel there)))])
         (export-name e)))
     (define (facade-spec f)
       (define path (format "~s" (as-require-string dir (build-path rally-root (facade-file t f)))))
       (define all (for/list ([p (in-list publics)] #:when (eq? (public-facade p) f)) (public-name p)))
       (cond [(ormap (lambda (n) (set-member? others n)) all)
              (define used
                (sort (remove-duplicates
                       (for*/list ([ps (in-list needed)] [p (in-list ps)] #:when (eq? (public-facade p) f)) (public-name p)))
                      symbol<?))
              (note! "~a: only the names used, since another module this requires has one of its names" f)
              (format "(only-in ~a ~a)" path (string-join (map symbol->string used) " "))]
             [else path]))
     ;; a public module the program already requires whole is not written again
     (define already
       (for*/list ([form (in-list (let* ([body (syntax->list forms)] [mb (and body (>= (length body) 4) (syntax->list (cadddr body)))]) (or (and mb (cdr mb)) '())))]
                   [l (in-value (syntax->list form))]
                   #:when (and l (pair? l) (eq? (syntax-e (car l)) 'require))
                   [spec (in-list (cdr l))]
                   [d (in-value (syntax->datum spec))]
                   #:when (and (string? d) (hash-has-key? facade-paths (simplify-path (build-path dir d)))))
         (hash-ref facade-paths (simplify-path (build-path dir d)))))
     (define new-specs (string-join (map facade-spec (filter (lambda (f) (not (memq f already))) chosen)) " "))
     (define without
       (for/fold ([text text]) ([span (in-list spans)])
         (define start (car span)) (define end (cdr span))
         (if (= start first-at)
             (string-append (substring text 0 start) new-specs (substring text end))
             ;; with the blank space before it, so that no empty line is left
             (let ([start* (let back ([i start]) (if (and (positive? i) (char-whitespace? (string-ref text (sub1 i)))) (back (sub1 i)) i))])
               (string-append (substring text 0 start*) (substring text end))))))
     (define renamed
       (for/fold ([text without]) ([(old new) (in-hash renames)])
         (regexp-replace* (regexp (string-append "(?<![^][(){}\"',`; \t\n])" (regexp-quote (symbol->string old)) "(?![^][(){}\"',`; \t\n])"))
                          text (symbol->string new))))
     (display-to-file renamed path #:exists 'truncate)
     (for ([(old new) (in-hash renames)]) (note! "~a is now ~a" old new))
     (cons (format "requires ~a" (string-join (map symbol->string chosen) ", ")) (reverse notes))]))

;; ---- commands --------------------------------------------------------------------------------------------------

(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (define t (read-table))
  (match args
    [(list "unlisted")
     (for* ([m (in-list (own-modules))]
            [names (in-value (remove* (listed t m) (map export-name (module-exports m))))]
            #:unless (null? names))
       (printf "~a\t~a\n" m (string-join (sort (map symbol->string names) string<?) " ")))]
    [(list "check")
     (define-values (publics problems) (surface t))
     (for-each displayln problems)
     (printf "~a public names, ~a problems\n" (length publics) (length problems))
     (unless (null? problems) (exit 1))]
    [(list "list")
     (define-values (publics problems) (surface t))
     (for ([p (in-list publics)])
       (define e (public-export p))
       (printf "~a\t~a\t~a\t~a~a\n" (public-facade p) (public-name p) (public-status p) (export-module e)
               (if (eq? (public-name p) (export-name e)) "" (format "\twas ~a" (export-name e)))))]
    [(list "counts")
     (define-values (publics problems) (surface t))
     (for ([f (in-list (facade-names t))])
       (define mine (filter (lambda (p) (eq? (public-facade p) f)) publics))
       (printf "~a\t~a names, ~a may still change\n" f (length mine) (count (lambda (p) (eq? (public-status p) 'may-change)) mine)))]
    [(list "facades")
     (write-facades! t)
     (for ([f (in-list (facade-names t))]) (printf "wrote ~a (~a)\n" (facade-file t f) f))]
    [(list* "rewrite" files)
     (define-values (publics problems) (surface t))
     (for ([f (in-list files)])
       (printf "~a\n" f)
       (for ([n (in-list (rewrite-program! t publics f))]) (printf "  ~a\n" n)))]
    [_ (eprintf "usage: racket rally-tools/surface.rkt check | list | counts | unlisted | facades | rewrite FILE ...\n") (exit 2)]))
