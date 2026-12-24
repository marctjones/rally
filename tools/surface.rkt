#lang racket/base
;; Rally's public surface (rally #29): which names a program may rely on, and the module that gives each.
;;
;; tools/surface.rktd is the table: every module outside private/ has a rule (the public module its names go to and
;; whether they are settled, or internal), with exceptions by name and the renames. This tool reads what the modules
;; export today and applies the table, so it can run on whatever the tree is at that moment, again and again:
;;
;;   racket tools/surface.rkt check            what tests/rally-surface-test.rkt checks; prints what is wrong
;;   racket tools/surface.rkt list             every public name: public module, name, status, where it is defined
;;   racket tools/surface.rkt counts           names per public module
;;   racket tools/surface.rkt facades          writes the public modules (main.rkt, editor.rkt ...) as re-exports
;;   racket tools/surface.rkt rewrite FILE ... rewrites a program's requires to the public modules, and the
;;                                             renamed names it uses; the facades must be written first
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
  [facades-written? (-> table? boolean?)]
  [candidate-modules (-> (listof string?))]
  [module-exports (-> string? (listof export?))]
  [struct export ([module string?] [name symbol?] [origin (cons/c string? symbol?)] [syntax? boolean?])]
  [struct public ([facade symbol?] [name symbol?] [status symbol?] [export export?])]
  [surface (-> table? (values (listof public?) (listof string?)))]
  [facade-file (-> table? symbol? string?)]
  [facade-names (-> table? (listof symbol?))]
  [gone-names (-> table? symbol? (listof symbol?))]
  [facade-source (-> table? (listof public?) symbol? string?)]
  [apply-moves! (-> table? (listof (cons/c string? string?)))]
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

;; Every module a program could require by path: not private/, tests, demos, tools or the platform package.
(define (candidate-modules)
  (sort (for/list ([p (in-directory rally-root own-folder?)]
                   #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                   #:unless (regexp-match? #rx"^(tests|demo|tools|rally-platform|rally-kit|rally-racket-draw|rally-bundle|scribblings|native|icons|fonts)/|(^|/)(private|tests|bench)/|^info[.]rkt$|/info[.]rkt$"
                                           (rel p))
                   #:unless (generated? p))
          (rel p))
        string<?))

;; A public module this tool wrote says so on its first line.
(define marker ";; Written by tools/surface.rkt from tools/surface.rktd")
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

;; ---- the table -------------------------------------------------------------------------------------------------

;; modules: (key . rule), a key that ends in / is a folder; names: (module pattern . rule), in order
(struct table (facades moves modules names renames gone base-ok) #:transparent)
(define (read-table)
  (define data (call-with-input-file (build-path rally-root "tools" "surface.rktd") read))
  (define (section key) (cdr (or (assq key data) (list key))))
  (table (section 'facades) (section 'moves) (section 'modules) (section 'names)
         (for/hash ([r (in-list (section 'renames))]) (values (cons (car r) (cadr r)) (caddr r)))
         (section 'gone) (section 'shadows-racket-base)))

;; The table with one more rename: for the test that a clash is seen.
(define (table-with-rename t module name new) (struct-copy table t [renames (hash-set (table-renames t) (cons module name) new)]))
;; Whether the public modules are this tool's (after the change), not yet the hand-written ones.
(define (facades-written? t)
  (for/and ([f (in-list (table-facades t))])
    (define p (build-path rally-root (cadr f)))
    (and (file-exists? p) (generated? p))))
(define (facade-names t) (map car (table-facades t)))
(define (facade-file t facade) (cadr (assq facade (table-facades t))))
(define (gone-in t facade) (sort (for/list ([g (in-list (table-gone t))] #:when (eq? (car g) facade)) (cdr g)) symbol<? #:key car))
(define (gone-names t facade) (map car (gone-in t facade)))
(define statuses '(settled may-change))

;; A file that gave up its path to a facade is still ruled by its old path.
(define (ruled-as t module)
  (or (for/first ([m (in-list (table-moves t))] #:when (equal? (cadr m) module)) (car m)) module))
;; The rule's entry for a module: the longest key that is the module or a folder above it.
(define (module-entry t module)
  (for/fold ([best #f]) ([e (in-list (table-modules t))])
    (define k (car e))
    (if (and (or (equal? k module) (and (regexp-match? #rx"/$" k) (string-prefix? module k)))
             (or (not best) (> (string-length k) (string-length (car best)))))
        e best)))
(define (name-entry t module name)
  (for/first ([e (in-list (table-names t))]
              #:when (or (member (car e) (list module "*"))
                         (and (regexp-match? #rx"/$" (car e)) (string-prefix? module (car e))))
              #:when (regexp-match? (regexp (cadr e)) (symbol->string name)))
    e))

(struct public (facade name status export) #:transparent)

;; -> the public names, and what is wrong with the table for today's tree (strings; none when all is well).
(define (surface t)
  (define problems '())
  (define (problem! fmt . args) (set! problems (cons (apply format fmt args) problems)))
  ;; with the files that moved under private/ to give a facade their path: their names are still placed
  (define modules
    (sort (append (candidate-modules)
                  (for/list ([m (in-list (table-moves t))] #:when (file-exists? (build-path rally-root (cadr m)))) (cadr m)))
          string<?))
  (define facades (facade-names t))
  (define used (mutable-seteq)) (define used-renames (mutable-set))
  (define (rule-ok? r)
    (or (equal? r '(internal))
        (and (pair? r) (memq (last r) statuses) (pair? (cdr r)) (andmap (lambda (f) (memq f facades)) (drop-right r 1)))))
  (define publics
    (for*/list ([m (in-list modules)]
                [as (in-value (ruled-as t m))]
                [entry (in-value (module-entry t as))]
                #:when (cond [(not entry) (problem! "~a has no rule: say which public module its names go to, or internal" m) #f]
                             [(not (rule-ok? (cdr entry))) (problem! "~a: the rule ~s is not (facade ... settled|may-change) or (internal)" m (cdr entry)) #f]
                             [else (set-add! used entry) #t])
                [e (in-list (module-exports m))]
                [exception (in-value (name-entry t as (export-name e)))]
                [what (in-value (cond [exception (set-add! used exception) (cddr exception)] [else (cdr entry)]))]
                #:when (cond [(rule-ok? what) #t]
                             [else (problem! "~a ~a: ~s is not (facade ... settled|may-change) or (internal)" m (export-name e) what) #f])
                #:unless (equal? what '(internal))
                [facade (in-list (drop-right what 1))])
      (define key (cons as (export-name e)))
      (define new (hash-ref (table-renames t) key #f))
      (when new (set-add! used-renames key))
      (public facade (or new (export-name e)) (last what) e)))
  (for ([e (in-list (table-modules t))] #:unless (set-member? used e)) (problem! "the table's rule for ~a matches no module" (car e)))
  (for ([e (in-list (table-names t))] #:unless (set-member? used e))
    (problem! "the table's exception ~a ~s matches no name" (car e) (cadr e)))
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

(define (all-sources)
  (for/list ([p (in-directory rally-root own-folder?)]
             #:when (regexp-match? #rx"[.](rkt|scrbl)$" (path->string p))
             #:unless (regexp-match? #rx"^rally-platform/" (rel p)))
    p))
(define (as-require-string from-dir to) (slashed (find-relative-path (simplify-path from-dir) (simplify-path to))))

;; Each "x/y.rkt" string in text that names a file, as resolve gives it a new target (or #f to leave it).
(define (rewrite-path-strings text old-dir new-dir target)
  (regexp-replace* #rx"\"([^\" \n]*[.]rkt)\"" text
                   (lambda (all inner)
                     (define there (simplify-path (build-path old-dir inner)))
                     (define to (and (relative-path? inner) (file-exists? there) (target there)))
                     (if to (format "~s" (as-require-string new-dir to)) all))))

;; A file whose path a facade takes moves out of the way first, and whoever required it by path follows it.
;; Done once: a file that is already a facade is left alone. -> the moves made
(define (apply-moves! t)
  (define moves
    (for/list ([m (in-list (table-moves t))]
               #:when (file-exists? (build-path rally-root (car m)))
               #:unless (generated? (build-path rally-root (car m))))
      (cons (simplify-path (build-path rally-root (car m))) (simplify-path (build-path rally-root (cadr m))))))
  (define (moved p) (cond [(assoc p moves) => cdr] [else #f]))
  (unless (null? moves)
    (for ([f (in-list (all-sources))])
      (define text (file->string f))
      (define here (simplify-path f))
      (define new-here (or (moved here) here))
      (define new-text
        (rewrite-path-strings text (path-only here) (path-only new-here)
                              (lambda (there) (cond [(moved there)] [(moved here) there] [else #f]))))
      (unless (equal? text new-text) (display-to-file new-text f #:exists 'truncate)))
    (for ([m (in-list moves)])
      (make-directory* (path-only (cdr m)))
      (rename-file-or-directory (car m) (cdr m))))
  (for/list ([m (in-list moves)]) (cons (rel (car m)) (rel (cdr m)))))

(define (facade-source t publics facade)
  (define mine (remove-duplicates (filter (lambda (p) (eq? (public-facade p) facade)) publics) #:key public-name))
  (define by-module (group-by (lambda (p) (export-module (public-export p))) mine))
  (define file (facade-file t facade))
  (define dir (path-only (build-path rally-root file)))
  (define out (open-output-string))
  (parameterize ([current-output-port out])
    (printf "#lang racket/base\n~a\n" marker)
    (printf ";; ~a: for ~a.\n;; Change the table and run `racket tools/surface.rkt facades`; do not edit this file.\n" facade (caddr (assq facade (table-facades t))))
    (printf "(require")
    ;; before all others, since its body is to run first: private/memory.rkt says why
    (when (eq? facade 'rally) (printf "\n (only-in ~s)" (as-require-string dir (build-path rally-root "private" "memory.rkt"))))
    (for ([ps (in-list (sort by-module string<? #:key (lambda (ps) (export-module (public-export (car ps))))))])
      (printf "\n (only-in ~s" (as-require-string dir (build-path rally-root (export-module (public-export (car ps))))))
      (for ([p (in-list (sort ps symbol<? #:key public-name))])
        (define old (export-name (public-export p)))
        (if (eq? old (public-name p)) (printf " ~a" old) (printf " [~a ~a]" old (public-name p))))
      (printf ")"))
    (define gone (gone-in t facade))
    (unless (null? gone) (printf "\n ~s" (as-require-string dir (build-path rally-root "private" "gone.rkt"))))
    (printf ")\n(provide")
    (for ([p (in-list (sort mine symbol<? #:key public-name))]) (printf "\n ~a" (public-name p)))
    (printf ")\n")
    (unless (null? gone)
      (printf ";; no longer here: using one is an error that says what to write instead\n(provide-gone")
      (for ([g (in-list gone)]) (printf "\n [~a ~s]" (car g) (cadr g)))
      (printf ")\n")))
  (get-output-string out))

(define (write-facades! t)
  (apply-moves! t)
  (define-values (publics problems) (surface t))
  (unless (null? problems) (error 'surface "the table does not fit the tree:\n  ~a" (string-join problems "\n  ")))
  (for ([f (in-list (facade-names t))])
    (display-to-file (facade-source t publics f) (build-path rally-root (facade-file t f)) #:exists 'truncate)))

;; ---- a program's requires ---------------------------------------------------------------------------------------

;; Rewrites the file's requires of Rally's modules to the public modules that hold the names it uses, and the
;; names the public modules give another name. Textual in what it writes, by export lists in what it decides; the
;; compiler is the check. -> notes for a person (what it left alone)
(define (rewrite-program! t publics file)
  (define path (simplify-path (path->complete-path file)))
  (define dir (path-only path))
  (define text (file->string path))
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
            [(eq? d 'rally) (build-path rally-root "main.rkt")]
            [(and (symbol? d) (regexp-match #rx"^rally/(.*)$" (symbol->string d)))
             => (lambda (m) (simplify-path (build-path rally-root (string-append (cadr m) ".rkt"))))]
            [else #f]))
    (and p (file-exists? p) (string-prefix? (path->string p) (path->string rally-root))
         (not (regexp-match? #rx"^(tests|demo|tools|rally-platform|scribblings)/" (rel p)))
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
    [(null? replaced) (reverse notes)]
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
    [(list "modules")   ; for writing the table: every module, how many names, and its rule
     (for ([m (in-list (candidate-modules))])
       (printf "~a\t~a\t~s\n" m (length (module-exports m)) (let ([e (module-entry t (ruled-as t m))]) (if e (cdr e) '?))))]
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
    [_ (eprintf "usage: racket tools/surface.rkt check | list | counts | modules | facades | rewrite FILE ...\n") (exit 2)]))
