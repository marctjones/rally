#lang racket/base
;; A module without what only compiling needs: its run-time code as it was compiled, the modules that code links to or that
;; must run before it, and the names of its values. Syntax, macros and the other phases stay behind.
(require racket/linklet racket/list racket/match (only-in '#%linklet-expander linklet-import-variables)
         compiler/private/deserialize compiler/demodularizer/module-path compiler/demodularizer/path-submod setup/collects racket/file racket/path compiler/cm)
(provide trim-files! trim-module module-requires-at-run-time zo-of read-zo syntax-at-run-time?)

(define (zo-of path)
  (define-values (d n _) (split-path path))
  (build-path d "compiled" (string-append (regexp-replace #rx"[.](rkt|ss)$" (path->string n) "_\\1") ".zo")))
(define (read-zo path) (parameterize ([read-accept-compiled #t] [current-load-relative-directory (path-only path)]) (call-with-input-file (zo-of path) read)))

;; ---- what a module says of itself
(struct info (hash self requires uses provides))
(define files (make-hash)) (define infos (make-hash))
(define (bundle-of path submods)
  (define c (hash-ref! files path (lambda () (read-zo path))))
  (let loop ([c c] [s submods])
    (cond [(null? s) (if (linklet-directory? c) (hash-ref (linklet-directory->hash c) #f) c)]
          [else (loop (hash-ref (linklet-directory->hash c) (car s)) (cdr s))])))
(define (info-of id)
  (hash-ref! infos id
    (lambda ()
      (define h (linklet-bundle->hash (bundle-of (path/submod-path id) (path/submod-submod id))))
      (define data (instantiate-linklet (hash-ref h 'data) (list deserialize-instance)))
      (define decl (instantiate-linklet (hash-ref h 'decl) (list deserialize-instance data)))
      (define (id-of mpi) (module-path-index->path/submod mpi id))
      (info h (instance-variable-value decl 'self-mpi)
            (for/list ([r (instance-variable-value decl 'requires)] #:when (car r)) (cons (car r) (map id-of (cdr r))))
            (for/list ([u (hash-ref (instance-variable-value decl 'phase-to-link-modules) 0 '())]) (cons (id-of (module-use-module u)) (module-use-phase u)))
            (let ([self (instance-variable-value decl 'self-mpi)])
              (for*/list ([(phase names) (instance-variable-value decl 'provides)] #:when (eqv? phase 0) [(name b) names]
                          #:unless (and (provided? b) (provided-syntax? b)))
                (define c (binding-content (if (provided? b) (provided-binding b) b)))
                (list name (and (provided? b) (provided-protected? b)) (id-of (car c)) (cadr c) (caddr c))))))))

;; the modules that run at phase 0 when `id` runs at `shift`, in their order
(define reached (make-hash))
(define (running id shift)
  (cond [(eqv? shift 0) (list id)]
        [(symbol? (path/submod-path id)) '()]
        [else (hash-ref! reached (cons id shift)
                (lambda () (remove-duplicates (for*/list ([r (info-requires (info-of id))] [m (cdr r)] [n (running m (+ shift (car r)))]) n))))]))
(define whole-order? (not (getenv "TRIM_LINKED_ONLY")))
(define (module-requires-at-run-time id)
  (define i (info-of id))
  (remove-duplicates
   (append (for*/list ([r (info-requires i)] #:when (or whole-order? (eqv? 0 (car r))) [m (cdr r)] [n (running m (car r))]) n)
           (map car (info-uses i))
           (map third (info-provides i)))))
(define (syntax-at-run-time? id)
  (define l (hash-ref (info-hash (info-of id)) 0 #f))
  (and l (pair? (linklet-import-variables l)) (pair? (car (linklet-import-variables l)))))

(define cache (make-hash)) (define names (make-hash))
(define by-path? (make-parameter #f))     ; -> whether a file is named by its path in this program, though it is in a library
(define (library-name path) (hash-ref! names path (lambda () (if (and (by-path?) ((by-path?) path)) path (path->module-path path #:cache cache)))))
;; `id` as the module `from` names it: by its library, or from the one file to the other
(define (name-of id from)
  (define path (path/submod-path id)) (define subs (path/submod-submod id))
  (cond [(symbol? path) `(quote ,path)]
        [(equal? path (path/submod-path from))
         (define up (length (path/submod-submod from)))
         `(submod ,(if (zero? up) "." "..") ,@(for/list ([_ (in-range 1 up)]) "..") ,@subs)]
        [else (define library (library-name path))
              (define base (if (pair? library) library (path->string (find-relative-path (path-only (path/submod-path from)) path))))
              (if (null? subs) base `(submod ,base ,@subs))]))

(define (trim-bundle id)
  (define i (info-of id)) (define h (info-hash i))
  (define needs (remove id (module-requires-at-run-time id)))
  (define place (for/hash ([n needs] [k (in-naturals 1)]) (values n k)))
  (define (at m) (if (equal? m id) 0 (hash-ref place m)))
  (define count (add1 (length needs)))
  (define data
    (compile-linklet `(linklet ((deserialize-module-path-indexes)) (.mpi-vector)
       (define-values (.mpi-vector) (deserialize-module-path-indexes
          ',(list->vector (cons (box (hash-ref h 'name)) (for/list ([n needs]) (if (symbol? (path/submod-path n)) (vector (name-of n id)) (vector (name-of n id) 0)))))
          ',(for/vector ([k count]) k))))
      'data #f #f '(serializable)))
  (define requires (if (null? needs) (vector '()) (list->vector `(#:cons #:list ,count 0 ,@(append* (for/list ([k (in-range 1 count)]) `(#:mpi ,k))) ()))))
  (define provides
    (list->vector
     (if (null? (info-provides i)) '(#:hasheqv 0)
         `(#:hasheqv 1 0 #:hasheq ,(length (info-provides i))
           ,@(append* (for/list ([p (info-provides i)])
               (match-define (list name protected? m sym phase) p)
               (define b `(#:simple-module-binding #:mpi ,(at m) ,sym ,phase #:mpi ,(at m)))
               (cons name (if protected? `(#:provided ,@b #t #f) b))))))))
  (define decl
    (compile-linklet `(linklet ((deserialize module-use) (.mpi-vector)) (self-mpi requires recur-requires flattened-requires provides phase-to-link-modules portal-stxes)
       (define-values (self-mpi) (begin (read-on-demand-source #t) (vector-ref .mpi-vector 0)))
       (define-values (requires) (deserialize .mpi-vector #f #f 0 '#() 0 '#() '#() ',requires))
       (define-values (recur-requires) ',(if (null? needs) '() (list (map (lambda (n) #t) needs))))
       (define-values (flattened-requires) #f)
       (define-values (provides) (deserialize .mpi-vector #f #f 0 '#() 0 '#() '#() ',provides))
       (define-values (phase-to-link-modules) (hasheqv 0 (list ,@(for/list ([u (info-uses i)]) `(module-use (vector-ref .mpi-vector ,(at (car u))) ,(cdr u))))))
       (define-values (portal-stxes) '#hasheq()))
      'decl #f #f '(serializable)))
  (hash->linklet-bundle
   (for/fold ([out (hasheq 'data data 'decl decl 'min-phase 0 'max-phase 0)]) ([(k v) h])
     (cond [(eqv? k 0) (hash-set out 0 v)]
           [(or (number? k) (memq k '(data decl min-phase max-phase stx stx-data hash-code))) out]
           [else (hash-set out k v)]))))

;; the whole file, with the submodules it has
(define (trim-module path)
  (define c (hash-ref! files path (lambda () (read-zo path))))
  (let loop ([c c] [subs '()])
    (cond [(linklet-bundle? c) (trim-bundle (path/submod-join path subs))]
          [else (hash->linklet-directory
                 (for/hasheq ([(k v) (linklet-directory->hash c)])
                   (values k (if k (loop v (append subs (list k))) (trim-bundle (path/submod-join path subs))))))])))

;; a trimmed copy of each file's compiled form, below `roots` as current-compiled-file-roots has them
(define (trim-files! paths roots #:by-path [path? #f])
  (define compile! (make-caching-managed-compile-zo))
  (for ([f (in-list paths)]) (compile! f))
  (for ([table (list files infos reached names)]) (hash-clear! table))
  (parameterize ([by-path? path?]) (for ([f (in-list paths)])
    (define to (reroot-path (zo-of f) roots))
    (make-directory* (path-only to))
    (call-with-output-file to (lambda (o) (write (trim-module f) o))))))
