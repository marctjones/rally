#lang racket/base
;; The compiled modules of a program, copied as files that Racket finds again on another computer (#652). A module read from its own file costs
;; less memory than one that raco exe packs, and one that the program needs late is read late.
;;
;;   (copy-module-files! folder starts)   writes into folder
;;        collects/     what is named by a collection, for current-library-collection-paths
;;        program/0 …   what is named by a path. Files that name each other by relative paths are in one folder, each where it was beside the others
;;        libraries/    the native libraries, for lib-search-dirs of etc/config.rktd
;;      -> the modules' files here; how the program names each of the starts: a module path, or the parts of its path in program/; and those that a
;;         module names by a complete path, which only this computer has: a list of that path and the parts
;;   starts: (list module-path ...), a complete path or a collection's. Its submodules main, reader and configure-runtime go along
(require compiler/compilation-path compiler/cm racket/contract/base racket/file racket/list racket/match racket/path racket/string
         racket/private/so-search syntax/modcode syntax/modcollapse syntax/modresolve)
(define start/c (or/c (and/c path? complete-path?) module-path?))
(define in-program/c (cons/c string? (listof string?)))
(provide (contract-out [copy-module-files! (->* (path? (listof start/c)) (#:only-code? boolean?)
                                                (values (listof path?) (listof (or/c in-program/c module-path?)) (listof (cons/c string? in-program/c))))]))

;; Where a file goes: 'collects and the parts of its folder and name there, or 'program and the parts of its complete path here
(struct place (root parts) #:transparent)

(define (start-place start)
  (cond [(path? start) (place 'program (parts-of (simplify-path start)))]
        [else (collection-place start (simplify-path (resolve-module-path start)))]))
(define (parts-of path) (for/list ([p (in-list (explode-path path))]) (if (path? p) (path->string p) p)))
;; Racket's own names for a module in a collection lead to a file; the file may end in .ss for .rkt
(define (collection-place name file)
  (define-values (_folder file-name _dir?) (split-path file))
  (match (collapse-module-path name (lambda () (build-path file)))
    [(or `(lib ,named) (app symbol->string* (? string? named))) (place 'collects (append (drop-right (string-split (with-file named) "/") 1) (list (path->string file-name))))]
    [other (raise-user-error 'rally-bundle "a module's name can't be kept in the program: ~s" other)]))
(define (symbol->string* v) (and (symbol? v) (symbol->string v)))
(define (with-file named) (cond [(regexp-match? #rx"[.][^/]*$" named) named] [(regexp-match? #rx"/" named) (string-append named ".rkt")] [else (string-append named "/main.rkt")]))
;; The place that a relative path leads to from a file's place
(define (beside at relative)
  (define folder (reverse (drop-right (place-parts at) 1)))
  (place (place-root at)
         (reverse
          (for/fold ([parts folder]) ([p (in-list (explode-path relative))])
            (case p
              [(up) (if (pair? parts) (cdr parts) (raise-user-error 'rally-bundle "~a leads out of the collections from ~a" relative (place-parts at)))]
              [(same) parts]
              [else (cons (path->string p) parts)])))))
;; ... and the highest folder on the way there, which has to be in the program too
(define (highest at relative)
  (define ups (length (takef (explode-path relative) (lambda (p) (memq p '(up same))))))
  (define folder (drop-right (place-parts at) 1))
  (take folder (max 0 (- (length folder) ups))))

;; Places in program/ that belong into one folder. together: a mutable hash of a place's parts to another's, up to one that stands for them all
(define (representative together parts) (let ([up (hash-ref together parts #f)]) (if up (representative together up) parts)))
(define (join! together one other)
  (define-values (a b) (values (representative together one) (representative together other)))
  (unless (equal? a b) (hash-set! together a b)))

;; -> modules and resources, each a hash of file to place; the native libraries; the places joined, and the highest folders of each as (cons parts folder);
;; and a hash of the complete paths that modules name
(define (closure starts only-code?)
  (define seen (make-hash))            ; (cons file submodules)
  (define-values (modules resources libraries together complete) (values (make-hash) (make-hash) (make-hash) (make-hash) (make-hash)))
  (define tops '())
  ;; from a place to what it names by a relative path
  (define (beside! at relative)
    (define there (beside at relative))
    (when (eq? (place-root at) 'program)
      (join! together (place-parts at) (place-parts there))
      (set! tops (cons (cons (place-parts at) (highest at relative)) tops)))
    there)
  (define compile! (make-caching-managed-compile-zo))
  (define (put! table file at)
    (define before (hash-ref table file #f))
    (when (and before (not (equal? before at)))
      (raise-user-error 'rally-bundle "~a is named in two ways, by a collection and by a path; the program would have it twice" file))
    (hash-set! table file at))
  (define (visit! file at submodules)
    (put! modules file at)
    (define key (cons file submodules))
    (unless (hash-ref seen key #f)
      (hash-set! seen key #t)
      (compile! file)
      (define code (or (submodule (file-code file) submodules) (error 'rally-bundle "no submodule ~a in ~a" submodules file)))
      (define here (make-resolved-module-path (if (null? submodules) file (cons file submodules))))
      (define (follow! import)
        (match (resolved-module-path-name (resolved import here))
          [(? path? p) (visit! (simplify-path p) (import-place import at p beside! complete) '())]
          [(cons (? path? p) names) (visit! (simplify-path p) (import-place import at p beside! complete) names)]
          [_ (void)]))         ; a module of the runtime's own
      (for* ([phase (in-list (module-compiled-imports code))] #:when (car phase) [import (in-list (cdr phase))]) (follow! import))
      (let ()
        (for ([wanted (in-list (at-run-time file submodules))])
          (match wanted
            [(list 'module path _ ...) (follow! path)]
            [(list 'so _ ...) (define found (and (not only-code?) (so-find wanted))) (when found (hash-set! libraries (simplify-path found) #t))]
            [(list 'lib _ ...) #:when (not only-code?) (define p (simplify-path (resolve-module-path wanted))) (put! resources p (collection-place wanted p))]
            [(? path-string? p) #:when (not only-code?)
             (define-values (folder _n _d) (split-path file))
             (define there (simplify-path (path->complete-path p folder)))
             (when (or (file-exists? there) (directory-exists? there))
               (when (absolute-path? p) (raise-user-error 'rally-bundle "~a needs ~a by its complete path, which another computer doesn't have" file p))
               (put! resources there (beside! at p)))]
            [_ (void)])))))
  (for ([start (in-list starts)])
    (define file (simplify-path (if (path? start) start (resolve-module-path start))))
    (define at (start-place start))
    (visit! file at '())
    (for ([name (in-list '(main reader configure-runtime))])
      (when (submodule (file-code file) (list name)) (visit! file at (list name)))))
  (values modules resources (hash-keys libraries) together tops complete))

;; import: a module path index or a module path, in a module at that place
(define (import-place import at file beside! complete)
  (define-values (name base) (if (module-path-index? import) (module-path-index-split import) (values import #f)))
  (let from ([name (match name [`(submod ,inner ,_ ...) inner] [_ name])])
    (match name
      [(or #f "." "..") (if (module-path-index? base) (import-place base at file beside! complete) at)]
      [(? string?) (beside! (if (module-path-index? base) (import-place base at file beside! complete) at) name)]
      [(or (? path? named) `(file ,named))
       #:when (complete-path? named)
       (define there (place 'program (parts-of file)))
       (hash-set! complete (if (path? named) (path->string named) named) (place-parts there))
       there]
      [`(file ,named) (beside! (if (module-path-index? base) (import-place base at file beside! complete) at) named)]
      [_ (collection-place name file)])))

(define (copy-module-files! folder starts #:only-code? [only-code? #f])
  (define-values (modules resources libraries together tops complete) (closure starts only-code?))
  (define in-program (program-folders (append (hash-values modules) (hash-values resources)) together tops))
  (define (target at) (if (eq? (place-root at) 'program) (apply build-path folder "program" (in-program (place-parts at))) (apply build-path folder "collects" (place-parts at))))
  (for ([(file at) (in-hash modules)])
    (define compiled (get-compilation-bytecode-file file))
    (define-values (_folder name _dir?) (split-path compiled))
    (define to (build-path (path-only (target at)) "compiled" name))
    (make-parent-directory* to)
    (copy-file compiled to #t))
  (for ([(file at) (in-hash resources)])
    (define to (target at))
    (make-parent-directory* to)
    (unless (or (file-exists? to) (directory-exists? to)) (copy-directory/files file to)))
  (unless only-code?
    (make-directory* (build-path folder "libraries"))
    (for ([file (in-list libraries)]) (copy-file file (build-path folder "libraries" (file-name-from-path file)) #t))
    (make-directory* (build-path folder "etc"))
    ;; a relative folder is one beside the main collections (setup/dirs)
    (write-to-file (hash 'lib-search-dirs '("../libraries")) (build-path folder "etc" "config.rktd") #:exists 'truncate))
  (values (hash-keys modules)
          (for/list ([start (in-list starts)]) (let ([at (start-place start)]) (if (eq? (place-root at) 'program) (in-program (place-parts at)) start)))
          (for/list ([(named parts) (in-hash complete)]) (cons named (in-program parts)))))
;; -> a procedure from a place's parts, on this computer, to those in program/: the number of its folder, and its path there
(define (program-folders places together tops)
  (define roots (make-hash))
  (define (reach! parts folder) (hash-update! roots (representative together parts) (lambda (root) (take-common-prefix root folder)) folder))
  (for ([at (in-list places)] #:when (eq? (place-root at) 'program)) (reach! (place-parts at) (drop-right (place-parts at) 1)))
  (for ([top (in-list tops)]) (reach! (car top) (cdr top)))
  (define numbers (for/hash ([one (in-list (sort (hash-keys roots) string<? #:key (lambda (parts) (string-join parts "/"))))] [n (in-naturals)]) (values one (number->string n))))
  (lambda (parts)
    (define one (representative together parts))
    (cons (hash-ref numbers one) (drop parts (length (hash-ref roots one))))))

;; What a module requires late (lazy-require, define-runtime-module-path-index) or reads from a file isn't among its imports; racket/runtime-path
;; has it for who asks while a module expands, as raco exe does.
(define runtime-path-module (module-path-index-resolve (module-path-index-join 'racket/runtime-path #f)))
;; Every module is asked, for the macro that says so may be another's, such as lazy-require. They share a namespace, or each would load Racket's again.
(define asking (make-base-empty-namespace))
(define (at-run-time file submodules)
  (define asked (if (null? submodules) file `(submod ,file ,@submodules)))
  (define expanded
    (parameterize ([current-namespace asking])
      (expand (list #'module 'asks 'racket/kernel `(#%require (only ,asked) racket/runtime-path) `(runtime-paths ,asked)))))
  (match (syntax->datum expanded)
    [(list _ _ _ (list _ _ ... (list 'quote found))) found]
    [other (error 'rally-bundle "what ~a needs at run time can't be read: ~e" asked other)]))

;; -> what a module at `here` means by an import, or by a module path. (resolve-module-path-index of syntax/modresolve takes ".." in a submodule for ".")
(define (resolved import here)
  (define-values (name base) (if (module-path-index? import) (module-path-index-split import) (values import #f)))
  (cond [(not name) here]
        [else ((current-module-name-resolver) name (if (module-path-index? base) (resolved base here) here) #f #f)]))
(define (file-code file) (get-module-code file #:notify void))
;; -> the compiled submodule that the names lead to, or #f
(define (submodule code names)
  (for/fold ([code code]) ([name (in-list names)])
    (and code
         (for*/first ([before? (in-list '(#t #f))] [sub (in-list (module-compiled-submodules code before?))]
                      #:when (eq? name (last (module-compiled-name sub))))
           sub))))
