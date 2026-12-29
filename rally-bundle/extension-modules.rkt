#lang racket/base
;; What an application carries so that it can start extensions (rally/extensions, #503, #668): a Racket for them, and a folder of collections,
;; compiled, with what an extension may require. The application's own executable can't serve: raco exe packs its modules under names of its
;; own, without those that nothing in the program needs, and each extension would hold them all once more, 110 MB in the smallest program.
;;
;;   (write-extension-racket! folder)   both, where extension-racket of base/own-program.rkt has them; folder is own-program's second
;;
;; An extension may be source or compiled, so what its modules need while they are compiled goes along too.
(require compiler/compilation-path compiler/cm compiler/distribute compiler/embed racket/contract/base racket/file racket/list racket/match racket/path racket/promise racket/runtime-path
         setup/collects setup/dirs syntax/modcode syntax/modresolve (only-in "../rally/private/base/own-program.rkt" extension-racket))
(provide (contract-out [write-extension-racket! (-> path? void?)])
         extension-libraries)

;; The manual lists these (rally/scribblings/extensions.scrbl)
(define extension-libraries
  '(racket/base racket/list racket/string racket/math racket/match racket/format racket/set racket/date json rally/extension-program rally/describe))

(define-runtime-path start "../rally/private/description/extension-start.rkt")
(define-runtime-path rally "../rally")
(define-runtime-path rally-text "../rally-text")

(define (write-extension-racket! folder)
  (define-values (racket to) (extension-racket folder))
  (define-values (_folder name _dir?) (split-path racket))
  (make-directory* (path-only to))
  (define work (make-temporary-directory "rally-extension~a"))
  (dynamic-wind
   void
   (lambda ()
     ;; with no module in it, it takes its arguments as Racket does
     (create-embedding-executable (build-path work name) #:cmdline '())
     (assemble-distribution (path-only to) (list (build-path work name))))
   (lambda () (delete-directory/files work)))
  (for ([file (in-list (needed-files))])
    (define compiled (get-compilation-bytecode-file file))
    (define-values (compiled-folder name _dir?) (split-path compiled))
    (define target (build-path to (inside file) "compiled" name))
    (make-parent-directory* target)
    (copy-file compiled target #t)))

;; The folder of a module's file among the collections
(define (inside file)
  (define-values (folder _name _dir?) (split-path file))
  (or (for/or ([root (in-list (list rally rally-text))] [name (in-list '("rally" "rally-text"))])
        (define below (below-root (explode-path (simplify-path (path->complete-path root))) (explode-path (simplify-path folder))))
        (and below (apply build-path name below)))
      (match (path->collects-relative file)
        [(list 'collects (? bytes? parts) ... _) (apply build-path (map bytes->path parts))]
        [_ (raise-user-error 'rally-bundle "an extension would need a module that is in no collection of Racket's: ~a" file)])))
;; -> the parts of `folder` after those of `root`, or #f
(define (below-root root folder) (and (list-prefix? root folder) (drop folder (length root))))

;; -> the files of the modules, from extension-libraries and the program that starts an extension. A module is a file and the submodule in it;
;; other submodules, such as tests, bring nothing.
(define (needed-files)
  (define seen (make-hash))
  (define compile! (make-caching-managed-compile-zo))     ; what is copied is the compiled file, and one that is required late may have none yet
  (define (visit! file submodules)
    (define key (cons file submodules))
    (unless (hash-ref seen key #f)
      (hash-set! seen key #t)
      (compile! file)
      (define code (or (submodule (file-code file) submodules) (error 'rally-bundle "no submodule ~a in ~a" submodules file)))
      (define here (make-resolved-module-path (if (null? submodules) file (cons file submodules))))
      (define imports (for*/list ([phase (in-list (module-compiled-imports code))] #:when (car phase) [import (in-list (cdr phase))]) (resolved import here)))
      (define late (if (member runtime-path-module imports) (map (lambda (path) (resolved path here)) (late-modules file submodules)) '()))
      (for ([found (in-list (append imports late))])
        (match (resolved-module-path-name found)
          [(? path? p) (visit! (simplify-path p) '())]
          [(cons (? path? p) names) (visit! (simplify-path p) names)]
          [_ (void)]))))       ; a module of the runtime's own
  (define (visit-with-main! file)
    (visit! file '())
    (for ([name (in-list '(main reader configure-runtime))])
      (when (has-submodule? file name) (visit! file (list name)))))
  (visit-with-main! (simplify-path (path->complete-path start)))
  (for ([library (in-list extension-libraries)])
    (visit-with-main! (simplify-path (resolve-module-path library))))
  (remove-duplicates (map car (hash-keys seen))))
;; What a module requires only when it is needed (lazy-require, define-runtime-module-path-index) isn't among its imports; racket/runtime-path
;; has it for who asks while a module expands, as raco exe does. -> module paths
(define runtime-path-module (module-path-index-resolve (module-path-index-join 'racket/runtime-path #f)))
(define asking (delay (make-base-namespace)))
(define (late-modules file submodules)
  (define asked (if (null? submodules) file `(submod ,file ,@submodules)))
  (define expanded
    (parameterize ([current-namespace (make-base-empty-namespace)])
      (expand (list #'module 'asks 'racket/kernel `(#%require (only ,asked) racket/runtime-path) `(runtime-paths ,asked)))))
  (match (syntax->datum expanded)
    [(list _ _ _ (list _ _ ... (list 'quote found))) (for/list ([p (in-list found)] #:when (and (pair? p) (eq? (car p) 'module))) (cadr p))]
    [other (error 'rally-bundle "what ~a requires late can't be read: ~e" asked other)]))

;; -> what a module at `here` means by an import, or by a module path. (resolve-module-path-index of syntax/modresolve takes ".." in a submodule for ".")
(define (resolved import here)
  (define-values (name base) (if (module-path-index? import) (module-path-index-split import) (values import #f)))
  (cond [(not name) here]
        [else ((current-module-name-resolver) name (if (module-path-index? base) (resolved base here) here) #f #f)]))
(define (has-submodule? file name) (and (submodule (file-code file) (list name)) #t))

(define (file-code file) (get-module-code file #:notify void))
;; -> the compiled submodule that the names lead to, or #f
(define (submodule code names)
  (for/fold ([code code]) ([name (in-list names)])
    (and code
         (for*/first ([before? (in-list '(#t #f))] [sub (in-list (module-compiled-submodules code before?))]
                      #:when (eq? name (last (module-compiled-name sub))))
           sub))))
