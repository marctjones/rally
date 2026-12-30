;; The one module that is packed into a program's executable: it finds the others, which are files beside it (build.rkt, #652), and starts them.
;; It is written in Racket's kernel because everything it needed would be packed with it, and be in the program twice.
(module start-files '#%kernel
  (#%require racket/private/config)
  (#%provide start-from-files)
  ;; main and start: how module-files.rkt names the program and rally-bundle/start.rkt, a module path or the parts of a path in program/.
  ;; complete: the complete paths, of the computer it was made on, by which modules name others, each with the parts
  (define-values (finding-complete)
    (lambda (resolve complete path)
      (letrec-values ([(here) (lambda (name)
                                (if (path? name)
                                    (let-values ([(found) (assoc (path->string name) complete)]) (if found (path (cdr found)) name))
                                    (if (pair? name)
                                        (if (eq? (car name) 'file)
                                            (let-values ([(found) (assoc (cadr name) complete)]) (if found (path (cdr found)) name))
                                            (if (eq? (car name) 'submod) (list* 'submod (here (cadr name)) (cddr name)) name))
                                        name)))])
        (case-lambda
          [(name namespace) (resolve name namespace)]
          [(name from stx load?) (resolve (here name) from stx load?)]))))
  (define-values (start-from-files)
    (lambda (name main start complete)
      (let-values ([(home _collects _dir?) (split-path (let-values ([(found) (find-main-collects)])
                                                         (if found found (error 'rally-bundle "the program's modules are not where they were put: ~s, from ~s"
                                                                                (find-system-path 'collects-dir) (find-system-path 'exec-file)))))])
        ;; nothing of a Racket that this computer may have
        (current-library-collection-paths (list (build-path home "collects")))
        (current-library-collection-links (list #f))
        (use-compiled-file-check 'exists)
        (use-compiled-file-paths (list (string->path "compiled")))
        (current-compiled-file-roots (list 'same))
        (let-values ([(path) (lambda (m) (if (if (pair? m) (string? (car m)) #f) (apply build-path home "program" m) m))])
          (if (pair? complete) (current-module-name-resolver (finding-complete (current-module-name-resolver) complete path)) (void))
          (let-values ([(main) (path main)])
            (let-values ([(start-program) (dynamic-require (path start) 'start-program)]   ; first: it makes loading safe on macOS
                         [(run-submodule) (lambda (which) (let-values ([(m) (list 'submod main which)]) (if (module-declared? m #t) (dynamic-require m #f) (void))))])
              (run-submodule 'configure-runtime)
              (start-program
               name
               (lambda ()
                 (namespace-require main)
                 (run-submodule 'main))))))))))
