#lang racket/base
;; What Rally loads late has a plain name (base/late.rkt). A name with a contract, or a function with keywords, is a macro: to look one up
;; Racket loads the compile-time part of every module that is loaded, which nothing uses and nothing frees.
(require rackunit racket/file racket/list racket/match racket/port racket/runtime-path racket/system compiler/find-exe)
(define-runtime-path rally "../rally")
(define-runtime-path rally-text "../rally-text")
(define-runtime-path this "rally-late-names-test.rkt")

;; So that `raco make` of this file alone, as for a quick run, compiles the host that is loaded late: compiled in memory it brings the compiler's part along.
(module compiled-too racket/base (require (for-label (only-in "../rally/private/host/native/test-backend.rkt"))))

;; Writes how many syntax objects there are once a window is open. A module, since to compile an expression loads the
;; compile-time part of what is there.
(module window racket/base
  (require ffi/unsafe/vm "../rally/main.rkt")
  (define count-objects
    (vm-eval '(lambda ()
                (enable-object-counts #t)
                (collect (collect-maximum-generation))
                (let ([l (filter (lambda (c) (and (record-type-descriptor? (car c)) (eq? (record-type-name (car c)) 'syntax))) (object-counts))])
                  (apply + (map cadr (apply append (map cdr l))))))))
  (void (open-window (text "Hello") #:width 200 #:height 100))
  (writeln (count-objects)))

;; Only a program under development asks for these, and what they do compiles code.
(define for-development '(run-prompt open-development-door))

;; What file loads late: a list of (path . name)
(define (loaded-late file)
  (define-values (dir _name _dir?) (split-path file))
  (define (at relative) (simplify-path (build-path dir relative)))
  (define forms
    (parameterize ([read-accept-reader #t] [read-accept-lang #t])
      (with-handlers ([exn:fail:read? (lambda (e) '())]) (call-with-input-file file (lambda (in) (for/list ([f (in-port read in)]) f))))))
  (define (every-list v) (if (pair? v) (cons v (append (every-list (car v)) (every-list (cdr v)))) '()))
  (define lists (every-list forms))
  (define modules (for/hasheq ([l (in-list lists)] #:when (match l [(list 'define-runtime-module-path-index (? symbol?) (? string?)) #t] [_ #f]))
                    (values (cadr l) (caddr l))))
  (append*
   (for/list ([l (in-list lists)])
     (match l
       [(list 'lazy-require (list (? string? files) (list (? symbol? names) ...)) ...)
        (for*/list ([(f ns) (in-parallel files names)] [n (in-list ns)]) (cons (at f) n))]
       [(list 'load-late (? symbol? m) (list 'quote (? symbol? name))) #:when (hash-ref modules m #f) (list (cons (at (hash-ref modules m)) name))]
       [_ '()]))))

(define (plain? path name)
  (dynamic-require path (void))
  (define-values (variables _syntaxes) (module->exports path))
  (for*/or ([phase (in-list variables)] #:when (eqv? (car phase) 0) [v (in-list (cdr phase))]) (eq? (car v) name)))

(module+ test
  (define late
    (remove-duplicates
     (for*/list ([dir (list rally rally-text)] [f (in-directory dir)] #:when (regexp-match? #rx"[.]rkt$" (path->string f))
                 #:unless (regexp-match? #rx"[/\\]compiled[/\\]" (path->string f)) [l (in-list (loaded-late f))])
       l)))
  (test-case "all that Rally loads late has a plain name"
    (check-true (> (length late) 40) (format "found only ~s" late))
    (for ([l (in-list late)] #:unless (memq (cdr l) for-development))
      (check-true (plain? (car l) (cdr l)) (format "~a of ~a is a macro" (cdr l) (car l)))))
  (test-case "a program with a window holds no compile-time part of Rally"
    (when (eq? (system-type 'vm) 'chez-scheme)
      (define out (open-output-string))
      (define said (open-output-string))
      (define ok? (parameterize ([current-output-port out] [current-error-port said] [current-input-port (open-input-string "")]
                                 [current-environment-variables (environment-variables-copy (current-environment-variables))])
                    (putenv "RALLY_HOST" "headless")
                    (system* (find-exe) "-l" "racket/base" "-e" (format "(dynamic-require '(submod (file ~s) window) #f)" (path->string this)))))
      (check-true ok? (get-output-string said))
      (define more (read (open-input-string (get-output-string out))))
      (check-true (< more 20000) (format "~a syntax objects" more)))))
