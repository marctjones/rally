#lang racket/base
;; The system's libraries are loaded from where the system keeps them (rally/platform/private/system-library.rkt).
(require rackunit racket/file racket/list racket/path racket/port racket/string racket/runtime-path compiler/find-exe
         "temp.rkt" "start-folder.rkt" (only-in "../rally/private/drawing/skia/library.rkt" library-file))
(define-runtime-path root "..")
(define os (system-type 'os))
(define (resolve p) (normalize-path p))
(define suffix (bytes->string/utf-8 (system-type 'so-suffix)))

;; What a Racket started in dir prints
(define (said-in dir . arguments)
  (define-values (process out in _err)
    (parameterize ([current-directory dir]) (apply subprocess #f #f 'stdout (find-exe) arguments)))
  (close-output-port in)
  (begin0 (string-trim (port->string out)) (close-input-port out) (subprocess-wait process)))

(test-case "a library's name means the system's"
  (define dir (make-temporary-directory))
  ;; any library that loads will do: Rally's own, under other names
  (define (put! name) (copy-file library-file (build-path dir name)))
  (put! (string-append "libother" suffix))
  (define (loaded? loader)
    (said-in dir "-l" "racket/base" "-l" "ffi/unsafe" "-e"
             (format "(require (file ~s))" (path->string (simplify-path (build-path root "rally" "platform" "private" "system-library.rkt"))))
             "-e" (format "(display (and (~a \"libother\" '(#f) #:fail (lambda () #f)) #t))" loader)))
  (check-equal? (loaded? "ffi-lib") "#t" "this test can tell")
  (check-equal? (loaded? "system-library") "#f")
  ;; ICU is looked for by many names, newest first
  (for ([name (in-list (case os [(windows) '("icu.dll")] [(macosx) '("libicucore.dylib")] [else '("libicuuc.so.99" "libicui18n.so.99")]))]) (put! name))
  (define (written dir)
    (said-in dir "-l" "racket/base" "-e"
             (format "(require (file ~s))" (path->string (simplify-path (build-path root "rally" "platform" "locale.rkt"))))
             "-e" "(write (format-number 1234.5))"))
  (check-regexp-match #rx"1.*234.*5" (written dir))
  (check-equal? (written dir) (written (find-system-path 'temp-dir))))

(test-case "no library is taken from the folder that a program is started in"
  (define (taken . forms)
    (taken-from-start-folder (find-exe) (list* "-l" "racket/base" (append* (for/list ([f (in-list forms)]) (list "-e" (format "~s" f)))))
                             (current-environment-variables)))
  (define (module-at . parts) `(file ,(path->string (simplify-path (apply build-path root "rally" parts)))))
  (check-pred pair? (taken '(require ffi/unsafe) '(void (ffi-lib "libother" #:fail (lambda () #f)))) "this test can tell")
  (when (eq? os 'macosx) (check-pred pair? (taken '(require ffi/unsafe/objc)) "and here too; if not, Racket has changed"))
  (define of-the-system
    (for/list ([name (in-list '("files" "locale" "spelling" "paper" "paths" "credentials" "processes"))]) (module-at "platform" (string-append name ".rkt"))))
  (check-equal? (taken `(require ,(module-at "main.rkt") ,@(for/list ([m (in-list of-the-system)] [i (in-naturals)]) `(prefix-in ,(string->symbol (format "m~a:" i)) ,m)))
                       '(void (format-number 1234.5)))
                '())
  (define host (case os [(windows) '("win32" "ffi.rkt")] [(macosx) '("cocoa" "ffi.rkt")] [else '("gtk" "ffi.rkt")]))
  (check-equal? (taken `(dynamic-require ',(apply module-at "private" "host" host) #f)) '())
  ;; a release is looked for: port 9 answers nobody
  (check-equal? (taken `(require ,(module-at "platform" "updates.rkt")) '(with-handlers ([void void]) (newer-release "1.0" "https://127.0.0.1:9/r.json"))) '()))

(test-case "nor where Racket has no libraries of its own, such as OpenSSL's"
  (define settings (make-temporary-directory))
  (define nowhere (path->string (build-path settings "none")))
  (call-with-output-file (build-path settings "config.rktd") (lambda (out) (write `#hash((lib-dir . ,nowhere) (lib-search-dirs . (,nowhere))) out)))
  (define (taken . forms)
    (taken-from-start-folder (find-exe) (list* "-G" (path->string settings) "-l" "racket/base" (append* (for/list ([f (in-list forms)]) (list "-e" (format "~s" f)))))
                             (current-environment-variables)))
  (define (module-at . parts) `(file ,(path->string (simplify-path (apply build-path root parts)))))
  ;; Linux has an OpenSSL of its own
  (unless (eq? os 'unix)
    (define looked-for
      (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
        (putenv "PLTSTDERR" "debug@ffi-lib")
        (said-in settings "-G" (path->string settings) "-l" "racket/base" "-e" "(require openssl/libcrypto)")))
    (check-pred pair? (taken '(require openssl/libcrypto)) (string-append "this test can tell; if not, Racket has changed\n" looked-for))
    (printf "with Racket's folder alone elsewhere: ~s\n" (taken '(parameterize ([current-directory (find-system-path 'sys-dir)]) (dynamic-require 'openssl/libcrypto #f)))))
  (check-equal? (taken `(require ,(module-at "rally" "platform" "updates.rkt")) '(with-handlers ([void void]) (newer-release "1.0" "https://127.0.0.1:9/r.json"))) '()))

(test-case "the process and Racket are where they were after a load at the root, also when it fails or whoever asked for it is ended"
  (define load-at-root (dynamic-require (build-path root "rally" "platform" "private" "load-at-root.rkt") 'load-at-root))
  (define process-folder (dynamic-require `(submod ,(simplify-path (build-path root "rally" "platform" "private" "root-folder.rkt")) for-tests) 'process-folder))
  (define before (cons (process-folder) (current-directory)))
  (define during #f)
  (load-at-root (lambda () (set! during (cons (process-folder) (current-directory)))))
  (check-not-equal? during before)
  (check-equal? (cons (process-folder) (current-directory)) before)
  (check-exn #rx"no such" (lambda () (load-at-root (lambda () (error "no such")))))
  (check-equal? (process-folder) (car before))
  (define-values (loading go-on) (values (make-semaphore) (make-semaphore)))
  (define custodian (make-custodian))
  (parameterize ([current-custodian custodian]) (thread (lambda () (load-at-root (lambda () (semaphore-post loading) (semaphore-wait go-on))))))
  (semaphore-wait loading)
  (custodian-shutdown-all custodian)
  (semaphore-post go-on)
  (load-at-root void)       ; waits for the one before
  (check-equal? (process-folder) (car before)))

(test-case "Racket's modules for Objective-C are loaded by one module, which sees to that"
  (for* ([folder (in-list '("rally" "rally-kit" "rally-bundle"))]
         [f (in-directory (build-path root folder) (lambda (d) (not (regexp-match? #rx"compiled$|doc$" (path->string d)))))]
         #:when (path-has-extension? f #".rkt") #:unless (equal? (path->string (file-name-from-path f)) "system-objc.rkt"))
    (check-false (regexp-match? #rx"ffi/(unsafe/)?(objc|nsstring|nsalloc)" (regexp-replace* #rx"[;\"][^\n]*" (file->string f) "")) (path->string f))))

(test-case "what ships names a library by its complete path, or asks for the system's"
  ;; these load a file of Rally's own, whose complete path they have
  (define with-a-path '("system-library.rkt" "sqlite-ffi.rkt" "library.rkt" "accesskit.rkt"))
  (define bare
    (for*/list ([folder (in-list '("rally" "rally-kit" "rally-bundle" "rally-text"))]
                [f (in-directory (build-path root folder) (lambda (d) (not (regexp-match? #rx"compiled$|doc$" (path->string d)))))]
                #:when (path-has-extension? f #".rkt")
                #:unless (member (path->string (file-name-from-path f)) with-a-path)
                [line (in-list (file->lines f))]
                #:when (regexp-match? #px"ffi-lib(?![-\\w?])" (regexp-replace #rx";.*" line ""))
                #:unless (regexp-match? #px"\\(ffi-lib (\\(format )?\"/" line))
      (cons (path->string (file-name-from-path f)) (string-trim line))))
  (check-equal? bare '()))

;; On macOS the name is looked for in vain. Linux has no such library either, so the order in which the modules run shows there too
(unless (eq? os 'windows)
  (test-case "both folders are the root while Racket's module for Objective-C loads, and what they were afterwards"
    (define here (make-temporary-directory))
    (define module-file (path->string (simplify-path (build-path root "rally" "platform" "private" "system-objc.rkt"))))
    (define said
      (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
        (putenv "PLTSTDERR" "debug@ffi-lib")
        (said-in here "-l" "racket/base" "-l" "ffi/unsafe" "-e" (format "(dynamic-require '(file ~s) #f)" module-file)
                 "-e" "(write (list 'folders (path->string (current-directory)) (path->string ((get-ffi-obj \"realpath\" #f (_fun _path (_pointer = #f) -> _path)) (string->path \".\")))))")))
    (check-false (regexp-match? (regexp-quote (path->string (build-path here "libobj"))) said) said)
    (define-values (ours process) (apply values (cdr (read (open-input-string (car (regexp-match #rx"[(]folders.*" said)))))))
    (check-equal? (map (lambda (p) (path->directory-path (resolve (string->path p)))) (list ours process)) (let ([h (path->directory-path (resolve here))]) (list h h)))))
