#lang racket/base
;; The system's libraries are loaded from where the system keeps them (rally/platform/private/system-library.rkt).
(require rackunit racket/file racket/list racket/path racket/port racket/string racket/runtime-path compiler/find-exe
         "temp.rkt" (only-in "../rally/private/drawing/skia/library.rkt" library-file))
(define-runtime-path root "..")
(define os (system-type 'os))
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
