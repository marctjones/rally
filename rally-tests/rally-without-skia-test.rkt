#lang racket/base
;; What needs no drawing library runs, and compiles, where there is none (rally #428). Each program is a process of its own, whose
;; RALLY_SKIA_LIB names a file that is not there.
(require rackunit racket/port racket/runtime-path racket/system compiler/find-exe)
(define-runtime-path describe "../rally/private/description/describe.rkt")
(define-runtime-path headless "../rally/private/host/headless.rkt")
(define-runtime-path backend "../rally/private/drawing/skia/backend.rkt")
(define-runtime-path base "../rally/private/elements/text.rkt")

;; -> whether it ended well, and what it wrote
(define (run-without-skia program)
  (define out (open-output-string))
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_SKIA_LIB" #"/there/is/no/such/library")
  (define ok?
    (parameterize ([current-environment-variables env] [current-output-port out] [current-error-port out] [current-input-port (open-input-string "")])
      (system* (find-exe) "-l" "racket/base" "-e" (format "~s" program))))
  (list ok? (get-output-string out)))
(define (file p) `(file ,(path->string (simplify-path p))))

(test-case "rally/private/description/describe compiles, and so does a module that requires it"
  (check-equal?
   (run-without-skia
    `(parameterize ([current-namespace (make-base-namespace)] [read-accept-compiled #f])
       (define (compile-again path)
         (parameterize ([read-accept-reader #t] [current-load-relative-directory (let-values ([(dir _n _d) (split-path path)]) dir)])
           (call-with-input-file path
             (lambda (in) (port-count-lines! in) (compile (namespace-syntax-introduce (read-syntax path in)))))))
       (void (compile-again (string->path ,(path->string (simplify-path describe)))))
       (void (compile '(module guest racket/base (require ,(file describe)) (provide view) (define view (column/data (button/data "Save" #:action 'save))))))
       (display "compiled")))
   '(#t "compiled")))

(test-case "and runs, without loading what draws"
  (check-equal?
   (run-without-skia
    `(begin (define button (dynamic-require ',(file describe) 'button/data))
            (void (button "Save" #:action 'save))
            (display (module-declared? ',(file backend) #f))))
   '(#t "#f")))

(test-case "what draws says why it cannot"
  (define said
    (run-without-skia
     `(let ([make (dynamic-require ',(file headless) 'make-headless)] [text (dynamic-require ',(file base) 'text)])
        (make (text "word")))))
  (check-false (car said))
  (check-regexp-match #rx"cannot draw without Skia: there is no library that can be loaded at /there/is/no/such/library" (cadr said)))
