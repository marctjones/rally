#lang racket/base
;; The program that shows a web page in a window of its own (native/rally-webpage; rally #673): where it is, and starting it. What it is told and what it
;; says are lines, which native/rally-webpage/src/main.rs lists; rally/private/windows/web-page.rkt speaks to it.
(require (for-syntax racket/base "private/native-set.rkt") "private/native-set.rkt" racket/contract/base racket/runtime-path)
(provide
 (contract-out
  ;; the program's file, or #f where it is not installed
  [web-page-program (-> (or/c #f path?))]
  ;; its process, what it says, what it is told, and what its libraries write about themselves
  [start-web-page-program (-> path? (values subprocess? input-port? output-port? input-port?))]))

;; As with the sandbox (private/sandbox.rkt): what cargo built here comes first, RALLY_WEBPAGE names another, and a package brings it under a
;; library's name, which is what raco pkg and raco exe have a place for.
(define-runtime-path-list built #:runtime?-id running?
  (let ([file (string-append "../../native/rally-webpage/target/release/rally_webpage" (if (eq? (system-type 'os) 'windows) ".exe" ""))])
    (define (there?)
      (define here (variable-reference->module-source (#%variable-reference)))
      (and (path? here) (let-values ([(folder name dir?) (split-path here)]) (file-exists? (build-path folder file)))))
    (if (or running? (there?)) (list file) '())))
(define-runtime-path installed (list 'so (string-append (if (eq? (system-type 'os) 'windows) "" "lib") "rally_webpage-" (native-set set))))

(define (web-page-program)
  (define given (getenv "RALLY_WEBPAGE"))
  (for/first ([p (in-list (if given (list (string->path given)) (append built (list installed))))]
              #:when (and (complete-path? p) (file-exists? p)))
    p))

(define (start-web-page-program program)
  (define-values (sp out in err) (subprocess #f #f #f program))
  (values sp out in err))
