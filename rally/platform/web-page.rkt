#lang racket/base
;; The program that shows a web page in a window of its own (native/rally-webpage; rally #673): where it is, and starting it. What it is told and what it
;; says are lines, which native/rally-webpage/src/main.rs lists; rally/private/windows/web-page.rkt speaks to it.
(require (for-syntax racket/base "private/native-set.rkt") "private/built-file.rkt" "private/native-set.rkt" racket/contract/base racket/runtime-path)
(provide
 (contract-out
  ;; the program's file, or #f where it is not installed. named?: whether RALLY_WEBPAGE counts, which a packaged program says no to: on macOS
  ;; the page's program would have what the person allowed the application.
  [web-page-program (->* () (#:named? any/c) (or/c #f path?))]
  ;; its process, what it says, what it is told, and what its libraries write about themselves
  [start-web-page-program (-> path? (values subprocess? input-port? output-port? input-port?))]))

;; As with the sandbox (private/sandbox.rkt): what cargo built here comes first, RALLY_WEBPAGE names another, and a package brings it under a
;; library's name, which is what raco pkg and raco exe have a place for.
(define-built-file built
  (string-append "../../native/rally-webpage/target/release/rally_webpage" (if (eq? (system-type 'os) 'windows) ".exe" "")))
(module+ built (provide (rename-out [built built])))   ; for rally-tests/rally-carried-files-test.rkt
(define-runtime-path installed (list 'so (string-append (if (eq? (system-type 'os) 'windows) "" "lib") "rally_webpage-" (native-set set))))

(define (web-page-program #:named? [named? #t])
  (define given (and named? (getenv "RALLY_WEBPAGE")))
  (for/first ([p (in-list (if given (list (string->path given)) (list built installed)))]
              #:when (and p (complete-path? p) (file-exists? p)))
    p))

(define (start-web-page-program program)
  (define-values (sp out in err) (subprocess #f #f #f program))
  (values sp out in err))
