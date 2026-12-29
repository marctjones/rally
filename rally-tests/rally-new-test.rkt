#lang racket/base
;; raco rally-new: what it makes compiles, passes its own test and is described well; what it refuses changes nothing
(require "temp.rkt" rackunit racket/file racket/port racket/system racket/runtime-path setup/getinfo
         "../rally-bundle/new.rkt" "../rally-bundle/description.rkt")
(define dir (make-temporary-file "rally-new-~a" 'directory))
(define racket (find-system-path 'exec-file))
(define (run . arguments)
  (define out (open-output-string))
  (define racket* (if (absolute-path? racket) racket (find-executable-path racket)))
  (define ok? (parameterize ([current-output-port out] [current-error-port out]) (apply system* racket* arguments)))
  (values ok? (get-output-string out)))

(test-case "the new program passes the test that comes with it"
  (define folder (build-path dir "my-notes"))
  (check-equal? (make-program! folder) '("my-notes.rkt" "my-notes-test.rkt" "info.rkt" "my-notes.rktd"))
  (define-values (ok? said) (run "-l-" "raco" "test" (path->string (build-path folder "my-notes-test.rkt"))))
  (check-true ok? said)
  (check-regexp-match #rx"1 test passed|tests passed" said)
  (check-false (regexp-match? #rx"NAME|TITLE|ADDRESS" (apply string-append (for/list ([f (directory-list folder #:build? #t)] #:when (file-exists? f)) (file->string f))))
               "every name is filled in"))

(test-case "the package and the application are described"
  (define info (get-info/full (build-path dir "my-notes")))
  (check-equal? (info 'collection) "my-notes")
  (check-equal? (cadr (info 'deps)) '("https://github.com/marctjones/rally.git"))
  (check-not-exn (lambda () (read-app-description (build-path dir "my-notes" "my-notes.rktd")))))

(test-case "a name that would not do, and a folder that is there, are refused and left alone"
  (for ([name '("My-Tasks" "my tasks" "2nd" "a--b" "notes-")])
    (check-exn #rx"small letters" (lambda () (make-program! (build-path dir name))))
    (check-false (directory-exists? (build-path dir name))))
  (define before (file->string (build-path dir "my-notes" "my-notes.rkt")))
  (check-exn #rx"there already" (lambda () (make-program! (build-path dir "my-notes"))))
  (check-equal? (file->string (build-path dir "my-notes" "my-notes.rkt")) before))
