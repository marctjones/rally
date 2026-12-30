#lang racket/base
;; For the person: shows each plan that waits, exactly as it would be carried out, and asks.   racket approve.rkt [FOLDER]
(require racket/cmdline racket/file json "item.rkt" "client.rkt")
(module+ main
  (define folder (command-line #:program "approve" #:args ([folder (build-path (find-system-path 'temp-dir) "signed-menus-waiting")]) folder))
  (define files (if (directory-exists? folder) (directory-list folder #:build? #t) '()))
  (when (null? files) (displayln "Nothing waits."))
  (for ([f (in-list files)])
    (define h (call-with-input-file f read-json))
    (define text (hash-ref h 'plan))
    (unless (equal? (hash-ref h 'digest) (digest-of (string->bytes/utf-8 text))) (raise-user-error "This plan was changed after it was made."))
    (printf "\nAt ~a\n\n~a\nDo this? Type yes: " (hash-ref h 'site) (show-hidden text))
    (flush-output)
    (define said (read-line))
    (delete-file f)
    (displayln (if (equal? "yes" said) (with-handlers ([exn:fail:user? exn-message]) (carry-out (site (hash-ref h 'site) "" #f) (hash-ref h 'digest) (hash-ref h 'token))) "It was not done."))))
