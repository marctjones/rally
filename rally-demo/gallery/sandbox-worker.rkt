#lang racket/base
;; The program that the gallery's sandbox page starts twice, held by the system and not: it tries what a program that means harm would,
;; and writes how each went, a list of 'done, or of what the system said. Its arguments: a file it was given, one it was not, a port on this computer.
(require racket/file racket/tcp)
(define-values (given other port) (apply values (vector->list (current-command-line-arguments))))
(define-syntax-rule (try e ...) (with-handlers ([exn:fail? (lambda (x) (exn-message x))]) e ... 'done))
(define (start-another!)
  (define-values (sp out in err) (subprocess #f #f #f (if (eq? (system-type) 'windows) (find-executable-path "where.exe") "/bin/ls")))
  (close-output-port in) (close-input-port out) (close-input-port err)
  (subprocess-wait sp))
(write (list (try (file->string given))
             (try (file->string other))
             (try (display-to-file "changed" given #:exists 'truncate))
             (try (let-values ([(in out) (tcp-connect "127.0.0.1" (string->number port))]) (close-input-port in) (close-output-port out)))
             (try (start-another!))
             (if (getenv "RALLY_GALLERY_KEY") 'done "it is not there")))
