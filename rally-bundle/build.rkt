#lang racket/base
;; What the three systems' builders share: a program made with raco exe, put in a folder together with all it needs
;; (the steps of raco distribute), and running the system's own tools.
(require compiler/distribute compiler/find-exe racket/contract/base racket/file racket/system "description.rkt")
(provide
 (contract-out
  [assemble-program! (->* (app? string? path-string? path-string?) (#:gui? boolean? #:icon-flag (or/c #f string?) #:icon (or/c #f path?)) void?)]
  [run (->* (path-string?) #:rest (listof path-string?) void?)]
  [call-with-temporary-folder (-> (-> path? any) any)]
  [replace-folder! (-> path? void?)]))

;; The program as `file-name`, made in the folder `work` and put into `folder`.
(define (assemble-program! a file-name work folder #:gui? [gui? #t] #:icon-flag [icon-flag #f] #:icon [icon #f])
  (define built (build-path work file-name))
  (apply run (find-exe) "-l-" "raco" "exe"
         (append (if gui? '("--gui") '())
                 (if icon (list icon-flag icon) '())
                 (list "-o" built (app-program a))))
  (assemble-distribution folder (list built))
  (void))

(define (run program . args)
  (unless (apply system* program args)
    (error 'rally-bundle "~a failed; its own message is above" program)))

(define (call-with-temporary-folder proc)
  (define folder (make-temporary-directory "rally-bundle~a"))
  (dynamic-wind void
                (lambda () (proc folder))
                (lambda () (delete-directory/files folder #:must-exist? #f))))

;; An empty folder, whatever was there: what an earlier version left would be packed too
(define (replace-folder! folder)
  (delete-directory/files folder #:must-exist? #f)
  (make-directory* folder))
