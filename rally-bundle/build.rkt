#lang racket/base
;; What the three systems' builders share: a program made as raco exe makes one, put in a folder together with all it needs
;; (the steps of raco distribute), and running the system's own tools.
(require compiler/distribute compiler/embed racket/contract/base racket/file racket/path racket/runtime-path racket/system "description.rkt")
(provide
 (contract-out
  [assemble-program! (->* (app? string? path-string? path-string?) (#:gui? boolean? #:icon-flag (or/c #f string?) #:icon (or/c #f path?)) void?)]
  [run (->* (path-string?) #:rest (listof path-string?) void?)]
  [call-with-temporary-folder (-> (-> path? any) any)]
  [replace-folder! (-> path? void?)]))

;; The program as `file-name`, made in the folder `work` and put into `folder`. icon-flag: raco exe's, for the icon's kind
(define (assemble-program! a file-name work folder #:gui? [gui? #t] #:icon-flag [icon-flag #f] #:icon [icon #f])
  (define built (build-path work file-name))
  (make-executable! a built gui? (if icon (list (cons (string->symbol (substring icon-flag 2)) icon)) '()))
  (assemble-distribution folder (list built))
  (void))

;; What raco exe does, but that start.rkt goes along and starts the program, to tell the person what fails.
(define-runtime-path start "start.rkt")
(define (make-executable! a built gui? icons)
  (define (embedded prefix file [submodule ""])
    (string->symbol (format "~a~a~a" prefix (path-replace-extension (file-name-from-path file) #"") submodule)))
  (define program (app-program a))
  (define-values (main main-submodule configure) (apply values (for/list ([s '("" "(main)" "(configure-runtime)")]) (embedded '#%mzc: program s))))
  (define (code expression) (parameterize ([current-namespace (make-base-namespace)]) (compile expression)))
  (create-embedding-executable
   built
   #:mred? gui?
   #:expand-namespace (make-base-namespace)
   #:modules `((#%mzc: (file ,(path->string program)) (main configure-runtime))
               (#%rally-bundle: (file ,(path->string start))))
   #:configure-via-first-module? #t
   #:early-literal-expressions
   (list (code `(when (module-declared? '',configure) (dynamic-require '',configure #f))))
   #:literal-expression
   (code `((dynamic-require '',(embedded '#%rally-bundle: start) 'start-program)
           ,(app-name a)
           (lambda ()
             (namespace-require '',main)
             (when (module-declared? '',main-submodule) (dynamic-require '',main-submodule #f)))))
   #:cmdline '("-U" "--")
   #:aux (append icons '((config-dir . "etc")))))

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
