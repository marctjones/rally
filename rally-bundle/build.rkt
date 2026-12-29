#lang racket/base
;; What the three systems' builders share: a program made as raco exe makes one, put in a folder together with all it needs
;; (the steps of raco distribute), and running the system's own tools.
(require compiler/distribute compiler/embed racket/contract/base racket/file racket/path racket/runtime-path racket/system "description.rkt" "extension-modules.rkt")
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
  ;; where own-program will look: inside a bundle for macOS, and in the folder itself elsewhere
  (when (app-extensions? a) (write-extension-racket! (if (path-has-extension? file-name #".app") (build-path folder file-name "Contents") (path->complete-path folder)))))

;; What raco exe does, but that start.rkt goes along and starts the program, to tell the person what fails.
(define-runtime-path start "start.rkt")
(define (make-executable! a built gui? icons)
  (define (embedded prefix file [submodule ""])
    (string->symbol (format "~a~a~a" prefix (path-replace-extension (file-name-from-path file) #"") submodule)))
  (define program (app-program a))
  (define-values (main main-submodule configure) (apply values (for/list ([s '("" "(main)" "(configure-runtime)")]) (embedded '#%mzc: program s))))
  (define prompts (make-hash))      ; the modules with a prompt that go in, by what they are
  (define (note-prompt! file)
    (define kind (prompt-of file))
    (when kind (hash-set! prompts kind file))
    #f)                             ; what it is asked for: whether to pack the module's source, which is never so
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
   #:src-filter note-prompt!
   #:aux (append icons '((config-dir . "etc"))))
  (define for-development (hash-ref prompts 'development #f))
  (when for-development
    (raise-user-error 'rally-bundle
                      "the program would carry a tool for developing, which lets others evaluate code in it or see its windows: ~a. Something in the program requires it; take that out"
                      for-development))
  (define (require-said! kind said? what)
    (define file (hash-ref prompts kind #f))
    (when (and file (not said?))
      (raise-user-error 'rally-bundle
                        "the program ~a (~a), and its description does not say so. If it should, add (~a #t) to the description; if not, something in the program requires it"
                        what file kind)))
  (require-said! 'scripting (app-scripting? a) "has a scripting prompt")
  (require-said! 'door (app-door? a) "can open a door, by which other programs read its windows and act in them")
  (require-said! 'extensions (app-extensions? a) "can start extensions, which are programs by others"))

;; What a module lets somebody do in the program when it is on their computer: 'development, 'scripting, 'door, 'extensions, or #f. A program carries the first
;; never, and the others only when its author says so (rally #443, #527, #668). Rally's folder may have any name.
(define (prompt-of file)
  (define path (regexp-replace* #rx"\\\\" (format "~a" file) "/"))
  (cond [(regexp-match? #rx"/rally/private/(entry/prompt|windows/door-development)[.]rkt$" path) 'development]
        [(regexp-match? #rx"/rally-kit/scripting[.]rkt$" path) 'scripting]
        [(regexp-match? #rx"/rally/private/windows/door[.]rkt$" path) 'door]
        [(regexp-match? #rx"/rally/private/windows/extension[.]rkt$" path) 'extensions]
        [else #f]))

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
