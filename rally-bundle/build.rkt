#lang racket/base
;; What the three systems' builders share: an executable made as raco exe makes one, but with the program's modules as files beside it (#652), put in a
;; folder together with all it needs (the steps of raco distribute), and running the system's own tools.
(require compiler/distribute compiler/embed racket/contract/base racket/file racket/list racket/match racket/path racket/runtime-path racket/system syntax/modcode syntax/modresolve "description.rkt" "module-files.rkt" (only-in "../rally/platform/web-page.rkt" web-page-program) (only-in "../rally/platform/private/sqlite-ffi.rkt" own-sqlite-library)
         "../rally/platform/private/optional-package.rkt" (only-in "../rally/private/base/own-program.rkt" extension-racket extension-racket-folder say-startable!))
(provide
 (contract-out
  [assemble-program! (->* (app? string? path-string? path-string?) (#:gui? boolean? #:icon-flag (or/c #f string?) #:icon (or/c #f path?)) void?)]
  [run (->* (path-string?) #:rest (listof path-string?) void?)]
  [call-with-temporary-folder (-> (-> path? any) any)]
  [replace-folder! (-> path? void?)]))

;; The program as `file-name`, made in the folder `work` and put into `folder`. icon-flag: raco exe's, for the icon's kind
(define (assemble-program! a file-name work folder #:gui? [gui? #t] #:icon-flag [icon-flag #f] #:icon [icon #f])
  (assemble-from-files! a (build-path work file-name) folder gui? (if icon (list (cons (string->symbol (substring icon-flag 2)) icon)) '())))

;; Whether the program names Rally by its collection, as (require rally) does, or by a path, as one does that has Rally in a folder of its own.
;; A module that is named in both ways would be two modules, and start.rkt shares some with the program. So it is named as they are.
(define-runtime-path rally "../rally")
(define (rally-by-collection? program)
  (define inside-rally? (let ([root (explode-path (simplify-path (path->complete-path rally)))]) (lambda (file) (list-prefix? root (explode-path file)))))
  (define seen (make-hash))
  ;; -> 'collection, 'path, or #f when nothing here leads to Rally. collection?: how this file was named itself, which a relative path keeps
  (define (from file collection?)
    (cond
      [(hash-ref seen file #f) #f]
      [else
       (hash-set! seen file #t)
       (for/or ([import (in-list (all-imports (get-module-code file)))])
         (define-values (name _base) (module-path-index-split import))
         (match (and name (resolve-module-path-index import file))
           [(or (? path? to) (list 'submod (? path? to) _ ...))
            (define target (simplify-path to))
            (define so?
              (match name
                [(or (? string?) (list 'submod (? string?) _ ...)) collection?]
                [(or (? path?) (list 'file _) (list 'submod (or (? path?) (list 'file _)) _ ...)) #f]
                [_ #t]))
            (cond [(inside-rally? target) (if so? 'collection 'path)]
                  [(in-racket? target) #f]
                  [else (from target so?)])]
           [_ #f]))]))
  (eq? (from (simplify-path (path->complete-path program)) #f) 'collection))
(define (all-imports code)
  (append (append-map cdr (module-compiled-imports code))
          (append-map all-imports (append (module-compiled-submodules code #t) (module-compiled-submodules code #f)))))
;; Racket's own collections lead to no module of Rally's
(define racket-collections (explode-path (simplify-path (path-only (collection-path "racket")))))
(define (in-racket? file) (list-prefix? racket-collections (explode-path file)))

(define-runtime-path start-files "start-files.rkt")
;; prompts: hash of what prompt-of says to the module that it said it of
(define (check-prompts! a prompts)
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

;; The parts whose library is a package of its own (rally #737): without it here the program is made, and goes without
(define (tell-what-is-missing files)
  (define (uses? module) (for/or ([file (in-list files)]) (regexp-match? module (regexp-replace* #rx"\\\\" (path->string file) "/"))))
  (define (tell! name what)
    (eprintf "rally-bundle: ~a To have it in the program, install the package, or update it if an older one is there, and pack again:\n  ~a\n" what (optional-package-command name)))
  (when (and (uses? #rx"/rally/platform/web-page[.]rkt$") (not (web-page-program #:named? #f)))
    (tell! "rally-web-page" "the program uses rally/web-page, and what shows a page is not installed here. Its pages will open in the person's browser."))
  (when (and (uses? #rx"/rally/platform/private/sqlite-ffi[.]rkt$") (not (own-sqlite-library)))
    (tell! "rally-search" "the program uses rally/platform/search, and SQLite for it is not installed here. Searching will fail, unless the program brings a library itself.")))

;; What a module lets somebody do in the program when it is on their computer: 'development, 'scripting, 'door, 'extensions, or #f. A program carries the first
;; never, and the others only when its author says so (rally #443, #527, #668). Rally's folder may have any name.
(define (prompt-of file)
  (define path (regexp-replace* #rx"\\\\" (format "~a" file) "/"))
  (cond [(regexp-match? #rx"/rally/private/(entry/prompt|windows/door-development)[.]rkt$" path) 'development]
        [(regexp-match? #rx"/rally-kit/scripting[.]rkt$" path) 'scripting]
        [(regexp-match? #rx"/rally/private/windows/door[.]rkt$" path) 'door]
        [(regexp-match? #rx"/rally/private/windows/extension[.]rkt$" path) 'extensions]
        [else #f]))

;; What an extension may require by name (rally #503). The manual lists these (rally/scribblings/extensions.scrbl)
(define racket-for-extensions '(racket/base racket/list racket/string racket/math racket/match racket/format racket/set racket/date json))
(define rally-for-extensions '("rally/extension-program.rkt" "rally/describe.rkt"))

;; An executable with no module in it, and the program's modules as files beside it. Racket has the main collections' folder from the executable,
;; which assemble-distribution writes there, and all else is beside that one.
(define (assemble-from-files! a built folder gui? icons)
  (define (code expression) (parameterize ([current-namespace (make-base-namespace)]) (compile expression)))
  (define program (simplify-path (path->complete-path (app-program a))))
  (define by-collection? (rally-by-collection? program))
  (define (of-rally name) (if by-collection? `(lib ,name) (simplify-path (build-path rally 'up name))))
  (define starts
    (list* program (of-rally "rally-bundle/start.rkt")
           (if (app-extensions? a) (cons (of-rally "rally/private/description/extension-start.rkt") (append (map of-rally rally-for-extensions) racket-for-extensions)) '())))
  (define here (relative-home built))
  (define home (apply build-path folder (if (path-has-extension? built #".app") (list* (file-name-from-path built) "Contents" here) here)))
  (make-directory* folder)
  ;; beside the application until that is there: assemble-distribution replaces a whole bundle of macOS
  (define modules (make-temporary-directory "modules~a" #:base-dir (path->complete-path folder)))
  (define prompts (make-hash))
  (define-values (files named complete) (copy-module-files! modules starts))
  (for ([file (in-list files)])
    (define kind (prompt-of file))
    (when kind (hash-set! prompts kind file)))
  (with-handlers ([exn:fail:user? (lambda (e) (delete-directory/files modules) (raise e))]) (check-prompts! a prompts))
  (tell-what-is-missing files)
  (create-embedding-executable
   built
   #:mred? gui?
   #:modules `((#%rally-bundle: (file ,(path->string (path->complete-path start-files)))))
   #:literal-expression
   (code `((dynamic-require ''#%rally-bundle:start-files 'start-from-files) ,(app-name a) ',(first named) ',(second named) ',complete))
   #:cmdline '("-U" "--")
   #:aux (append icons `((config-dir . ,(path->string (apply build-path (if (path-has-extension? built #".app") 'up 'up) (append here '("etc"))))))))
  (assemble-distribution folder (list built))
  (make-directory* home)
  (for ([part (in-list (directory-list modules))]) (rename-file-or-directory (build-path modules part) (build-path home part)))
  (delete-directory modules)
  (define program-folder (if (path-has-extension? built #".app") (build-path folder (file-name-from-path built) "Contents") folder))     ; own-program's
  (say-startable! program-folder)
  (when (app-extensions? a) (write-extension-racket! program-folder)))
;; The Racket that extensions run in (rally #668). With no module in it, it takes its arguments as Racket does
(define (write-extension-racket! folder)
  (define racket (extension-racket folder))
  (call-with-temporary-folder
   (lambda (work)
     (define made (build-path work (file-name-from-path racket)))
     (create-embedding-executable made #:cmdline '())
     (make-directory* (extension-racket-folder folder))
     (assemble-distribution (extension-racket-folder folder) (list made)))))
;; the parts of the folder that has collects/, where assemble-distribution puts it
(define (relative-home built)
  (if (path-has-extension? built #".app") '("Resources") (list "lib" "plt" (path->string (path-replace-extension (file-name-from-path built) #"")))))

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
