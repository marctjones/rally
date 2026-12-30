#lang racket/base
;; The layers of Rally (docs/DESIGN.md section 3): each is a folder of rally/private/, and a module requires its own layer and lower
;; ones only. The collections beside it have a rule each, and nothing requires racket/gui. That nothing here requires rackmac/ is
;; Rackmac's layer lint's rule (tools/layers.rkt there). Reads the sources, so it runs on every platform.
(require rackunit racket/file racket/list racket/path racket/runtime-path racket/string)
(define-runtime-path root-dir "..")
(define root (simple-form-path root-dir))

;; Whether a listing goes into the folder d: not into what is compiled, nor into one whose name starts with a dot, such as git's
;; own and .claude, which can hold other checkouts of Rally (rally #408).
(define (own-folder? d) (not (regexp-match? #rx"^(compiled$|[.])" (path->string (file-name-from-path d)))))

(define (code-of p) (regexp-replace* #px"(?m:;[^\n]*$)" (file->string p) ""))
;; A path from the repository's root, with "/" on every system
(define (rel p) (string-join (map path->string (explode-path (find-relative-path root (simple-form-path p)))) "/"))

(define modules   ; every module of the repository, but the demos', the tools' and what is in a tests/ or a scribblings/
  (for*/list ([p (in-directory root own-folder?)]
              #:when (regexp-match? #rx"[.]rkt$" (path->string p))
              [r (in-value (rel p))]
              #:unless (regexp-match? #rx"^(rally-(tests|demo|tools|platform)|native|rally/(lang|rhombus))/|(^|/)(tests|bench|scribblings)/|(^|/)info[.]rkt$" r))
    r))
(define (in folder) (filter (lambda (m) (string-prefix? m folder)) modules))
;; What a module names by a path: the modules of this repository that it requires, and those that it loads when they are wanted.
(define (required-by m)
  (define dir (path-only (build-path root m)))
  (for*/list ([s (in-list (regexp-match* #px"\"((?:[.\\w-]+/)*[\\w-]+[.]rkt)\"" (code-of (build-path root m)) #:match-select cadr))]
              [there (in-value (simplify-path (build-path dir s)))]
              #:when (file-exists? there))
    (rel there)))

;; The layers, the lowest first.
(define layers
  '(("base") ("drawing") ("tree") ("mechanisms") ("runtime") ("host") ("paint-kit") ("elements") ("controls") ("description") ("theme") ("windows") ("entry")
    ("language")))     ; made of the public modules, which it gives a second form (#597)
(define (folder-of m) (cond [(regexp-match #rx"^rally/private/([^/]+)/" m) => cadr] [else #f]))
(define (layer-of m) (index-where layers (lambda (l) (member (folder-of m) l))))

(test-case "every module of rally/private/ is in the folder of a layer"
  (define private (in "rally/private/"))
  (check-true (> (length private) 150) "the listing finds the modules")
  (check-equal? (filter (lambda (m) (not (layer-of m))) private) '()))

(test-case "a module requires only its own layer and lower ones"
  (for* ([m (in-list (in "rally/private/"))] #:when (layer-of m) [r (in-list (required-by m))])
    (cond [(layer-of r) => (lambda (l) (check-true (<= l (layer-of m)) (format "~a requires ~a" m r)))]
          [(equal? (folder-of m) "language") (check-equal? r "rally/main.rkt")]
          ;; beside the layers there are the text model and the services, under all of them
          [else (check-regexp-match #rx"^(rally-text|rally/platform)/" r (format "~a requires ~a" m r))])))

(test-case "above the lowest layer the text model and the services are reached through base/, but for where native libraries are"
  (for* ([m (in-list (in "rally/private/"))] #:unless (equal? (folder-of m) "base")
         [r (in-list (required-by m))] #:when (regexp-match? #rx"^(rally-text|rally/platform)/" r))
    (check-true (and (member r '("rally/platform/private/native-set.rkt" "rally/platform/private/built-file.rkt" "rally/platform/private/system-library.rkt" "rally/platform/private/system-objc.rkt")) #t) (format "~a requires ~a" m r))))

;; `raco make` does not see what a module loads when it is wanted, unless that is required for-label too (#506).
(test-case "what a layer loads later is compiled with it"
  (define (named rx code) (regexp-match* rx code #:match-select cadr))
  (for ([m (in-list (in "rally/private/"))])
    (define code (code-of (build-path root m)))
    (define later (append (append* (for/list ([form (in-list (regexp-match* #px"[(]lazy-require[^()]*(?:[(][^()]*[)][^()]*)*[)]" code))]) (named #rx"\"([^\"]+[.]rkt)\"" form)))
                          (named #rx"[(]define-runtime-module-path-index [^ ]+ \"([^\"]+)\"" code)))
    (for ([l (in-list later)] #:unless (equal? l "../host/native/test-backend.rkt"))     ; for tests: no program loads it
      (check-true (regexp-match? (regexp (string-append "[(]only-in \"" (regexp-quote l) "\"[)]")) code) (format "~a loads ~a" m l)))))

;; Two threads that load one module at once spoil it, unless both hold the lock that racket/lazy-require and base/late.rkt hold (#441).
(test-case "what a layer loads later is loaded with the lock held"
  (for ([m (in-list (append (in "rally/private/") (in "rally/platform/") (in "rally-text/") (in "rally-kit/")))]
        ;; the first is the lock; the others hold it around their own
        #:unless (member m '("rally/private/base/late.rkt" "rally/private/tree/live-loader.rkt" "rally/private/entry/prompt.rkt"
                          "rally/private/description/extension-start.rkt")))       ; a program of its own, whose extension stays in what is loaded
    (check-false (regexp-match? #rx"[(]dynamic-require " (code-of (build-path root m))) (format "~a loads without load-late" m))))

(define public (filter (lambda (m) (regexp-match? #rx"^rally/[^/]+$" m)) modules))
(test-case "beside the layers rally/ has the public modules only"
  (check-equal? (sort public string<?)
                (for/list ([m '("app" "describe" "description" "dev" "diagram" "dock" "documents" "door-client" "door-mcp" "door-tools" "door" "draw" "editor" "element" "extension-program" "extensions" "forms" "grid" "language" "live" "main" "objects" "owners" "pictures" "print" "prompt" "records" "scripts" "sign-in" "startup" "system" "test" "text" "transfer" "web-page" "work")]) (format "rally/~a.rkt" m)))
  (check-equal? (filter (lambda (m) (not (regexp-match? #rx"^rally/(private|platform)/" m))) (remove* public (in "rally/"))) '()))

(test-case "rally-text/ requires itself only, and no library that draws"
  (for ([m (in-list (in "rally-text/"))])
    (check-false (regexp-match? #px"\\brally/|racket/(?:draw|gui|class)|rackmac" (code-of (build-path root m))) (format "~a reaches outside" m))
    (for ([r (in-list (required-by m))]) (check-true (string-prefix? r "rally-text/") (format "~a requires ~a" m r)))))

(test-case "rally/platform/ requires itself only"   ; and no GUI: rally/platform/tests/layering-test.rkt
  (for* ([m (in-list (in "rally/platform/"))] [r (in-list (required-by m))]
         #:unless (and (equal? m "rally/platform/private/optional-package.rkt") (equal? r "info.rkt")))     ; for the version
    (check-true (string-prefix? r "rally/platform/") (format "~a requires ~a" m r))))

;; They are made of what any program can use of Rally (#362, #353).
(test-case "what is made on top of Rally requires its public modules and itself only"
  (for* ([folder '("rally-kit/" "rally-racket-draw/")] [m (in-list (in folder))] [r (in-list (required-by m))])
    (check-true (or (string-prefix? r folder) (and (member r public) (not (equal? r "rally/test.rkt")))) (format "~a requires ~a" m r))))

;; start.rkt, which goes into the application, shares with Rally how the application starts itself again (#445), and build.rkt with it where
;; the Racket for extensions is in the application (#668). What a link of a program's own may be is one rule for both (#641)
(define shared-with-start #rx"^rally/(startup|private/(base/own-program|drawing/picture-worker-program)|platform/private/system-objc)[.]rkt$")
(test-case "rally-bundle/ requires itself and the services only"
  (for* ([m (in-list (in "rally-bundle/"))] [r (in-list (required-by m))]
         #:unless (or (member r '("rally/private/base/links.rkt" "rally/platform/private/system-library.rkt"))
                      (and (equal? (format "~a" m) "rally-bundle/start.rkt") (regexp-match? shared-with-start r))
                      (and (equal? (format "~a" m) "rally-bundle/build.rkt")
                           (member r '("rally/private/base/own-program.rkt" "rally/platform/private/sqlite-ffi.rkt" "rally/platform/private/optional-package.rkt")))))
    (check-regexp-match #rx"^(rally-bundle|rally/platform)/[^/]+$" r (format "~a requires ~a" m r))))

;; Controls are functions over the primitives (elements/): none defines an element class.
(test-case "controls/ defines no element class"
  (for ([m (in-list (in "rally/private/controls/"))])
    (check-false (regexp-match? #rx"[(]define-element " (file->string (build-path root m)))
                 (format "~a uses define-element; make it a function over a primitive" m))))

;; Rally's hosts own their windows, and on Linux GTK 4 cannot even share a process with racket/gui's GTK 3. The
;; tests and tools are held to it too. The files are read as code, so a comment or a string may name racket/gui, and
;; so may the question whether a program loaded it: (module-declared? 'racket/gui/base #f), as windows/window.rkt asks. So may
;; the documentation: @racketmodname[racket/gui].
(define (names-racket/gui? form)
  (cond [(symbol? form) (and (memq form '(racket/gui racket/gui/base racket/gui/dynamic mred)) #t)]
        [(pair? form) (and (not (memq (car form) '(module-declared? racketmodname)))
                           (or (names-racket/gui? (car form)) (names-racket/gui? (cdr form))))]
        [else #f]))
(define (read-forms p)
  (parameterize ([read-accept-reader #t] [read-accept-lang #t])
    (call-with-input-file p (lambda (in) (syntax->datum (read-syntax p in))))))

(test-case "nothing in the repository requires racket/gui"
  (check-true (names-racket/gui? '(module m racket/base (#%module-begin (require racket/list racket/gui/base)))))
  (check-false (names-racket/gui? '(module m racket/base (module-declared? 'racket/gui/base #f) "racket/gui")))
  (define files (for/list ([p (in-directory root own-folder?)]
                           #:when (regexp-match? #rx"[.](rkt|scrbl)$" (path->string p))
                           ;; this file: its examples above name it
                           #:unless (equal? (path->string (file-name-from-path p)) "rally-layering-test.rkt"))
                  p))
  (check-true (> (length files) 60) "the listing finds the modules")
  (for ([p (in-list files)])
    (check-false (names-racket/gui? (read-forms p)) (format "~a requires racket/gui" (find-relative-path root p))))
  (check-false (regexp-match? #rx"gui-lib" (code-of (build-path root "info.rkt"))) "info.rkt depends on gui-lib"))

;; One shown in another way would show under RALLY_HIDDEN too.
(test-case "the Cocoa host's windows come on the screen only through app.rkt (#309)"
  (define ways #rx"orderFront|orderWindow|makeKeyAndOrderFront|addChildWindow|beginSheet|beginWithCompletionHandler|runModal|popUp[A-Z]")
  (check-true (regexp-match? ways (code-of (build-path root "rally" "private" "host" "cocoa" "app.rkt"))) "it looks for the right names")
  (for ([f (in-list (directory-list (build-path root "rally" "private" "host" "cocoa") #:build? #t))]
        #:when (regexp-match? #rx"[.]rkt$" (path->string f))
        #:unless (equal? (path->string (file-name-from-path f)) "app.rkt"))
    (check-false (regexp-match ways (code-of f)) (path->string (file-name-from-path f)))))
