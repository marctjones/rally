#lang racket/base
;; What an application is, as data: the .rktd file the person who publishes it writes. It holds no certificate, no
;; identity and no password.
;;
;;   ((program    "tasks.rkt")
;;    (name       "Tasks")
;;    (identifier "org.example.tasks")
;;    (version    "1.0")
;;    (summary    "Keep a list of what to do")        ; optional: one line, which Linux shows under the name
;;    (icon       "tasks.icns" "tasks.ico" "tasks.svg")   ; optional: macOS's, Windows' and Linux's, those there are
;;    (file-type  "Task list" "tasks")     ; optional, and as often as there are types
;;    (file-type  "Plain text" "text/plain" "txt")        ; with a MIME type, for a type that others have too
;;    (link       "tasks")                 ; optional, and as often as there are: tasks:today opens the program (#641)
;;    (flatpak    "--share=network")       ; optional: what more the Flatpak may do, as flatpak build-finish takes it
;;    (deb        "Depends: libsecret-1-0")    ; optional: fields of the .deb's control file; dependencies are added to Rally's
;;    (scripting  #t)                      ; needed when the program has a scripting prompt (rally-kit/scripting): build.rkt asks for it
;;    (door       #t)                      ; needed when the program can open a door (rally/door), likewise
;;    (extensions #t))                     ; needed when the program can start extensions (rally/extensions), likewise
(require racket/contract/base racket/list racket/path "../rally/platform/paths.rkt" "../rally/private/base/links.rkt")
(provide
 (contract-out
  [struct file-type ([title string?] [mime (or/c #f string?)] [extensions (non-empty-listof string?)])]
  [struct app ([program path?] [name app-name?] [identifier string?] [version string?] [icons (listof path?)]
               [file-types (listof file-type?)] [link-schemes (listof link-scheme?)] [flatpak-options (listof string?)] [deb-fields (listof (cons/c string? string?))] [summary (or/c #f string?)] [scripting? boolean?] [door? boolean?] [extensions? boolean?])]
  [app-icon (-> app? string? (or/c #f path?))]
  [read-app-description (-> path-string? app?)]
  [datum->app (-> any/c (and/c path? complete-path?) app?)]))

(struct file-type (title mime extensions) #:transparent)
(struct app (program name identifier version icons file-types link-schemes flatpak-options deb-fields summary scripting? door? extensions?) #:transparent)

;; The icon file with this extension, or #f
(define (app-icon a extension)
  (findf (lambda (file) (has-extension? file extension)) (app-icons a)))
(define (has-extension? file extension) (path-has-extension? file (string-append "." extension)))

(define (read-app-description file)
  (define path (path->complete-path file))
  (define-values (folder _name _dir?) (split-path path))
  (datum->app (call-with-input-file path read) folder))

;; Paths in the description are relative to the folder that holds it.
(define (datum->app datum folder)
  (unless (and (list? datum) (andmap (lambda (c) (and (pair? c) (symbol? (car c)) (list? c))) datum))
    (fail "expected a list of clauses, each a list that starts with its name, got ~e" datum))
  (for ([clause (in-list datum)])
    (unless (memq (car clause) '(program name identifier version summary icon file-type link flatpak deb scripting door extensions))
      (fail "unknown clause ~e" clause)))
  (define (all key) (filter (lambda (c) (eq? (car c) key)) datum))
  (define (one key ok? what)
    (define found (all key))
    (cond [(and (= (length found) 1) (= (length (car found)) 2) (ok? (cadar found))) (cadar found)]
          [else (fail "expected one (~a ~a) clause, got ~e" key what found)]))
  (define (file key given)
    (define path (path->complete-path given folder))
    (unless (file-exists? path) (fail "the ~a file does not exist: ~a" key path))
    path)
  (app (file 'program (one 'program path-string? "\"file\""))
       (one 'name app-name? "\"a file name\"")
       (one 'identifier identifier? "\"org.example.name\"")
       (one 'version version-number? "\"1.2.3\"")
       (for*/list ([clause (in-list (all 'icon))] [given (in-list (cdr clause))])
         (unless (and (path-string? given) (ormap (lambda (e) (has-extension? given e)) '("icns" "ico" "png" "svg")))
           (fail "expected an icon file that ends in .icns, .ico, .png or .svg, got ~e" given))
         (file 'icon given))
       (for/list ([clause (in-list (all 'file-type))])
         (unless (and (>= (length clause) 3) (andmap string? (cdr clause)))
           (fail "expected (file-type \"title\" \"extension\" ...), got ~e" clause))
         (define mime (and (mime-type? (caddr clause)) (caddr clause)))
         (define extensions (if mime (cdddr clause) (cddr clause)))
         (unless (and (pair? extensions) (andmap extension? extensions))
           (fail "expected extensions without their dot, got ~e in ~e" extensions clause))
         (file-type (cadr clause) mime extensions))
       (remove-duplicates
        (for*/list ([clause (in-list (all 'link))] [scheme (in-list (cdr clause))])
          (unless (link-scheme? scheme)
            (fail "expected the scheme of links that are the program's own, in small letters and without its colon, such as \"tasks\", got ~e" scheme))
          scheme))
       (for*/list ([clause (in-list (all 'flatpak))] [option (in-list (cdr clause))])
         (unless (and (string? option) (regexp-match? #rx"^--" option))
           (fail "expected an option of flatpak build-finish, such as \"--share=network\", got ~e" option))
         option)
       (for*/list ([clause (in-list (all 'deb))] [field (in-list (cdr clause))])
         (define parts (and (string? field) (regexp-match #px"^([A-Za-z][A-Za-z-]*):[ ]*([^\r\n]+)$" field)))
         (unless parts
           (fail "expected a field of a .deb's control file, such as \"Depends: libsecret-1-0\", got ~e" field))
         (cons (cadr parts) (caddr parts)))
       (and (pair? (all 'summary)) (one 'summary one-line? "\"one line\""))
       (and (pair? (all 'scripting)) (one 'scripting boolean? "#t"))
       (and (pair? (all 'door)) (one 'door boolean? "#t"))
       (and (pair? (all 'extensions)) (one 'extensions boolean? "#t"))))

(define (one-line? v) (and (string? v) (regexp-match? #px"^[^\r\n]+$" v)))
;; Reverse domain name, in the characters macOS takes in a bundle identifier.
(define (identifier? v) (and (string? v) (regexp-match? #px"^[A-Za-z0-9-]+([.][A-Za-z0-9-]+)+$" v)))
(define (version-number? v) (and (string? v) (regexp-match? #px"^[0-9]+([.][0-9]+){0,2}$" v)))
;; It has a slash, which no extension has.
(define (mime-type? s) (regexp-match? #px"^[a-z]+/[A-Za-z0-9.+_-]+$" s))
;; Without the dot, as macOS lists them.
(define (extension? v) (regexp-match? #px"^[A-Za-z0-9_-]+$" v))

(define (fail message . args)
  (apply error 'application-description message args))
