#lang racket/base
;; What an application is, as data: the .rktd file the person who publishes it writes. It holds no certificate, no
;; identity and no password.
;;
;;   ((program    "tasks.rkt")
;;    (name       "Tasks")
;;    (identifier "org.example.tasks")
;;    (version    "1.0")
;;    (icon       "tasks.icns")            ; optional
;;    (file-type  "Task list" "tasks"))    ; optional, and as often as there are types
(require racket/contract/base racket/list "../platform-lib.rkt")
(provide
 (contract-out
  [struct file-type ([title string?] [extensions (non-empty-listof string?)])]
  [struct app ([program path?] [name app-name?] [identifier string?] [version string?] [icon (or/c #f path?)]
               [file-types (listof file-type?)])]
  [read-app-description (-> path-string? app?)]
  [datum->app (-> any/c (and/c path? complete-path?) app?)]))

(struct file-type (title extensions) #:transparent)
(struct app (program name identifier version icon file-types) #:transparent)

(define (read-app-description file)
  (define path (path->complete-path file))
  (define-values (folder _name _dir?) (split-path path))
  (datum->app (call-with-input-file path read) folder))

;; Paths in the description are relative to the folder that holds it.
(define (datum->app datum folder)
  (unless (and (list? datum) (andmap (lambda (c) (and (pair? c) (symbol? (car c)) (list? c))) datum))
    (fail "expected a list of clauses, each a list that starts with its name, got ~e" datum))
  (for ([clause (in-list datum)])
    (unless (memq (car clause) '(program name identifier version icon file-type))
      (fail "unknown clause ~e" clause)))
  (define (one key ok? what #:required? [required? #t])
    (define found (filter (lambda (c) (eq? (car c) key)) datum))
    (cond [(and (null? found) (not required?)) #f]
          [(and (= (length found) 1) (= (length (car found)) 2) (ok? (cadar found))) (cadar found)]
          [else (fail "expected one (~a ~a) clause, got ~e" key what found)]))
  (define (file key #:required? [required? #t])
    (define given (one key path-string? "\"file\"" #:required? required?))
    (and given
         (let ([path (path->complete-path given folder)])
           (unless (file-exists? path) (fail "the ~a file does not exist: ~a" key path))
           path)))
  (app (file 'program)
       (one 'name app-name? "\"a file name\"")
       (one 'identifier identifier? "\"org.example.name\"")
       (one 'version version-number? "\"1.2.3\"")
       (file 'icon #:required? #f)
       (for/list ([clause (in-list datum)] #:when (eq? (car clause) 'file-type))
         (unless (and (>= (length clause) 3) (andmap string? (cdr clause)) (andmap extension? (cddr clause)))
           (fail "expected (file-type \"title\" \"extension\" ...), got ~e" clause))
         (file-type (cadr clause) (cddr clause)))))

;; Reverse domain name, in the characters macOS takes in a bundle identifier.
(define (identifier? v) (and (string? v) (regexp-match? #px"^[A-Za-z0-9-]+([.][A-Za-z0-9-]+)+$" v)))
(define (version-number? v) (and (string? v) (regexp-match? #px"^[0-9]+([.][0-9]+){0,2}$" v)))
;; Without the dot, as macOS lists them.
(define (extension? v) (regexp-match? #px"^[A-Za-z0-9_-]+$" v))

(define (fail message . args)
  (apply error 'application-description message args))
