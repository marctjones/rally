#lang racket/base
;; raco rally-new NAME: the folder of a new program, with a window, a test and what a package needs. raco requires the `run` submodule.
;;
;; The files are plain Racket and the author's own from then on: nothing reads them again, and Rally never changes them.
(require racket/string)
(provide make-program!)

(define rally-address "https://github.com/marctjones/rally.git")

;; folder: where to make it, a path that is not there yet; its last part is the program's name. Returns the files, by their names
(define (make-program! folder)
  (define-values (_base last-part _dir?) (split-path (path->complete-path folder)))
  (define name (if (path? last-part) (path->string last-part) ""))
  (unless (regexp-match? #px"^[a-z][a-z0-9]*(-[a-z0-9]+)*$" name)
    (raise-user-error 'rally-new "a program's name has small letters, digits and single hyphens, and starts with a letter, such as my-notes\n  given: ~a" name))
  (when (or (file-exists? folder) (directory-exists? folder) (link-exists? folder))
    (raise-user-error 'rally-new "it is there already, and nothing was changed: ~a" folder))
  (define title (string-titlecase-first (string-replace name "-" " ")))
  (define (fill text) (string-replace (string-replace (string-replace text "NAME" name) "TITLE" title) "ADDRESS" rally-address))
  (make-directory folder)
  (for/list ([file (in-list files)])
    (define at (fill (car file)))
    (call-with-output-file (build-path folder at) (lambda (o) (write-string (fill (cdr file)) o)))
    at))
(define (string-titlecase-first s) (string-append (string-upcase (substring s 0 1)) (substring s 1)))

(define files
  (list
   (cons "NAME.rkt" #<<END
#lang racket/base
;; TITLE
(module configure-runtime racket/base   ; before the rest is read: the window comes sooner
  (require rally/startup))
(require rally
         (only-in rally/dev reloadable))
(provide open-NAME)

;; What the window shows. It is a function of its own, so that `racket -l- rally/live NAME.rkt` can make it again when you save.
(define (view name)
  (column #:padding 12 #:gap 8
          (text-field name #:name "Name" #:placeholder "Who are you?"
                      #:on-change (lambda (new) (signal-set! name new)))
          (text (signal-map greeting name))))

(define (greeting name)
  (if (string=? name "") "Hello" (format "Hello, ~a" name)))

(define (open-NAME)
  (define name (signal ""))
  (open-window (reloadable 'view (view name))
               #:title "TITLE" #:width 360 #:height 240))

(module+ main
  (set-app-name! "TITLE")
  (void (open-NAME))
  (wait-for-windows))

END
         )
   (cons "NAME-test.rkt" #<<END
#lang racket/base
;; Uses the program as a person does, in a window that is on no screen: raco test NAME-test.rkt
(void (putenv "RALLY_HOST" "headless"))
(require rackunit rally rally/test
         "NAME.rkt")

(test-case "it greets who is typed"
  (define window (open-NAME))
  (check-pred pair? (find-all window #:role 'label #:name "Hello"))
  (type! (find window #:name "Name") "Ada")
  (check-pred pair? (find-all window #:role 'label #:name "Hello, Ada"))
  (window-close! window))

END
         )
   (cons "info.rkt" #<<END
#lang info
;; The package, for `raco pkg install`
(define collection "NAME")
(define version "0.1")
(define pkg-desc "TITLE")
(define deps '("base" ("ADDRESS")))
(define build-deps '("rackunit-lib"))

END
         )
   (cons "NAME.rktd" #<<END
;; The application that `raco rally-bundle NAME.rktd` makes. The manual's "An application people can install" says what else can stand here.
((program    "NAME.rkt")
 (name       "TITLE")
 (identifier "org.example.NAME")   ; put your own domain here before anybody installs it, and keep it
 (version    "0.1"))

END
         )))

(module+ run
  (require racket/cmdline)
  (define folder
    (command-line
     #:program "raco rally-new"
     #:usage-help "Makes the folder <name> with a new Rally program: a window, a test, and descriptions of the package and the application."
     #:args (name) name))
  (define made (make-program! folder))
  (define program (car made))
  (define test (cadr made))
  (printf "~a has ~a.\n\n  cd ~a\n  racket ~a                    runs it\n  racket -l- rally/live ~a     runs it, and shows what you change when you save\n  raco test ~a\n"
          folder (string-join made ", ") folder program program test))
