#lang racket/base
;; raco rally-bundle. raco requires the `run` submodule, so requiring this module does nothing.
(module+ run
  (require racket/cmdline "description.rkt" "macos.rkt" "linux.rkt" "windows.rkt")
  (define folder "dist")
  (define installer? #t)
  (define file
    (command-line
     #:program "raco rally-bundle"
     #:once-each
     [("-o" "--output") path "Folder to write into (default: dist)" (set! folder path)]
     [("--no-installer") "Make the application only: no disk image, Flatpak or installer" (set! installer? #f)]
     #:args (description) description))
  (define a (read-app-description file))
  ;; each for the system it runs on
  (define-values (make-application make-package)
    (case (system-type 'os)
      [(macosx) (values make-mac-application (lambda (application) (make-disk-image a application folder)))]
      [(windows) (values make-windows-application (lambda (_application) (make-installer a folder)))]
      [else (values make-linux-application (lambda (application) (make-flatpak a application folder)))]))
  (define application (make-application a folder))
  (printf "~a\n" application)
  (when installer? (printf "~a\n" (make-package application))))
