#lang racket/base
;; raco rally-bundle. raco requires the `run` submodule, so requiring this module does nothing.
(module+ run
  (require racket/cmdline "description.rkt" "macos.rkt")
  (define folder "dist")
  (define image? #t)
  (define file
    (command-line
     #:program "raco rally-bundle"
     #:once-each
     [("-o" "--output") path "Folder to write into (default: dist)" (set! folder path)]
     [("--no-image") "Make the application only, no disk image" (set! image? #f)]
     #:args (description) description))
  (unless (eq? (system-type 'os) 'macosx)
    (raise-user-error 'rally-bundle "only macOS applications can be made so far"))
  (define a (read-app-description file))
  (define application (make-mac-application a folder))
  (printf "~a\n" application)
  (when image?
    (printf "~a\n" (make-disk-image a application folder))))
