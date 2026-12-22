#lang racket/base
;; The macOS application bundle and its disk image, both unsigned. raco exe makes a GRacket application, the same
;; steps as raco distribute put Racket and the program's files inside it, and its Info.plist is rewritten.
(require compiler/distribute compiler/find-exe racket/contract/base racket/file racket/system xml/plist
         "description.rkt" "plist.rkt")
(provide
 (contract-out
  [make-mac-application (-> app? path-string? path?)]
  [make-disk-image (-> app? path-string? path-string? path?)]))

;; The .app in `folder`, which replaces one of the same name.
(define (make-mac-application a folder)
  (define bundle (format "~a.app" (app-name a)))
  (define result (build-path (path->complete-path folder) bundle))
  (call-with-temporary-folder
   (lambda (work)
     (define built (build-path work bundle))
     (apply run (find-exe) "-l-" "raco" "exe" "--gui"
            (append (if (app-icon a) (list "--icns" (app-icon a)) '())
                    (list "-o" built (app-program a))))
     (make-directory* folder)
     (delete-directory/files result #:must-exist? #f)
     (assemble-distribution folder (list built))))
  (define info (build-path result "Contents" "Info.plist"))
  (define plist (app-plist (call-with-input-file info read-plist) a))
  (call-with-output-file info #:exists 'truncate (lambda (out) (write-plist plist out)))
  result)

;; A compressed image in `folder` that holds the application and a link to Applications, to drag it onto.
(define (make-disk-image a application folder)
  (define result (build-path (path->complete-path folder) (format "~a-~a.dmg" (app-name a) (app-version a))))
  (call-with-temporary-folder
   (lambda (work)
     ;; ditto keeps the frameworks' links and the files' permissions
     (run "/usr/bin/ditto" application (build-path work (format "~a.app" (app-name a))))
     (make-file-or-directory-link "/Applications" (build-path work "Applications"))
     (run "/usr/bin/hdiutil" "create" "-quiet" "-ov" "-format" "UDZO" "-volname" (app-name a) "-srcfolder" work result)))
  result)

(define (run program . args)
  (unless (apply system* program args)
    (error 'rally-bundle "~a failed; its own message is above" program)))

(define (call-with-temporary-folder proc)
  (define folder (make-temporary-directory "rally-bundle~a"))
  (dynamic-wind void
                (lambda () (proc folder))
                (lambda () (delete-directory/files folder #:must-exist? #f))))
