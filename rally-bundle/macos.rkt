#lang racket/base
;; The macOS application bundle and its disk image, neither signed by anyone. raco exe makes a GRacket application, the same
;; steps as raco distribute put Racket and the program's files inside it, and its Info.plist is rewritten.
(require racket/contract/base racket/file xml/plist "build.rkt" "description.rkt" "notices.rkt" "plist.rkt")
(provide
 (contract-out
  [make-mac-application (-> app? path-string? path?)]
  [make-disk-image (-> app? path-string? path-string? path?)]))

;; The .app in `folder`, which replaces one of the same name.
(define (make-mac-application a folder)
  (define bundle (format "~a.app" (app-name a)))
  (define result (build-path (path->complete-path folder) bundle))
  (make-directory* folder)
  (delete-directory/files result #:must-exist? #f)
  (call-with-temporary-folder
   (lambda (work) (assemble-program! a bundle work folder #:icon-flag "--icns" #:icon (app-icon a "icns"))))
  (write-program-notices! result (build-path result "Contents" "Resources" "licenses"))     ; before the seal
  (define info (build-path result "Contents" "Info.plist"))
  (define plist (app-plist (call-with-input-file info read-plist) a))
  (call-with-output-file info #:exists 'truncate (lambda (out) (write-plist plist out)))
  ;; Racket signs the program alone. Without a seal on the whole, macOS calls a copy from the web damaged, and the person is
  ;; given no way to open it. "-": a seal that names nobody
  (run "/usr/bin/codesign" "--force" "--deep" "--sign" "-" result)
  result)

;; A compressed image in `folder` that holds the application and a link to Applications, to drag it onto.
(define (make-disk-image a application folder)
  (define result (build-path (path->complete-path folder) (format "~a-~a.dmg" (app-name a) (app-version a))))
  (call-with-temporary-folder
   (lambda (work)
     ;; ditto keeps the frameworks' links and the files' permissions
     (run "/usr/bin/ditto" application (build-path work (format "~a.app" (app-name a))))
     (make-file-or-directory-link "/Applications" (build-path work "Applications"))
     (run "/usr/bin/hdiutil" "create" "-ov" "-format" "UDZO" "-volname" (app-name a) "-srcfolder" work result)))
  result)
