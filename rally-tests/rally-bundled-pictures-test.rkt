#lang racket/base
;; An application made by raco rally-bundle's functions decodes pictures apart, in its own executable started once more (rally #445). It opens no window.
(require "temp.rkt" rackunit racket/file racket/port racket/runtime-path racket/system "../rally/draw.rkt" "../rally-bundle/description.rkt" "../rally-bundle/linux.rkt"
         "../rally-bundle/macos.rkt" "../rally-bundle/windows.rkt" (only-in "../rally/platform/processes.rkt" sandbox-problem))
(define-runtime-path program "bundled-picture-app.rkt")

(define a (datum->app `((program ,(path->string (simplify-path program))) (name "Picture check") (identifier "org.example.rally-picture-check") (version "1.0"))
                      (current-directory)))
(define folder (build-path test-temp-dir "a folder"))
(make-directory* folder)
(define executable
  (case (system-type 'os)
    [(macosx) (build-path (make-mac-application a folder) "Contents" "MacOS" "Picture check")]
    [(windows) (build-path (make-windows-application a folder) "Picture check.exe")]
    [else (build-path (make-linux-application a folder) "bin" "org.example.rally-picture-check")]))

;; -> what the application wrote, and what it said on its ports
(define (run-application [file executable])
  (define picture (build-path test-temp-dir "picture.png"))
  (define result (make-temporary-file "result~a" #:base-dir test-temp-dir))
  (delete-file result)
  (call-with-output-file picture #:exists 'truncate (lambda (out) (write-bytes (write-picture (render-picture 40 30 (lambda (g) (fill-rect! g "red" 5 5 20 5)))) out)))
  (define said (open-output-string))
  (parameterize ([current-output-port said] [current-error-port said] [current-input-port (open-input-string "")])
    (system* file picture result))
  (values (and (file-exists? result) (file->value result)) (get-output-string said)))
(define expected (if (sandbox-problem) (list (sandbox-problem) #f #f) '(#f (40 30) #f)))

(test-case "the application is its own picture worker"
  (define-values (answer said) (run-application))
  (check-equal? answer expected said))
(unless (eq? (system-type 'os) 'windows)
  (test-case "also when it is started through a link, as a package's command is"
    (define link (build-path test-temp-dir "a-link"))
    (make-file-or-directory-link executable link)
    (define-values (answer said) (run-application link))
    (check-equal? answer expected said)))
