#lang racket/base
;; Settings (settings.rkt, #347) whose file was cut off, as when the disk was full or the machine stopped while it was written. A
;; process keeps its settings in one file, so this is apart from rally-documents-test.rkt, which has a file that is whole.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file "../main.rkt" (only-in "../platform-lib.rkt" app-dirs-config app-paths)
         (only-in "../test.rkt" current-paths-backend make-test-paths-backend))

(define dir (make-temporary-file "rally-settings-~a" 'directory))
(current-paths-backend (make-test-paths-backend (build-path dir "home")))

(test-case "a file that was cut off leaves the defaults, and the next change writes a whole one"
  (define folder (app-dirs-config (app-paths "Cut off")))
  (define kept (build-path folder "settings.rktd"))
  (make-directory* folder)
  (define whole (let ([out (open-output-string)]) (write (hasheq 'size 20 'name "Ada") out) (get-output-string out)))
  (call-with-output-file kept (lambda (out) (write-string (substring whole 0 (- (string-length whole) 4)) out)))
  (define size (setting 'size 14 #:contract exact-positive-integer?))
  (define name (setting 'name "none" #:contract string?))
  (check-not-exn (lambda () (keep-settings! "Cut off")))
  (check-equal? (list (signal-peek size) (signal-peek name)) '(14 "none"))
  (signal-set! size 21)
  (define (read-now) (with-handlers ([exn:fail:read? (lambda (_) #f)]) (file->value kept)))
  (check-true (for/or ([_ 400]) (sync/timeout 0.01 never-evt) (let ([v (read-now)]) (and (hash? v) (equal? (hash-ref v 'size #f) 21))))
              "the change was written"))

(delete-directory/files dir)
