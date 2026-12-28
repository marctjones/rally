#lang racket/base
;; Settings (settings.rkt, #347) whose file was cut off, as when the disk was full or the machine stopped while it was written. A
;; process keeps its settings in one file, so this is apart from rally-documents-test.rkt, which has a file that is whole.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file "../rally/main.rkt" (only-in "../rally/private/base/platform-lib.rkt" app-dirs-config app-paths current-disk-flush)
         (only-in "../rally/test.rkt" current-paths-backend make-test-paths-backend))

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
  ;; the thread that writes takes it over from this one
  (define flushed '())
  (current-disk-flush (lambda (p) (unless (directory-exists? p) (set! flushed (cons (file->value p) flushed)))))
  (check-not-exn (lambda () (keep-settings! "Cut off")))
  (check-equal? (list (signal-peek size) (signal-peek name)) '(14 "none"))
  (signal-set! size 21)
  (define (read-now) (with-handlers ([exn:fail:read? (lambda (_) #f)]) (file->value kept)))
  (check-true (for/or ([_ 400]) (sync/timeout 0.01 never-evt) (let ([v (read-now)]) (and (hash? v) (equal? (hash-ref v 'size #f) 21))))
              "the change was written")
  (check-equal? flushed (list (file->value kept)) "the disk had all of it before it took the file's place (#442)")
  (check-equal? (file->string (build-path folder "settings-unread.rktd")) (substring whole 0 (- (string-length whole) 4)) "what could not be read is kept (#489)")
  ;; and again, beside the first
  (call-with-output-file kept #:exists 'truncate (lambda (out) (write-string "#hasheq((name . " out)))
  (signal-set! size 22)
  (check-true (for/or ([_ 400]) (sync/timeout 0.01 never-evt) (let ([v (read-now)]) (and (hash? v) (equal? (hash-ref v 'size #f) 22)))))
  (check-equal? (file->string (build-path folder "settings-unread-2.rktd")) "#hasheq((name . ")
  (check-equal? (length (directory-list folder)) 3))

(delete-directory/files dir)
