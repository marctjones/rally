#lang racket/base
;; Require this first in a test that makes temporary files or folders. Everything the test
;; process puts in the system's temporary folder (make-temporary-file, make-temporary-directory,
;; here and in the subprocesses it starts) goes into one folder of its own instead, which is
;; deleted when the process exits, even when a check failed before the test's own clean-up (#331).
(require racket/contract/base racket/file)
(provide (contract-out [test-temp-dir path?]))

(define test-temp-dir (make-temporary-directory "rally-test~a"))
;; TMP and TEMP are Windows'
(for ([name (in-list '("TMPDIR" "TMP" "TEMP"))]) (putenv name (path->string test-temp-dir)))
;; Windows may hold a program for a moment after it ended, and does not delete it then.
(define (delete-all! [tries 20])
  (with-handlers ([(lambda (e) (and (exn:fail:filesystem? e) (positive? tries))) (lambda (_) (sleep 0.1) (delete-all! (sub1 tries)))])
    (delete-directory/files test-temp-dir #:must-exist? #f)))
(void (plumber-add-flush! (current-plumber) (lambda (_) (delete-all!))))

(module+ test
  (require rackunit racket/path)
  (check-true (directory-exists? test-temp-dir))
  (check-equal? (simplify-path (find-system-path 'temp-dir)) (simplify-path (path->directory-path test-temp-dir))
                "make-temporary-* now puts its files inside")
  (define f (make-temporary-file "probe~a"))
  (check-true (file-exists? (build-path test-temp-dir (file-name-from-path f)))))
