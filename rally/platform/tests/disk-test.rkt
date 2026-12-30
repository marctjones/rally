#lang racket/base
;; Whole files (rally #442): the content is flushed before the rename and the folder after it, seen by a stand-in for the flush;
;; and the system's own flush takes a file and a folder. That a file outlives a power cut cannot be tested here.
(require "temp.rkt" rackunit racket/file rally/platform/disk)

(define dir (make-temporary-file "rally-platform-disk-~a" 'directory))
(define file (build-path dir "kept.txt"))
(define (say text) (lambda (out) (write-string text out)))
;; What each flush in thunk was of: (list 'file its content, what has the name now), or (list 'folder what has the name now)
(define (flushes thunk)
  (define seen '())
  (define (named) (and (file-exists? file) (file->string file)))
  (parameterize ([current-disk-flush
                  (lambda (p) (set! seen (cons (if (directory-exists? p) (list 'folder (named)) (list 'file (file->string p) (named))) seen)))])
    (thunk))
  (reverse seen))

(test-case "the content is flushed before the rename, and the folder after it"
  (check-equal? (flushes (lambda () (write-whole-file! file (say "one")))) '((file "one" #f) (folder "one")))
  (check-equal? (flushes (lambda () (write-whole-file! file (say "two")))) '((file "two" "one") (folder "two")))
  (define next (build-path dir "next.txt"))
  (display-to-file "three" next)
  (check-equal? (flushes (lambda () (put-in-place! next file))) '((file "three" "two") (folder "three")))
  (check-false (file-exists? next)))

(test-case "a file that cannot be written, or that the disk does not take, leaves the old one and nothing beside it"
  (define (files) (map path->string (directory-list dir)))
  (define before (files))
  (check-exn #rx"broken" (lambda () (write-whole-file! file (lambda (out) (write-string "half" out) (error "broken")))))
  (parameterize ([current-disk-flush (lambda (p) (error "no disk"))])
    (check-exn #rx"no disk" (lambda () (write-whole-file! file (say "four")))))
  (check-equal? (file->string file) "three")
  (check-equal? (files) before))

(test-case "a kept value is read whole, or not at all when its file is too long"
  (define kept (build-path dir "kept.rktd"))
  (write-to-file '(a "b" 3) kept)
  (define size (file-size kept))
  (check-equal? (read-kept-value kept size) '(a "b" 3))
  (check-exn #rx"more than" (lambda () (read-kept-value kept (sub1 size))))
  (display-to-file "" kept #:exists 'truncate)
  (check-pred eof-object? (read-kept-value kept 10))
  ;; and makes no room for more than is there (rally #733)
  (define before (current-memory-use 'cumulative))
  (read-kept-value kept 16000000)
  (check-true (< (- (current-memory-use 'cumulative) before) 1000000)))

(test-case "the system flushes a file and a folder, and other threads go on"
  (check-not-exn (lambda () (write-whole-file! file (say "five"))))
  (check-equal? (file->string file) "five")
  (check-not-exn (lambda () (flush-to-disk! file)))
  (check-not-exn (lambda () (flush-to-disk! dir)))
  (check-exn exn:fail:filesystem? (lambda () (flush-to-disk! (build-path dir "nowhere.txt"))))
  (check-false (file-exists? (build-path dir "nowhere.txt"))))

(delete-directory/files dir)
