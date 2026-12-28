#lang racket/base
;; Files that are whole after the power failed (rally #442). A file that takes another's place is written under another name and
;; renamed; its new name can reach the disk before its content does, and then it is empty, with the old content gone. So the
;; disk is asked to keep the content before the rename, and the folder, which holds the name, after it.
;;
;;   (write-whole-file! path proc)   what proc writes to the port it is given becomes the file, or none of it
;;   (put-in-place! from to)         the file from, written before, takes the name to
;;   (read-kept-value path most)     the one value that a program of ours wrote to the file. Raises for a file of more than most bytes
;;   (flush-to-disk! path)           returns once the disk has the file's content, or the folder's names. Raises when it does
;;                                   not take a file; a folder is flushed where the system can
;;
;; Asking takes the disk milliseconds, so a thread of the system's waits for it and Racket's other threads go on (private/disk-flush.rkt).
(require (rename-in racket/contract/base [-> c->]) racket/file racket/path "private/disk-flush.rkt")
(provide
 (contract-out
  [write-whole-file! (c-> path? (c-> output-port? any) void?)]
  [put-in-place! (c-> path? path? void?)]
  [read-kept-value (c-> path? exact-positive-integer? any/c)]
  [flush-to-disk! (c-> path? void?)]
  ;; what is asked to flush a file or a folder: a test puts another in its place, to see when it is asked
  [current-disk-flush (parameter/c (c-> path? any))]))

(define (write-whole-file! path proc)
  (call-with-atomic-output-file path
    (lambda (out part)
      (proc out)
      (close-output-port out)
      (flush-to-disk! part)))
  (flush-folder-of! path))

;; What is read is counted, not what the system says of the file: a pipe has no size.
(define (read-kept-value path most)
  (define bs (call-with-input-file path (lambda (in) (read-bytes (add1 most) in))))
  (when (and (bytes? bs) (> (bytes-length bs) most))
    (raise (exn:fail:filesystem (format "~a: more than ~a bytes" path most) (current-continuation-marks))))
  (read (open-input-bytes (if (bytes? bs) bs #""))))

(define (put-in-place! from to)
  (flush-to-disk! from)
  (rename-file-or-directory from to #t)
  (flush-folder-of! to))

(define (flush-to-disk! path) (void ((current-disk-flush) path)))
(define (flush-folder-of! path) (flush-to-disk! (or (path-only path) (current-directory))))

(define current-disk-flush (make-parameter ask-the-system!))
