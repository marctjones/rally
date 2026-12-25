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
;; Asking takes the disk milliseconds, so a thread of the system's waits for it and Racket's other threads go on.
(require (rename-in racket/contract/base [-> c->]) racket/file racket/path
         ffi/unsafe ffi/unsafe/os-async-channel ffi/unsafe/os-thread ffi/unsafe/port)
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

;; ---- asking the system ----------------------------------------------------------------------------------

(define os (system-type 'os))
(define-syntax-rule (unix-call name type) (and (not (eq? os 'windows)) (get-ffi-obj name #f type)))
(define c-open (unix-call 'open (_fun #:varargs-after 2 _bytes/nul-terminated _int -> _int)))
(define c-close (unix-call 'close (_fun _int -> _int)))
(define c-fsync (unix-call 'fsync (_fun #:blocking? #t _int -> _int)))
;; On a Mac fsync leaves the content in the disk's own memory. This has it written, where the volume can: one on a network may not.
(define F_FULLFSYNC 51)
(define c-fcntl (and (eq? os 'macosx) (get-ffi-obj 'fcntl #f (_fun #:blocking? #t #:varargs-after 2 _int _int -> _int))))
(define FlushFileBuffers
  (and (eq? os 'windows) (get-ffi-obj 'FlushFileBuffers (ffi-lib "kernel32") (_fun #:blocking? #t _intptr -> _bool))))

(define (elsewhere thunk)
  (define answer (make-os-async-channel))
  (call-in-os-thread (lambda () (os-async-channel-put answer (thunk))))
  (sync answer))

;; Whether the system said that it is done. The descriptor is that thread's alone, so none is left open when the thread that
;; waits is killed.
(define (flushed-on-unix? path)
  (define name (path->bytes path))
  (elsewhere
   (lambda ()
     (define descriptor (c-open name 0))   ; for reading: a file that may not be written to is flushed too
     (and (not (negative? descriptor))
          (let ([done? (or (and c-fcntl (zero? (c-fcntl descriptor F_FULLFSYNC))) (zero? (c-fsync descriptor)))])
            (c-close descriptor)
            done?)))))

;; Windows flushes only a file that is open for writing, and no folder. 'update: a file that is not there is an error, not a new one.
(define (flushed-on-windows? path)
  (define port (open-output-file path #:exists 'update))
  (dynamic-wind void
                (lambda ()
                  (define handle (unsafe-port->file-descriptor port))
                  (elsewhere (lambda () (FlushFileBuffers handle))))
                (lambda () (close-output-port port))))

(define (ask-the-system! given)
  (define path (path->complete-path given))
  (define folder? (directory-exists? path))
  (define done?
    (cond [(not (eq? os 'windows)) (flushed-on-unix? path)]
          [folder? #t]
          [else (flushed-on-windows? path)]))
  (unless (or done? folder?)
    (raise (exn:fail:filesystem (format "~a: the disk did not take what was written" path) (current-continuation-marks)))))

(define current-disk-flush (make-parameter ask-the-system!))
