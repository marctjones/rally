#lang racket/base
;; The disk asked to keep a file's content, or a folder's names, by the system's own calls (rally #442, #543).
;;
;;   (ask-the-system! path)   returns once the disk has them. Raises when it does not take a file; a folder is flushed where the system can
;;
;; It takes milliseconds, so a thread of the system's waits and Racket's other threads go on.
(require "system-library.rkt" ffi/unsafe ffi/unsafe/os-async-channel ffi/unsafe/os-thread ffi/unsafe/port)
(provide ask-the-system!)

(define os (system-type 'os))
(define-syntax-rule (unix-call name type) (and (not (eq? os 'windows)) (get-ffi-obj name #f type)))
(define c-open (unix-call 'open (_fun #:varargs-after 2 _bytes/nul-terminated _int -> _int)))
(define c-close (unix-call 'close (_fun _int -> _int)))
(define c-fsync (unix-call 'fsync (_fun #:blocking? #t _int -> _int)))
;; On a Mac fsync leaves the content in the disk's own memory. This has it written, where the volume can: one on a network may not.
(define F_FULLFSYNC 51)
(define c-fcntl (and (eq? os 'macosx) (get-ffi-obj 'fcntl #f (_fun #:blocking? #t #:varargs-after 2 _int _int -> _int))))
(define FlushFileBuffers
  (and (eq? os 'windows) (get-ffi-obj 'FlushFileBuffers (system-library "kernel32") (_fun #:blocking? #t _intptr -> _bool))))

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
