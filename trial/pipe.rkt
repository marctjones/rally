#lang racket/base
(define-values (i o) (open-input-output-file "\\\\.\\pipe\\ls-trial" #:exists 'append))
(define r (thread (lambda () (write (list 'read (read-line i))) (newline))))
(sleep 0.3)
(define w (thread (lambda () (write-bytes #"hi\n" o) (flush-output o) (write 'written) (newline))))
(write (list 'write-done (and (sync/timeout 4 w) #t) 'read-done (and (sync/timeout 4 r) #t))) (newline)
(exit 0)
