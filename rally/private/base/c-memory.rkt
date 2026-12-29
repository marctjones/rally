#lang racket/base
;; What C code has let go of, given back to the system (layer 0; rally #676): glibc keeps freed memory for later, wherever it lies, and a large
;; file or its pictures leave tens of megabytes so. The C libraries of macOS and Windows, and musl, have no such call: nothing happens there.
(require "contract.rkt" (rename-in ffi/unsafe [-> f:->]))
(provide (contract-out [give-back-c-memory! (-> void?)]))
(define malloc_trim (and (eq? (system-type 'os) 'unix) (get-ffi-obj "malloc_trim" #f (_fun _size f:-> _int) (lambda () #f))))
(define (give-back-c-memory!) (when malloc_trim (void (malloc_trim 0))))
