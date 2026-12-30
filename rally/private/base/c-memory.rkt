#lang racket/base
;; What C code has let go of, given back to the system (layer 0; rally #676): glibc keeps freed memory for later, wherever it lies, and a large
;; file or its pictures leave tens of megabytes so. The C libraries of macOS and Windows, and musl, have no such call: nothing happens there.
(require "contract.rkt" (rename-in ffi/unsafe [-> f:->]))
;;   (before-giving-back! let-go!)   let-go! is called first, each time: it has C let go of what the program holds no more
(provide (contract-out [give-back-c-memory! (-> void?)] [before-giving-back! (-> (-> any) void?)]))
(define malloc_trim (and (eq? (system-type 'os) 'unix) (get-ffi-obj "malloc_trim" #f (_fun _size f:-> _int) (lambda () #f))))
(define let-go '())
(define (before-giving-back! let-go!) (set! let-go (cons let-go! let-go)))
(define (give-back-c-memory!)
  (for ([let-go! (in-list let-go)]) (let-go!))
  (when malloc_trim (void (malloc_trim 0))))
