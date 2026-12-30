#lang racket/base
;; Racket's ffi/unsafe/objc, with nsstring and nsalloc that stand on it, for all of Rally that runs on macOS. Nothing else of Rally requires those.
;;
;; Racket's module looks for a library by a bare name as it is loaded, where the system goes by the process's folder and Racket by its own.
;; Both are the root while it loads, as system-library.rkt has it, and what they were afterwards.
;;
;; Racket runs these in this order, as long as none of them requires an earlier one; rally-tests/rally-system-library-test.rkt holds it.
(require "at-root.rkt" ffi/unsafe/objc ffi/unsafe/nsstring ffi/unsafe/nsalloc "back-from-root.rkt")
(provide (all-from-out ffi/unsafe/objc ffi/unsafe/nsstring ffi/unsafe/nsalloc) objc-loaded)

;; for who only needs it to be loaded
(define (objc-loaded) (void))
