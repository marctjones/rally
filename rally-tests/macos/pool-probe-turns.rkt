#lang racket/base
;; What the Cocoa host's pump does with an event that lasts (host/cocoa/app.rkt): turns for other threads inside its pool.
(require ffi/unsafe "../../rally/private/host/cocoa/ffi.rkt" "../../rally/private/host/native/callback.rkt" "../../rally/private/host/native/turns.rkt")
(provide send-one)
(define qsort (get-ffi-obj 'qsort #f (_fun _pointer _size _size _fpointer -> _void)))
(define compare (foreign-callback (lambda (a b) (give-turns) 0) (callback-type (_fun #:atomic? #t _pointer _pointer -> _int) 0)))
(define p (malloc 'raw 16))
(define (send-one)
  (with-autorelease (call-dispatching (lambda () (qsort p 2 4 compare))))
  (sleep 0))
