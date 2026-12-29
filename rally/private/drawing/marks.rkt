#lang racket/base
;; For the measuring of #690 only; not to be merged. (mark! name value ...) with RALLY_MARKS=FILE: when, on Metal's and AppKit's clock.
(require ffi/unsafe ffi/unsafe/atomic)
(provide mark! marking? try?)
(define file (getenv "RALLY_MARKS"))
(define marking? (and file #t))
(define tries (regexp-split #rx"," (or (getenv "RALLY_TRY") "")))
(define (try? name) (and (member name tries) #t))
(define clock (and file (get-ffi-obj "CACurrentMediaTime" (ffi-lib "/System/Library/Frameworks/QuartzCore.framework/QuartzCore") (_fun -> _double))))
(define kept '())
(define (mark! name . more) (when file (start-atomic) (set! kept (cons (list* name (clock) more) kept)) (end-atomic)))
(when file
  (void (thread (lambda ()
    (let loop ()
      (sleep 3)
      (define l (begin (start-atomic) (begin0 (reverse kept) (set! kept '()) (end-atomic))))
      (call-with-output-file file #:exists 'append (lambda (o) (for ([m l]) (writeln m o))))
      (loop))))))
