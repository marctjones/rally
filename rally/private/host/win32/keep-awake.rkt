#lang racket/base
;; Keeping the display on or the computer awake on Windows (layer 3; rally #494): a power request, which `powercfg /requests` lists
;; with its reason. Unlike SetThreadExecutionState's, each hold is one of its own, and it may be ended on any thread.
;;
;;   win32-keeper    the service the backend lists (tree/keep-awake.rkt)
(require ffi/unsafe "ffi.rkt" "../../tree/keep-awake.rkt")
(provide win32-keeper)

;; REASON_CONTEXT, with a text: its Reason is a union as large as three pointers
(define-cstruct _REASON_CONTEXT ([Version _ULONG] [Flags _DWORD] [text _pointer] [more1 _pointer] [more2 _pointer]) #:malloc-mode 'atomic-interior)
(define POWER_REQUEST_CONTEXT_SIMPLE_STRING 1)
(define PowerRequestDisplayRequired 0) (define PowerRequestSystemRequired 1)
(define-kernel32 PowerCreateRequest (_wfun _REASON_CONTEXT-pointer -> _intptr))
(define-kernel32 PowerSetRequest (_wfun _intptr _int -> _BOOL))
(define-kernel32 CloseHandle/number (_wfun _intptr -> _BOOL) #:c-id CloseHandle)
(define INVALID_HANDLE_VALUE -1)

(define (hold! reason display?)
  (define text (wide-string reason 'atomic-interior))
  (define request (PowerCreateRequest (make-REASON_CONTEXT 0 POWER_REQUEST_CONTEXT_SIMPLE_STRING text #f #f)))
  (void/reference-sink text)
  (cond
    [(eqv? request INVALID_HANDLE_VALUE) #f]
    [(for/and ([kind (in-list (if display? (list PowerRequestDisplayRequired PowerRequestSystemRequired) (list PowerRequestSystemRequired)))])
       (not (zero? (PowerSetRequest request kind))))
     (lambda () (CloseHandle/number request))]      ; which ends what it asked for
    [else (CloseHandle/number request) #f]))

(define win32-keeper (make-keeper hold!))
