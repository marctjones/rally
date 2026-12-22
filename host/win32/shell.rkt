#lang racket/base
;; What Windows' shell is told of an application, beside its windows (rally #344).
(require ffi/unsafe "ffi.rkt")
(provide note-recent-document! let-another-copy-forward!)

(define SHARD_PATHW 3)
(define-shell32 SHAddToRecentDocs (_fun _uint32 _pointer -> _void))
(define (note-recent-document! path) (SHAddToRecentDocs SHARD_PATHW (wide-string (path->string path) 'atomic-interior)))

;; Windows lets only the program that the person started just now bring a window to the front. This one gives that to
;; whichever asks next: the copy that runs already.
(define ASFW_ANY #xFFFFFFFF)
(define-user32 AllowSetForegroundWindow (_fun _uint32 -> _bool))
(define (let-another-copy-forward!) (void (AllowSetForegroundWindow ASFW_ANY)))
