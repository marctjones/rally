#lang racket/base
;; Paper size on Windows: the user's region setting LOCALE_IPAPERSIZE (Settings > Time & language >
;; Region), the same DMPAPER_ codes a printer's DEVMODE uses: 1 Letter, 5 Legal, 8 A3, 9 A4, 11 A5.
(require (rename-in racket/contract/base [-> c->]) ffi/unsafe "../paper.rkt")
(provide (contract-out [windows-paper-backend (c-> paper-backend?)]
                       [dmpaper->paper-size (c-> exact-integer? paper-size?)]))

(define kernel32 (and (eq? (system-type) 'windows) (ffi-lib "kernel32.dll")))
(define GetLocaleInfoEx
  (and kernel32 (get-ffi-obj "GetLocaleInfoEx" kernel32 (_fun #:abi 'stdcall _pointer _uint32 _pointer _int -> _int))))
(define LOCALE_IPAPERSIZE #x100A)
(define LOCALE_RETURN_NUMBER #x20000000)

(define (dmpaper->paper-size code)
  (case code
    [(1) paper-letter] [(5) paper-legal] [(8) paper-a3] [(9) paper-a4] [(11) paper-a5]
    [else paper-a4]))

(define (windows-paper-size)
  (define out (malloc 4 'atomic-interior))
  ;; NULL locale name: the user's default locale; with LOCALE_RETURN_NUMBER the answer is a DWORD
  ;; and the buffer's size is counted in WCHARs (2)
  (if (zero? (GetLocaleInfoEx #f (bitwise-ior LOCALE_IPAPERSIZE LOCALE_RETURN_NUMBER) out 2))
      paper-a4
      (dmpaper->paper-size (ptr-ref out _uint32))))

(define (windows-paper-backend)
  (make-paper-backend #:name 'windows #:default-paper-size windows-paper-size))
