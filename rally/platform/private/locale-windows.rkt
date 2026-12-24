#lang racket/base
;; What the person chose on Windows (Settings, Time & language, Region), from GetLocaleInfoEx for the
;; user's default locale, which answers with their changes in place, and the display language for
;; plurals.
(require (rename-in racket/contract/base [-> c->])
         ffi/unsafe
         "../locale.rkt" "locale-names.rkt" "utf16.rkt")
(provide (contract-out [windows-locale-backend (c-> locale-backend?)]))

(define windows? (eq? (system-type) 'windows))
(define kernel32 (and windows? (ffi-lib "kernel32.dll")))
(define-syntax-rule (define-win name type)
  (define name (and kernel32 (get-ffi-obj (symbol->string 'name) kernel32 type (lambda () #f)))))

(define-win GetLocaleInfoEx (_fun _pointer _uint32 _bytes _int -> _int))
(define-win GetUserDefaultUILanguage (_fun -> _uint16))
(define-win LCIDToLocaleName (_fun _uint32 _bytes _int _uint32 -> _int))

;; LCTYPE
(define LOCALE_SDECIMAL #x0E)
(define LOCALE_STHOUSAND #x0F)
(define LOCALE_SSHORTDATE #x1F)
(define LOCALE_SLONGDATE #x20)
(define LOCALE_SNAME #x5C)
(define LOCALE_IFIRSTDAYOFWEEK #x100C)

(define size 160)   ; characters; a locale name has at most 85 and a date picture 80

;; The text a call wrote, its length counting the NUL.
(define (wide-result who call)
  (define buffer (make-bytes (* 2 size)))
  (define n (call buffer size))
  (when (zero? n)
    (raise (exn:fail (format "locale: ~a failed" who) (current-continuation-marks))))
  (utf16le->string (subbytes buffer 0 (* 2 (sub1 n)))))

;; NULL is the user's default locale (LOCALE_NAME_USER_DEFAULT)
(define (user-info type)
  (wide-result 'GetLocaleInfoEx (lambda (buffer n) (GetLocaleInfoEx #f type buffer n))))

(define (read-preferences)
  (define name (user-info LOCALE_SNAME))
  (define language
    (wide-result 'LCIDToLocaleName
                 (lambda (buffer n) (LCIDToLocaleName (GetUserDefaultUILanguage) buffer n 0))))
  (locale-preferences
   name name language
   (user-info LOCALE_SDECIMAL)
   (user-info LOCALE_STHOUSAND)
   ;; Windows has a short and a long date to change; medium and full stay the locale's own
   (hash 'short (windows-date-pattern (user-info LOCALE_SSHORTDATE))
         'long (windows-date-pattern (user-info LOCALE_SLONGDATE)))
   ;; Windows counts from Monday = 0
   (modulo (add1 (string->number (user-info LOCALE_IFIRSTDAYOFWEEK))) 7)))

(define (windows-locale-backend)
  (unless (and GetLocaleInfoEx GetUserDefaultUILanguage LCIDToLocaleName)
    (raise (exn:fail:unsupported "locale: kernel32 is not available" (current-continuation-marks))))
  (make-locale-backend #:name 'windows #:preferences read-preferences))
