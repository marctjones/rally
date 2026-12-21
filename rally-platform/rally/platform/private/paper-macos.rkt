#lang racket/base
;; Paper size on macOS: the current locale's region (System Settings > General > Language & Region),
;; through CoreFoundation, so no AppKit and no print system is loaded. The region's country decides
;; by CLDR's list; a locale with no country falls back on its measurement system ("U.S." is Letter).
(require (rename-in racket/contract/base [-> c->]) ffi/unsafe "../paper.rkt")
(provide (contract-out [macos-paper-backend (c-> paper-backend?)]))

(define cf (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation" #:fail (lambda () #f)))
(define-syntax-rule (define-cf name type)
  (define name (and cf (get-ffi-obj (symbol->string 'name) cf type (lambda () #f)))))
(define-cf CFLocaleCopyCurrent (_fun -> _pointer))
(define-cf CFLocaleGetValue (_fun _pointer _pointer -> _pointer))
(define-cf CFStringGetCString (_fun _pointer _bytes _long _uint32 -> _stdbool))
(define-cf CFRelease (_fun _pointer -> _void))
(define-cf CFGetTypeID (_fun _pointer -> _ulong))
(define-cf CFStringGetTypeID (_fun -> _ulong))
(define (cf-constant name) (and cf (get-ffi-obj name cf _pointer (lambda () #f))))
(define kCFStringEncodingUTF8 #x08000100)

(define (cf-string->string s)
  (and s (= (CFGetTypeID s) (CFStringGetTypeID))
       (let ([buf (make-bytes 256 0)])
         (and (CFStringGetCString s buf 256 kCFStringEncodingUTF8)
              (bytes->string/utf-8 (car (regexp-match #rx#"^[^\0]*" buf)) #\?)))))

(define (locale-value key-name)
  (define key (cf-constant key-name))
  (and key CFLocaleCopyCurrent
       (let ([loc (CFLocaleCopyCurrent)])
         (begin0 (cf-string->string (CFLocaleGetValue loc key)) (CFRelease loc)))))

(define (macos-paper-size)
  (define country (locale-value "kCFLocaleCountryCode"))
  (cond
    [country (country-paper-size country)]
    [(equal? (locale-value "kCFLocaleMeasurementSystem") "U.S.") paper-letter]
    [else paper-a4]))

(define (macos-paper-backend)
  (make-paper-backend #:name 'macos #:default-paper-size macos-paper-size))
