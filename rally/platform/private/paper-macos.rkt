#lang racket/base
;; Paper size on macOS. First the print system's default (System Settings > Printers & Scanners > Default paper size), from
;; PrintCore, which is what a print panel starts with; it is C and loads no AppKit. Without it, the current locale's region
;; (System Settings > General > Language & Region), through CoreFoundation. The region's country decides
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

;; ---- PrintCore ------------------------------------------------------------------------------
(define print-core (ffi-lib "/System/Library/Frameworks/ApplicationServices.framework/ApplicationServices" #:fail (lambda () #f)))
(define-syntax-rule (define-pm name type)
  (define name (and print-core (get-ffi-obj (symbol->string 'name) print-core type (lambda () #f)))))
(define-cstruct _PMRect ([top _double] [left _double] [bottom _double] [right _double]))
;; each answers an OSStatus, 0 for done
(define-pm PMCreateSession (_fun (out : (_ptr o _pointer)) -> (status : _int32) -> (and (zero? status) out)))
(define-pm PMCreatePageFormat (_fun (out : (_ptr o _pointer)) -> (status : _int32) -> (and (zero? status) out)))
(define-pm PMSessionDefaultPageFormat (_fun _pointer _pointer -> _int32))
(define-pm PMGetUnadjustedPaperRect (_fun _pointer (out : (_ptr o _PMRect)) -> (status : _int32) -> (and (zero? status) out)))
(define-pm PMRelease (_fun _pointer -> _int32))

(define (print-system-size)
  (define session (and PMCreateSession PMCreatePageFormat PMSessionDefaultPageFormat PMGetUnadjustedPaperRect PMRelease (PMCreateSession)))
  (define page (and session (PMCreatePageFormat)))
  (define paper (and page (zero? (PMSessionDefaultPageFormat session page)) (PMGetUnadjustedPaperRect page)))
  (define-values (w h)
    (if paper (values (- (PMRect-right paper) (PMRect-left paper)) (- (PMRect-bottom paper) (PMRect-top paper))) (values 0 0)))
  (when page (PMRelease page))
  (when session (PMRelease session))
  (and (positive? w) (positive? h) (paper-size-from-points w h)))

(define (macos-paper-size) (or (print-system-size) (region-paper-size)))
(define (region-paper-size)
  (define country (locale-value "kCFLocaleCountryCode"))
  (cond
    [country (country-paper-size country)]
    [(equal? (locale-value "kCFLocaleMeasurementSystem") "U.S.") paper-letter]
    [else paper-a4]))

(define (macos-paper-backend)
  (make-paper-backend #:name 'macos #:default-paper-size macos-paper-size))
