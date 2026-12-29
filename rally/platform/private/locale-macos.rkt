#lang racket/base
;; What the person chose on macOS (System Settings, Language & Region), from Foundation: NSLocale for
;; the region and the separators, NSDateFormatter for the date patterns, NSCalendar for the week.
;; Each of them answers with the person's changes in place.
;; Pools: see spelling-macos.rkt.
(require racket/dict
         ffi/unsafe ffi/unsafe/objc ffi/unsafe/nsstring ffi/unsafe/nsalloc
         "../locale.rkt")
(provide macos-locale-backend)

(define foundation
  (ffi-lib "/System/Library/Frameworks/Foundation.framework/Foundation" #:fail (lambda () #f)))
(import-class NSLocale NSDateFormatter NSCalendar)

(define (macos-locale-backend)
  (unless foundation
    (raise (exn:fail:unsupported "locale: Foundation is not available" (current-continuation-marks))))
  (make-locale-backend #:name 'macos #:preferences recent-preferences))

;; Reading them takes some 0.4 ms, twenty times as long as formatting a number, and a grid formats
;; hundreds at once. So what was read holds for a second.
(define holds-for 1000.0)
(define last #f)                        ; (cons when-read preferences)

(define (recent-preferences)
  (define now (current-inexact-monotonic-milliseconds))
  (define seen last)
  (cond [(and seen (< (- now (car seen)) holds-for)) (cdr seen)]
        [else
         (define read (call-with-autorelease read-preferences))
         (set! last (cons now read))
         read]))

;; NSDateFormatterStyle
(define styles '((short . 1) (medium . 2) (long . 3) (full . 4)))

(define (read-preferences)
  (define locale (tell NSLocale currentLocale))
  (define id (tell #:type _NSString locale localeIdentifier))
  (define languages (tell NSLocale preferredLanguages))
  (define language
    (if (positive? (tell #:type _ulong languages count))
        (tell #:type _NSString languages objectAtIndex: #:type _ulong 0)
        id))
  (define formatter (tell (tell (tell NSDateFormatter alloc) init) autorelease))
  (tellv formatter setTimeStyle: #:type _ulong 0)
  (define patterns
    (for/hash ([(style number) (in-dict styles)])
      (tellv formatter setDateStyle: #:type _ulong number)
      (values style (tell #:type _NSString formatter dateFormat))))
  (locale-preferences
   id id language
   (tell #:type _NSString locale decimalSeparator)
   (tell #:type _NSString locale groupingSeparator)
   patterns
   ;; NSCalendar counts from Sunday = 1
   (sub1 (tell #:type _ulong (tell NSCalendar currentCalendar) firstWeekday))))
