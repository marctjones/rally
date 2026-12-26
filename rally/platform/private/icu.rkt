#lang racket/base
;; The part of ICU's C interface that rally/platform/locale uses. All three systems ship ICU:
;;
;;   macOS    /usr/lib/libicucore.dylib, names as ICU writes them
;;   Windows  icu.dll (Windows 10 1903 and later), names as ICU writes them
;;   Linux    libicui18n.so.N and libicuuc.so.N, names ending in _N (a distribution may leave the
;;            ending off)
;;
;; A locale is given as a BCP 47 tag ("de-DE") or an ICU id ("de_DE@calendar=gregorian"). Each call
;; opens what it needs and closes it, so calls from several threads share nothing.
(require (rename-in racket/contract/base [-> c->])
         ffi/unsafe racket/promise
         "os.rkt" "utf16.rkt")
(provide (contract-out
          [icu-format-number (c-> string? string?
                                  #:decimals (or/c #f exact-nonnegative-integer?) #:grouping? any/c
                                  #:decimal (or/c #f string?) #:group (or/c #f string?)
                                  string?)]
          [icu-number-symbols (c-> string? #:decimal (or/c #f string?) #:group (or/c #f string?)
                                   (values string? string? string? string?
                                           exact-positive-integer? exact-positive-integer?))]
          [icu-format-date (c-> string? flonum? (or/c 'short 'medium 'long 'full) (or/c #f string?)
                                string?)]
          [icu-format-time (c-> string? flonum? (or/c 'short 'medium 'long 'full) (or/c #f string?)
                                string?)]
          [icu-plural-category (c-> string? flonum? (or/c 'zero 'one 'two 'few 'many 'other))]
          [icu-first-day-of-week (c-> string? (integer-in 0 6))]))

;; ---- the libraries --------------------------------------------------------------------------

(define (unsupported what)
  (raise (exn:fail:unsupported (format "locale: ~a" what) (current-continuation-marks))))

;; -> (values common-library formatting-library name-suffix), one library where the system has one
(define libraries
  (delay/sync
   (define (one path)
     (define lib (ffi-lib path #:fail (lambda () #f)))
     (unless lib (unsupported (format "the system's ICU, ~a, is not there" path)))
     (list lib lib ""))
   (case (platform-os)
     [(macos) (one "libicucore")]
     [(windows) (one "icu.dll")]
     [else
      (or (for*/or ([version (in-range 99 49 -1)])
            (define v (number->string version))
            (define common (ffi-lib "libicuuc" (list v) #:fail (lambda () #f)))
            (define formatting (and common (ffi-lib "libicui18n" (list v) #:fail (lambda () #f))))
            (and formatting
                 (list common formatting
                       (if (get-ffi-obj (format "unum_open_~a" v) formatting _pointer
                                        (lambda () #f))
                           (format "_~a" v)
                           ""))))
          (unsupported "ICU (libicuuc and libicui18n) is not installed"))])))

(define (icu-function which name type)
  (define found (force libraries))
  (get-ffi-obj (string-append name (caddr found))
               (if (eq? which 'common) (car found) (cadr found))
               type))

(define-syntax-rule (define-icu id which name type)
  (define id (let ([p (delay/sync (icu-function 'which name type))]) (lambda () (force p)))))

;; A UErrorCode goes in as 0 and comes out positive on failure (negative values are warnings).
(define-syntax-rule (_icu argument ... -> result)
  (_fun argument ... (status : (_ptr io _int32) = 0) -> (r : result) -> (values r status)))

(define (check who status)
  (when (> status 0)
    (raise (exn:fail (format "locale: ICU's ~a failed (UErrorCode ~a)" who status)
                     (current-continuation-marks)))))

(define buffer-overflow 15)

;; The text a call writes into a UTF-16 buffer: (call buffer units) -> (values length status),
;; asked again with a buffer of that length when the first was short.
(define (read-text who call)
  (let loop ([units 128])
    (define buffer (make-bytes (* 2 units)))
    (define-values (length status) (call buffer units))
    (cond [(= status buffer-overflow) (loop (add1 length))]
          [else (check who status)
                (utf16le->string (subbytes buffer 0 (* 2 length)))])))

(define (utf16 s) (string->utf16le s))
(define (units bs) (quotient (bytes-length bs) 2))

;; ---- locale ids -----------------------------------------------------------------------------

(define-icu uloc-for-language-tag common "uloc_forLanguageTag"
  (_icu _string _bytes _int32 _pointer -> _int32))

(define (icu-id locale)
  (cond
    [(regexp-match? #rx"[_@]" locale) locale]
    [else
     (define buffer (make-bytes 200 0))
     (define-values (length status)
       ((uloc-for-language-tag) locale buffer (bytes-length buffer) #f))
     (check 'uloc_forLanguageTag status)
     (bytes->string/utf-8 (subbytes buffer 0 length))]))

;; ---- numbers --------------------------------------------------------------------------------

(define-icu unum-open formatting "unum_open"
  (_icu _int _pointer _int32 _string _pointer -> _pointer))
(define-icu unum-close formatting "unum_close" (_fun _pointer -> _void))
(define-icu unum-set-attribute formatting "unum_setAttribute" (_fun _pointer _int _int32 -> _void))
(define-icu unum-get-attribute formatting "unum_getAttribute" (_fun _pointer _int -> _int32))
(define-icu unum-set-symbol formatting "unum_setSymbol"
  (_icu _pointer _int _bytes _int32 -> _void))
(define-icu unum-get-symbol formatting "unum_getSymbol"
  (_icu _pointer _int _bytes _int32 -> _int32))
(define-icu unum-format-decimal formatting "unum_formatDecimal"
  (_icu _pointer _bytes _int32 _bytes _int32 _pointer -> _int32))

;; UNumberFormatStyle, UNumberFormatAttribute, UNumberFormatSymbol
(define UNUM_DECIMAL 1)
(define UNUM_GROUPING_USED 1)
(define UNUM_MAX_FRACTION_DIGITS 6)
(define UNUM_MIN_FRACTION_DIGITS 7)
(define UNUM_GROUPING_SIZE 10)
(define UNUM_SECONDARY_GROUPING_SIZE 15)
(define UNUM_DECIMAL_SEPARATOR_SYMBOL 0)
(define UNUM_GROUPING_SEPARATOR_SYMBOL 1)
(define UNUM_ZERO_DIGIT_SYMBOL 4)
(define UNUM_MINUS_SIGN_SYMBOL 6)

;; A decimal formatter of the locale, with the person's separators, for as long as proc runs.
(define (call-with-number-format locale decimal group proc)
  (define-values (format status) ((unum-open) UNUM_DECIMAL #f 0 (icu-id locale) #f))
  (check 'unum_open status)
  (dynamic-wind
   void
   (lambda ()
     (for ([symbol (list UNUM_DECIMAL_SEPARATOR_SYMBOL UNUM_GROUPING_SEPARATOR_SYMBOL)]
           [chosen (list decimal group)]
           #:when chosen)
       (define bs (utf16 chosen))
       (define-values (_ status) ((unum-set-symbol) format symbol bs (units bs)))
       (check 'unum_setSymbol status))
     (proc format))
   (lambda () ((unum-close) format))))

(define (icu-format-number locale number #:decimals decimals #:grouping? grouping?
                           #:decimal decimal #:group group)
  (call-with-number-format
   locale decimal group
   (lambda (format)
     (unless grouping? ((unum-set-attribute) format UNUM_GROUPING_USED 0))
     (when decimals
       ;; the maximum first: ICU raises it to a larger minimum, but lowers the minimum to it
       ((unum-set-attribute) format UNUM_MAX_FRACTION_DIGITS decimals)
       ((unum-set-attribute) format UNUM_MIN_FRACTION_DIGITS decimals))
     (define bytes (string->bytes/utf-8 number))
     (read-text 'unum_formatDecimal
                (lambda (buffer size)
                  ((unum-format-decimal) format bytes (bytes-length bytes) buffer size #f))))))

;; The separators, the minus sign, the zero and the two group sizes, as parse-number needs them.
(define (icu-number-symbols locale #:decimal decimal #:group group)
  (call-with-number-format
   locale decimal group
   (lambda (format)
     (define (symbol which)
       (read-text 'unum_getSymbol
                  (lambda (buffer size) ((unum-get-symbol) format which buffer size))))
     (define primary
       (let ([n ((unum-get-attribute) format UNUM_GROUPING_SIZE)]) (if (positive? n) n 3)))
     (define secondary
       (let ([n ((unum-get-attribute) format UNUM_SECONDARY_GROUPING_SIZE)])
         (if (positive? n) n primary)))
     (values (symbol UNUM_DECIMAL_SEPARATOR_SYMBOL) (symbol UNUM_GROUPING_SEPARATOR_SYMBOL)
             (symbol UNUM_MINUS_SIGN_SYMBOL) (symbol UNUM_ZERO_DIGIT_SYMBOL)
             primary secondary))))

;; ---- dates ----------------------------------------------------------------------------------

(define-icu udat-open formatting "udat_open"
  (_icu _int _int _string _bytes _int32 _bytes _int32 -> _pointer))
(define-icu udat-close formatting "udat_close" (_fun _pointer -> _void))
(define-icu udat-format formatting "udat_format"
  (_icu _pointer _double _bytes _int32 _pointer -> _int32))

(define UDAT_PATTERN -2)
(define UDAT_NONE -1)
(define (udat-style style) (case style [(full) 0] [(long) 1] [(medium) 2] [(short) 3]))

(define utc (utf16 "UTC"))

(define (icu-format-date locale milliseconds style pattern)
  (define bs (and pattern (utf16 pattern)))
  (define-values (format status)
    ((udat-open) (if bs UDAT_PATTERN UDAT_NONE) (if bs UDAT_PATTERN (udat-style style))
                 (icu-id locale) utc (units utc) bs (if bs (units bs) 0)))
  (check 'udat_open status)
  (dynamic-wind
   void
   (lambda ()
     (read-text 'udat_format
                (lambda (buffer size) ((udat-format) format milliseconds buffer size #f))))
   (lambda () ((udat-close) format))))

;; The time of milliseconds, without the day: the date style is none, the time style is style.
(define (icu-format-time locale milliseconds style pattern)
  (define bs (and pattern (utf16 pattern)))
  (define-values (format status)
    ((udat-open) (if bs UDAT_PATTERN (udat-style style)) (if bs UDAT_PATTERN UDAT_NONE)
                 (icu-id locale) utc (units utc) bs (if bs (units bs) 0)))
  (check 'udat_open status)
  (dynamic-wind
   void
   (lambda ()
     (read-text 'udat_format
                (lambda (buffer size) ((udat-format) format milliseconds buffer size #f))))
   (lambda () ((udat-close) format))))

(define-icu ucal-open formatting "ucal_open" (_icu _bytes _int32 _string _int -> _pointer))
(define-icu ucal-close formatting "ucal_close" (_fun _pointer -> _void))
(define-icu ucal-get-attribute formatting "ucal_getAttribute" (_fun _pointer _int -> _int32))

(define UCAL_FIRST_DAY_OF_WEEK 1)

;; ICU counts from Sunday = 1; Racket's date-week-day from Sunday = 0.
(define (icu-first-day-of-week locale)
  (define-values (calendar status) ((ucal-open) utc (units utc) (icu-id locale) 0))
  (check 'ucal_open status)
  (begin0 (sub1 ((ucal-get-attribute) calendar UCAL_FIRST_DAY_OF_WEEK))
    ((ucal-close) calendar)))

;; ---- plurals --------------------------------------------------------------------------------

(define-icu uplrules-open formatting "uplrules_open" (_icu _string -> _pointer))
(define-icu uplrules-close formatting "uplrules_close" (_fun _pointer -> _void))
(define-icu uplrules-select formatting "uplrules_select"
  (_icu _pointer _double _bytes _int32 -> _int32))

(define (icu-plural-category locale n)
  (define-values (rules status) ((uplrules-open) (icu-id locale)))
  (check 'uplrules_open status)
  (dynamic-wind
   void
   (lambda ()
     (string->symbol
      (read-text 'uplrules_select
                 (lambda (buffer size) ((uplrules-select) rules n buffer size)))))
   (lambda () ((uplrules-close) rules))))
