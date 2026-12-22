#lang racket/base
;; The spelling backend for Windows: the Spell Checking API (ISpellCheckerFactory, ISpellChecker;
;; Windows 8 and later), the checker Windows' own text controls use, with the user's added words.
;; COM through raw vtables. It counts in UTF-16 units; ranges are converted to string positions
;; here. It is given the text's words alone, so that they are split as on every system (check-words). What it reports as a
;; word to delete, a repeated one, is left out: spelling.rkt finds those, the same on every system.
(require (rename-in racket/contract/base [-> c->])
         ffi/unsafe
         "../spelling.rkt" "spelling-words.rkt" "utf16.rkt")
(provide (contract-out [windows-spelling-backend (c-> spelling-backend?)]))

(define windows? (eq? (system-type) 'windows))
(define ole32 (and windows? (ffi-lib "ole32.dll")))
(define kernel32 (and windows? (ffi-lib "kernel32.dll")))
(define-syntax-rule (define-win name lib type)
  (define name (and lib (get-ffi-obj (symbol->string 'name) lib type (lambda () #f)))))

(define-win CoInitializeEx ole32 (_fun _pointer _uint32 -> _int32))
(define-win CoCreateInstance ole32
  (_fun _bytes _pointer _uint32 _bytes (out : (_ptr o _pointer)) -> (hr : _int32) -> (values hr out)))
(define-win CoTaskMemFree ole32 (_fun _pointer -> _void))
(define-win GetUserDefaultLocaleName kernel32 (_fun _pointer _int -> _int))

(define COINIT_APARTMENTTHREADED 2)
(define CLSCTX_INPROC_SERVER 1)
(define S_OK 0)

;; "{7AB36653-1796-484B-BDFA-E74F1DB7C1DC}" as the 16 bytes of a GUID
(define (guid s)
  (define hex (regexp-replace* #rx"[{}-]" s ""))
  (define (field from to) (string->number (substring hex from to) 16))
  (bytes-append (integer->integer-bytes (field 0 8) 4 #f #f)
                (integer->integer-bytes (field 8 12) 2 #f #f)
                (integer->integer-bytes (field 12 16) 2 #f #f)
                (apply bytes (for/list ([i (in-range 16 32 2)]) (field i (+ i 2))))))

(define CLSID_SpellCheckerFactory (guid "7AB36653-1796-484B-BDFA-E74F1DB7C1DC"))
(define IID_ISpellCheckerFactory (guid "8E018A9D-2415-4677-BF08-794EA61F94BB"))
(define IID_ISpellChecker2 (guid "E7ED1C71-87F7-4378-A840-C9200DACEE47"))

;; ---- raw COM --------------------------------------------------------------------------------

;; The method at vtable slot i of a COM object, as a procedure of the given type (object first).
(define (method obj i type) (cast (ptr-ref (ptr-ref obj _pointer) _pointer i) _pointer type))
(define (release! obj) (when obj ((method obj 2 (_fun _pointer -> _uint32)) obj)) (void))

(define (check-hr who hr)
  (unless (>= hr 0)
    (raise (exn:fail (format "spelling: ~a failed (HRESULT #x~a)" who
                             (number->string (bitwise-and hr #xFFFFFFFF) 16))
                     (current-continuation-marks)))))

(define (call-with-wide s proc)
  (define p (utf16-pointer s))
  (dynamic-wind void (lambda () (proc p)) (lambda () (free p))))

;; A NUL-terminated UTF-16 string at p, which COM allocated: read, then freed.
(define (take-wide! p)
  (define units (let loop ([i 0]) (if (zero? (ptr-ref p _uint16 i)) i (loop (add1 i)))))
  (define bs (make-bytes (* 2 units)))
  (memcpy bs p (* 2 units))
  (CoTaskMemFree p)
  (utf16le->string bs))

;; Every string of an IEnumString, which is released after.
(define (enum-strings e)
  (define next (method e 3 (_fun _pointer _uint32 (s : (_ptr o _pointer)) (_ptr o _uint32)
                                 -> (hr : _int32) -> (values hr s))))
  (begin0
    (let loop ([acc '()])
      (define-values (hr s) (next e 1))
      (if (and (= hr S_OK) s) (loop (cons (take-wide! s) acc)) (reverse acc)))
    (release! e)))

;; ---- the checker ----------------------------------------------------------------------------

(define factory #f)                       ; one for the process, made on first use
(define checkers (make-hash))            ; language tag -> ISpellChecker

(define (the-factory)
  (CoInitializeEx #f COINIT_APARTMENTTHREADED)   ; S_FALSE or RPC_E_CHANGED_MODE: COM is usable anyway
  (unless factory
    (define-values (hr f) (CoCreateInstance CLSID_SpellCheckerFactory #f CLSCTX_INPROC_SERVER IID_ISpellCheckerFactory))
    (check-hr "CoCreateInstance(SpellCheckerFactory)" hr)
    (set! factory f))
  factory)

(define (user-language)
  (define buf (malloc 170 'raw))         ; LOCALE_NAME_MAX_LENGTH wide characters
  (define n (GetUserDefaultLocaleName buf 85))
  (define bs (make-bytes (* 2 (max 0 (sub1 n)))))
  (memcpy bs buf (bytes-length bs))
  (free buf)
  (if (> n 1) (utf16le->string bs) "en-US"))

(define (checker-for lang)
  (define tag (language->hyphen (or lang (user-language))))
  (hash-ref! checkers tag
             (lambda ()
               (define f (the-factory))
               (define supported?
                 (call-with-wide tag
                   (lambda (w)
                     ((method f 4 (_fun _pointer _pointer (b : (_ptr o _int)) -> (hr : _int32) -> (and (>= hr 0) (not (zero? b)))))
                      f w))))
               (unless supported?
                 (raise (exn:fail:unsupported (format "spelling: no dictionary for ~a" tag) (current-continuation-marks))))
               (call-with-wide tag
                 (lambda (w)
                   (define-values (hr c)
                     ((method f 5 (_fun _pointer _pointer (c : (_ptr o _pointer)) -> (hr : _int32) -> (values hr c)))
                      f w))
                   (check-hr "CreateSpellChecker" hr)
                   c)))))

(define (suggest c word)
  (call-with-wide word
    (lambda (w)
      (define-values (hr e)
        ((method c 5 (_fun _pointer _pointer (e : (_ptr o _pointer)) -> (hr : _int32) -> (values hr e))) c w))
      (if (and (>= hr 0) e) (enum-strings e) '()))))

;; utf16->char: a vector from each UTF-16 index (and the end) to its string position
(define (utf16-index text)
  (define units (for/sum ([c (in-string text)]) (if (>= (char->integer c) #x10000) 2 1)))
  (define v (make-vector (add1 units) (string-length text)))
  (for/fold ([u 0]) ([c (in-string text)] [i (in-naturals)])
    (vector-set! v u i)
    (if (>= (char->integer c) #x10000) (begin (vector-set! v (add1 u) i) (+ u 2)) (add1 u)))
  v)

(define ulong-getter (_fun _pointer (v : (_ptr o _uint32)) -> (hr : _int32) -> v))

(define (check text lang)
  (for/list ([m (in-list (check-words text (lambda (words) (check-nonempty words lang))))]) (apply misspelling m)))
;; -> a list of (list start end suggestions). Check refuses an empty string (E_INVALIDARG).

(define (check-nonempty text lang)
  (define c (checker-for lang))
  (define index (utf16-index text))
  (define units (sub1 (vector-length index)))
  (call-with-wide text
    (lambda (w)
      (define-values (hr errors)
        ((method c 4 (_fun _pointer _pointer (e : (_ptr o _pointer)) -> (hr : _int32) -> (values hr e))) c w))
      (check-hr "ISpellChecker::Check" hr)
      (define next (method errors 3 (_fun _pointer (e : (_ptr o _pointer)) -> (hr : _int32) -> (values hr e))))
      (begin0
        (let loop ([acc '()])
          (define-values (hr err) (next errors))
          (cond
            [(not (and (= hr S_OK) err)) (reverse acc)]
            [else
             (define start ((method err 3 ulong-getter) err))
             (define len ((method err 4 ulong-getter) err))
             (define action ((method err 5 ulong-getter) err))
             (define end (min units (+ start len)))
             (define word (substring text (vector-ref index start) (vector-ref index end)))
             (define m
               (case action
                 [(1) (list (vector-ref index start) (vector-ref index end) (suggest c word))]   ; get suggestions
                 [(2) (define-values (rhr r)                                                       ; replace
                        ((method err 6 (_fun _pointer (r : (_ptr o _pointer)) -> (hr : _int32) -> (values hr r))) err))
                      (list (vector-ref index start) (vector-ref index end)
                            (if (and (>= rhr 0) r) (list (take-wide! r)) '()))]
                 [else #f]))                                                                       ; delete: a repeated word
             (release! err)
             (loop (if m (cons m acc) acc))]))
        (release! errors)))))

(define (languages)
  (define f (the-factory))
  (define-values (hr e)
    ((method f 3 (_fun _pointer (e : (_ptr o _pointer)) -> (hr : _int32) -> (values hr e))) f))
  (check-hr "get_SupportedLanguages" hr)
  (enum-strings e))

(define (learn! word lang)
  (define c (checker-for lang))
  (call-with-wide (plain-apostrophes word)
    (lambda (w) (check-hr "ISpellChecker::Add" ((method c 6 (_fun _pointer _pointer -> _int32)) c w))))
  (await-dictionary word lang #t))

;; Add and Remove reach the checker only when the spelling service has reloaded the user dictionary,
;; which it signals with SpellCheckerChanged. Until that event is handled here (tech-debt, rally #112),
;; wait at most two seconds for the checker to agree, yielding to other Racket threads.
(define (await-dictionary word lang known?)
  (define deadline (+ (current-inexact-milliseconds) 2000))
  (let loop ()
    (define accepted? (null? (check-nonempty word lang)))
    (unless (or (eq? accepted? known?) (> (current-inexact-milliseconds) deadline))
      (sleep 0.05)
      (loop))))

;; Remove is on ISpellChecker2 (Windows 10 and later), slot 17 after ISpellChecker's fourteen methods.
(define (forget! word lang)
  (define c (checker-for lang))
  (define-values (hr c2)
    ((method c 0 (_fun _pointer _bytes (o : (_ptr o _pointer)) -> (hr : _int32) -> (values hr o))) c IID_ISpellChecker2))
  (unless (and (>= hr 0) c2)
    (raise (exn:fail:unsupported "forget-word!: this Windows has no ISpellChecker2 (Windows 10 or later)"
                                 (current-continuation-marks))))
  (call-with-wide (plain-apostrophes word)
    (lambda (w) (check-hr "ISpellChecker2::Remove" ((method c2 17 (_fun _pointer _pointer -> _int32)) c2 w))))
  (release! c2)
  (await-dictionary word lang #f))

(define (windows-spelling-backend)
  (unless windows?
    (raise (exn:fail:unsupported "spelling: the Windows backend runs only on Windows" (current-continuation-marks))))
  (make-spelling-backend #:name 'windows #:check check #:languages languages #:learn! learn! #:forget! forget!))
