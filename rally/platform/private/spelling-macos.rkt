#lang racket/base
;; The spelling backend for macOS: NSSpellChecker, the checker every Cocoa text view uses, with the
;; words the user taught it. It needs AppKit loaded, not a running NSApplication. It counts in
;; UTF-16 units; ranges are converted to string positions here. Learning and forgetting words go to
;; the user's one dictionary, whatever the language. It is given the text's words alone, so that they are split as on
;; every system (check-words).
(require (rename-in racket/contract/base [-> c->])
         ffi/unsafe ffi/unsafe/objc ffi/unsafe/nsstring
         "../spelling.rkt" "spelling-words.rkt")
(provide (contract-out [macos-spelling-backend (c-> spelling-backend?)]))

(define appkit (ffi-lib "/System/Library/Frameworks/AppKit.framework/AppKit" #:fail (lambda () #f)))
(import-class NSSpellChecker NSAutoreleasePool NSLocale)

(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define NSNotFound #x7FFFFFFFFFFFFFFF)

(define (macos-spelling-backend)
  (unless appkit
    (raise (exn:fail:unsupported "spelling: AppKit is not available" (current-continuation-marks))))
  (make-spelling-backend #:name 'macos
                         #:check check
                         #:languages (lambda () (with-pool (lambda () (map language->hyphen (available)))))
                         #:learn! (lambda (w lang) (with-pool (lambda () (tell (checker) learnWord: #:type _NSString w))))
                         #:forget! (lambda (w lang) (with-pool (lambda () (tell (checker) unlearnWord: #:type _NSString w))))))

(define (with-pool thunk)
  (define pool (tell (tell NSAutoreleasePool alloc) init))
  (dynamic-wind void thunk (lambda () (tell pool drain))))

(define (checker) (tell NSSpellChecker sharedSpellChecker))

(define (strings-of array)
  (for/list ([i (in-range (tell #:type _ulong array count))])
    (tell #:type _NSString array objectAtIndex: #:type _ulong i)))

(define (available) (strings-of (tell (checker) availableLanguages)))

;; macOS names English "en" and lists regions only where they differ: "en-US" -> "en" if need be.
;; #f used to give checkSpellingOfString: a nil language, for "the user's current language". With "Automatic by
;; Language" that is no one language, and a word passes when any of them has it (rally #528). The first of
;; NSLocale's preferredLanguages is a language of its own.
(define (mac-language lang)
  (and lang
       (let ([tag (language->underscore lang)] [have (available)])
         (cond
           [(member tag have) tag]
           [(member (car (regexp-split #rx"_" tag)) have) (car (regexp-split #rx"_" tag))]
           [else (raise (exn:fail:unsupported (format "spelling: no dictionary for ~a" lang)
                                              (current-continuation-marks)))]))))
(define (preferred-language)
  (define languages (tell NSLocale preferredLanguages))
  (and (positive? (tell #:type _ulong languages count))
       (tell #:type _NSString languages objectAtIndex: #:type _ulong 0)))
;; The language a check uses: the one named, or for #f the user's first preferred, as a dictionary the Mac has.
(define (language-for-check lang)
  (cond
    [lang (mac-language lang)]
    [else
     (define pref (preferred-language))
     (define have (available))
     (cond
       [(not pref) (and (pair? have) (car have))]
       [else
        (define tag (language->underscore pref))
        (cond [(member tag have) tag]
              [(member (car (regexp-split #rx"_" tag)) have) (car (regexp-split #rx"_" tag))]
              [(pair? have) (car have)]
              [else #f])])]))

;; utf16->char: a vector from each UTF-16 index (and the end) to its string position
(define (utf16-index text)
  (define units (for/sum ([c (in-string text)]) (if (>= (char->integer c) #x10000) 2 1)))
  (define v (make-vector (add1 units) (string-length text)))
  (for/fold ([u 0]) ([c (in-string text)] [i (in-naturals)])
    (vector-set! v u i)
    (if (>= (char->integer c) #x10000) (begin (vector-set! v (add1 u) i) (+ u 2)) (add1 u)))
  v)

(define (check text lang)
  (for/list ([m (in-list (check-words text (lambda (words) (check-text words lang))))]) (apply misspelling m)))
(define (check-text text lang)
  (with-pool
   (lambda ()
     (define sc (checker))
     (define language (language-for-check lang))
     (define ns-language (and language (cast language _NSString _id)))
     (define index (utf16-index text))
     (define units (sub1 (vector-length index)))
     (let loop ([start 0] [acc '()])
       (define r (if (>= start units)
                     (make-NSRange NSNotFound 0)
                     (tell #:type _NSRange sc checkSpellingOfString: #:type _NSString text
                           startingAt: #:type _long start
                           language: #:type _id ns-language
                           wrap: #:type _BOOL #f
                           inSpellDocumentWithTag: #:type _long 0
                           wordCount: #:type _pointer #f)))
       (define loc (NSRange-location r))
       (define len (NSRange-length r))
       (cond
         [(or (>= loc NSNotFound) (zero? len) (> (+ loc len) units)) (void/reference-sink language) (reverse acc)]
         [else
          (define guesses
            (let ([a (tell sc guessesForWordRange: #:type _NSRange r
                           inString: #:type _NSString text
                           language: #:type _id ns-language
                           inSpellDocumentWithTag: #:type _long 0)])
              (if a (strings-of a) '())))
          (void/reference-sink language)          ; keeps ns-language's string alive
          (loop (+ loc len)
                (cons (list (vector-ref index loc) (vector-ref index (+ loc len)) guesses) acc))])))))
