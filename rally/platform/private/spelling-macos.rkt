#lang racket/base
;; The spelling backend for macOS: NSSpellChecker, the checker every Cocoa text view uses, with the
;; words the user taught it. It needs AppKit loaded, not a running NSApplication. It counts in
;; UTF-16 units; ranges are converted to string positions here. Learning and forgetting words go to
;; the user's one dictionary, whatever the language. It is given the text's words alone, so that they are split as on
;; every system (check-words).
;;
;; Autorelease pools are a stack of the OS thread's, which all of Racket's threads share. One that is open while another thread
;; opens its own and outlives it is closed from under it, and macOS ends the program (#664). So a pool here is with-autorelease's, which lets
;; no other thread run. What it holds is short, one word with its suggestions, so that others may
;; run between the words of a long text, and only Racket values leave it.
(require ffi/unsafe ffi/unsafe/objc ffi/unsafe/nsstring ffi/unsafe/nsalloc
         "../spelling.rkt" "spelling-words.rkt")
(provide macos-spelling-backend)

(define appkit (ffi-lib "/System/Library/Frameworks/AppKit.framework/AppKit" #:fail (lambda () #f)))
(import-class NSSpellChecker NSLocale)

(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define NSNotFound #x7FFFFFFFFFFFFFFF)

(define (macos-spelling-backend)
  (unless appkit
    (raise (exn:fail:unsupported "spelling: AppKit is not available" (current-continuation-marks))))
  (make-spelling-backend #:name 'macos
                         #:check check
                         #:languages (lambda () (map language->hyphen (available)))
                         #:learn! (lambda (w lang) (with-autorelease (tellv (checker) learnWord: #:type _NSString w)))
                         #:forget! (lambda (w lang) (with-autorelease (tellv (checker) unlearnWord: #:type _NSString w)))))

(define (checker) (tell NSSpellChecker sharedSpellChecker))

(define (strings-of array)
  (for/list ([i (in-range (tell #:type _ulong array count))])
    (tell #:type _NSString array objectAtIndex: #:type _ulong i)))

(define (available) (with-autorelease (strings-of (tell (checker) availableLanguages))))

;; macOS names English "en" and lists regions only where they differ: "en-US" -> "en" if need be.
(define (mac-language lang)
  (and lang
       (let ([tag (language->underscore lang)] [have (available)])
         (cond
           [(member tag have) tag]
           [(member (car (regexp-split #rx"_" tag)) have) (car (regexp-split #rx"_" tag))]
           [else (raise (exn:fail:unsupported (format "spelling: no dictionary for ~a" lang)
                                              (current-continuation-marks)))]))))
;; The language for a text that does not say its own: the user's first preferred one, where the Mac has its dictionary, or else the checker's
(define (preferred-language)
  (define first-one
    (with-autorelease
      (define languages (tell NSLocale preferredLanguages))
      (and (positive? (tell #:type _ulong languages count)) (tell #:type _NSString languages objectAtIndex: #:type _ulong 0))))
  (or (and first-one (with-handlers ([exn:fail:unsupported? (lambda (_) #f)]) (mac-language first-one)))
      (with-autorelease (tell #:type _NSString (checker) language))))

;; utf16->char: a vector from each UTF-16 index (and the end) to its string position
(define (utf16-index text)
  (define units (for/sum ([c (in-string text)]) (if (>= (char->integer c) #x10000) 2 1)))
  (define v (make-vector (add1 units) (string-length text)))
  (for/fold ([u 0]) ([c (in-string text)] [i (in-naturals)])
    (vector-set! v u i)
    (if (>= (char->integer c) #x10000) (begin (vector-set! v (add1 u) i) (+ u 2)) (add1 u)))
  v)

(define (check text lang suggestions?)
  (for/list ([m (in-list (check-words text (lambda (words) (check-text words lang suggestions?))))]) (apply misspelling m)))
;; text: the words alone. With no language named the checker finds out which one each part of the text is in, and where it cannot tell,
;; as for a word or two, the user's first preferred one is taken. checkSpellingOfString: with nil would take every installed language at once, and
;; let "teh" pass because one of them has it (#528).
(define (check-text text lang suggestions?)
  (define index (utf16-index text))
  (define found
    (cond [lang (misspelled text index (mac-language lang) suggestions?)]
          [(by-its-own-language text index suggestions?)]
          [else (misspelled text index (preferred-language) suggestions?)]))
  (for/list ([f (in-list found)])
    (define r (car f))
    (list (vector-ref index (NSRange-location r)) (vector-ref index (+ (NSRange-location r) (NSRange-length r))) (cdr f))))
(define (units-of index) (sub1 (vector-length index)))

;; -> a list of (cons range suggestions)
(define (misspelled text index language suggestions?)
  (define units (units-of index))
  (let loop ([start 0])
    (define found      ; the next one, or #f
      (and (< start units)
           (with-autorelease
             (define r (tell #:type _NSRange (checker) checkSpellingOfString: #:type _NSString text
                             startingAt: #:type _long start
                             language: #:type _NSString language
                             wrap: #:type _BOOL #f
                             inSpellDocumentWithTag: #:type _long 0
                             wordCount: #:type _pointer #f))
             (and (< (NSRange-location r) NSNotFound) (positive? (NSRange-length r)) (<= (range-end r) units)
                  (cons r (if suggestions? (guesses text r language) '()))))))
    (if found (cons found (loop (range-end (car found)))) '())))
(define (range-end r) (+ (NSRange-location r) (NSRange-length r)))

(define orthography-type 1) (define spelling-type 2)      ; NSTextCheckingType
;; The same, or #f when the checker cannot tell the language
(define (by-its-own-language text index suggestions?)
  (define units (units-of index))
  (define found        ; a list of (cons range language), or #f
    (with-autorelease
      (define results
        (let ([a (tell (checker) checkString: #:type _NSString text
                       range: #:type _NSRange (make-NSRange 0 units)
                       types: #:type _uint64 (bitwise-ior orthography-type spelling-type)
                       options: #:type _id #f
                       inSpellDocumentWithTag: #:type _long 0
                       orthography: #:type _pointer #f
                       wordCount: #:type _pointer #f)])
          (for/list ([i (in-range (tell #:type _ulong a count))]) (tell a objectAtIndex: #:type _ulong i))))
      (define (of-type type) (filter (lambda (r) (= (tell #:type _uint64 r resultType) type)) results))
      (define orthography
        (for/first ([r (in-list (of-type orthography-type))]
                    #:unless (member (tell #:type _NSString (tell r orthography) dominantLanguage) '(#f "und")))
          (tell r orthography)))
      (and orthography
           (for*/list ([result (in-list (of-type spelling-type))]
                       [r (in-value (tell #:type _NSRange result range))]
                       #:when (<= (range-end r) units))
             (define language (tell (checker) languageForWordRange: #:type _NSRange r inString: #:type _NSString text orthography: orthography))
             (cons r (and language (cast language _id _NSString)))))))
  (and found
       (for/list ([f (in-list found)])
         (cons (car f) (if suggestions? (with-autorelease (guesses text (car f) (cdr f))) '())))))

;; In a pool of the caller's. language: a string, or #f for the checker's own
(define (guesses text r language)
  (define a (tell (checker) guessesForWordRange: #:type _NSRange r
                  inString: #:type _NSString text
                  language: #:type _id (and language (cast language _NSString _id))
                  inSpellDocumentWithTag: #:type _long 0))
  (if a (strings-of a) '()))
