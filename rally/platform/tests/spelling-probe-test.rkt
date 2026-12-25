#lang racket/base
;; For a while only (#528): what NSSpellChecker says of a text whose language nobody names, in processes that did different things before
(require racket/port racket/string)
(define texts "'(\"teh tea\" \"it is servd now\" \"gardn servd wrng\" \"The gardn opens at nine, and the tea is servd until four.\" \"Der Garten ist schoen\")")
(define prelude
  (string-append
   "(require rally/platform/spelling ffi/unsafe ffi/unsafe/objc ffi/unsafe/nsstring)"
   "(define (found s l) (for/list ([m (check-spelling s #:language l)]) (substring s (misspelling-start m) (misspelling-end m))))"
   "(define (show what l) (for ([s " texts "]) (printf \"  ~a ~s ~s ~s\\n\" what l s (found s l))))"
   "(void (ffi-lib \"/System/Library/Frameworks/AppKit.framework/AppKit\")) (import-class NSSpellChecker NSApplication NSAutoreleasePool NSArray)"
   "(define-cstruct _NSRange ([location _ulong] [length _ulong]))"
   "(define (sc) (tell NSSpellChecker sharedSpellChecker))"
   "(define (new s) (define a (tell (sc) checkString: #:type _NSString s range: #:type _NSRange (make-NSRange 0 (string-length s)) types: #:type _uint64 3 options: #:type _id #f inSpellDocumentWithTag: #:type _long 0 orthography: #:type _pointer #f wordCount: #:type _pointer #f))"
   " (for/list ([i (tell #:type _ulong a count)]) (define r (tell a objectAtIndex: #:type _ulong i)) (define g (tell #:type _NSRange r range)) (if (= 1 (tell #:type _uint64 r resultType)) (tell #:type _NSString (tell r orthography) dominantLanguage) (substring s (NSRange-location g) (+ (NSRange-location g) (NSRange-length g))))))"
   "(define (show-new) (for ([s " texts "]) (printf \"  checkString ~s ~s\\n\" s (new s))))"
   "(define (state) (printf \"  automatic ~a language ~a\\n\" (tell #:type _BOOL (sc) automaticallyIdentifiesLanguages) (tell #:type _NSString (sc) language)))"))
(define (try what code)
  (define-values (p out in err) (subprocess #f #f 'stdout (let ([e (find-system-path 'exec-file)]) (if (absolute-path? e) e (find-executable-path e))) "-l" "racket/base" "-e" (string-append prelude code)))
  (close-output-port in)
  (printf "~a\n~a\n" what (port->string out))
  (close-input-port out) (subprocess-wait p))
(when (eq? (system-type 'os) 'macosx)
  (try "nil first" "(show 'nil #f) (state) (show-new)")
  (try "with an application" "(void (tell NSApplication sharedApplication)) (show 'nil #f) (state) (show-new)")
  (try "languages asked first" "(void (spelling-languages)) (show 'nil #f)")
  (try "a word learned first" "(learn-word! \"Zxqvprobe\") (forget-word! \"Zxqvprobe\") (show 'nil #f)")
  (try "en, then nil" "(show 'en \"en-US\") (show 'nil #f) (state)")
  (try "de and fr, then nil" "(found \"Der Garten\" \"de\") (found \"bonjour\" \"fr\") (show 'nil #f) (state) (show-new)")
  (try "on another thread" "(thread-wait (thread (lambda () (show 'nil #f))))")
  (try "automatic off" "(tellv (sc) setAutomaticallyIdentifiesLanguages: #:type _BOOL #f) (state) (show 'nil #f) (show-new)")
  (try "automatic on, again and again" "(for ([i 5]) (show i #f))")
  (try "automatic set on" "(tellv (sc) setAutomaticallyIdentifiesLanguages: #:type _BOOL #t) (state) (show 'nil #f) (show-new)")
  (try "a German text first" "(found \"Das ist ein schöner Tag und wir gehen in den Garten.\" #f) (show 'nil #f) (show-new)"))
