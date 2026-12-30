#lang racket/base
;; The packages that bring the native libraries built (rally #338, #90; rally-tools/native-packages.rkt), without building one:
;; each is for one platform as Racket names it, and what installs its library is right.
(require rackunit racket/file racket/list racket/match racket/runtime-path setup/getinfo setup/matching-platform "../rally/platform/private/native-set.rkt" "../rally/platform/private/optional-package.rkt"
         "../rally-tools/native-packages.rkt")
(define-runtime-path root "..")

(define (value-of info name)
  (define v (third (findf (lambda (d) (eq? (second d) name)) info)))
  (if (and (pair? v) (eq? (car v) 'quote)) (second v) v))
(define (named n) (findf (lambda (p) (equal? (platform-name p) n)) platforms))
(define (info-for n) (package-info (string-append "lib-" n) (named n) "liba.so" "A library" 'MIT))

(test-case "a package puts its library among Racket's, on its own platform only"
  (define info (info-for "x86_64-linux"))
  (check-equal? (value-of info 'collection) "lib-x86_64-linux")
  (check-equal? (value-of info 'copy-foreign-libs) '("liba.so"))
  (define (on? n type path) (matching-platform? (value-of (info-for n) 'install-platform) #:system-type type #:system-library-subpath path))
  (define arm (bytes->path #"aarch64-linux" 'unix)) (define intel (bytes->path #"x86_64-linux" 'unix))
  (define windows (bytes->path #"win32\\x86_64" 'windows))
  (check-true (on? "x86_64-linux" 'unix intel))
  (check-false (on? "x86_64-linux" 'unix arm))
  (check-true (on? "aarch64-linux" 'unix arm))
  (check-true (on? "win32-x86_64" 'windows windows))
  (check-false (on? "win32-arm64" 'windows windows)))

;; An info.rkt cannot read rally/platform/private/native-set.rktd, and Rust does not (#460).
(define (check-libraries folder . wanted-libraries)
  (define info (get-info/full folder))
  (define native (for/list ([d (in-list (info 'deps))] #:when (and (pair? d) (regexp-match? #rx"/releases/download/" (car d)))) d))
  (define libraries (hasheq 'skia "rally-skia" 'accesskit "rally-accesskit" 'sandbox "rally-sandbox" 'webpage "rally-webpage" 'sqlite "rally-platform-sqlite"))
  (define wanted
    (for*/list ([library (in-list wanted-libraries)] [p (in-list platforms)]
                #:unless (and (memq library '(accesskit sandbox)) (regexp-match? #rx"macosx" (platform-name p))))   ; a Mac has none
      (list (format "https://github.com/marctjones/rally/releases/download/~a/~a-~a-~a.zip"
                    (native-set release) (hash-ref libraries library) (platform-name p) (native-set set))
            '#:platform (regexp-replace #rx"^win32-" (platform-name p) "win32\\\\"))))
  (check-equal? (sort native string<? #:key car) (sort wanted string<? #:key car)))
(test-case "Rally's package depends on the published set, for every platform, and not on what only some programs use"
  (check-libraries root 'skia 'accesskit 'sandbox))
;; #737
(test-case "the web page window's library and the search's come with packages of their own"
  (check-libraries (build-path root "rally-web-page") 'webpage)
  (check-libraries (build-path root "rally-search") 'sqlite)
  (check-equal? (optional-package-command "rally-search")
                (format "raco pkg install --auto \"https://github.com/marctjones/rally.git?path=rally-search#v~a\"" ((get-info/full root) 'version))))

(test-case "Skia's interface is the number that its source answers"
  (match-define (list _ number) (regexp-match #rx"fn rs_interface[(][)] -> c_int { ([0-9]+) }" (file->string (build-path root "native" "rally-skia" "src" "lib.rs"))))
  (check-equal? (string->number number) (native-set skia-interface)))
(test-case "and AccessKit's likewise"
  (match-define (list _ number) (regexp-match #rx"fn rally_ak_interface[(][)] -> c_int { ([0-9]+) }" (file->string (build-path root "native" "rally-accesskit" "src" "lib.rs"))))
  (check-equal? (string->number number) (native-set accesskit-interface)))

;; The empty package in rally-platform/ (#455) asks for the rally of its own version, by its tag: with an older one rally/platform is gone.
(test-case "the packages beside rally bring this version of it"
  (define version ((get-info/full root) 'version))
  (for ([name '("rally-platform" "rally-web-page" "rally-search")])
    (define beside (get-info/full (build-path root name)))
    (check-equal? (beside 'version) version name)
    (check-equal? (second (beside 'deps)) (list (string-append "https://github.com/marctjones/rally.git#v" version) '#:version version) name))
  (check-equal? (length ((get-info/full (build-path root "rally-platform")) 'deps)) 2))
