#lang racket/base
;; The packages that bring the native libraries built (rally #338, #90; rally-tools/native-packages.rkt), without building one:
;; each is for one platform as Racket names it, and what installs its library is right.
(require rackunit racket/list setup/matching-platform "../rally-tools/native-packages.rkt")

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
