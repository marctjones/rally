#lang racket/base
;; What the foreign calls of Rally's modules stand on.
;;
;;   (define-abi-fact name value #:c "sizeof(NONCLIENTMETRICSW)")
;;       a size, a place in a structure or another number that C's headers settle, and the C expression that it is
;;   (c-type "WNDPROC" type)   type, said to be what C's headers call so
;;       Both are only for rally-tools/foreign-check.rkt, which has a compiler hold what is said against the system's headers (rally #987).
;;       Every number out of a structure is said this way; rally-tests/rally-host-callbacks-test.rkt refuses a bare one.
;;
;; A library of the system's own, by its name: (system-library "libcups" '("2" #f)), in the shape of ffi-lib, which takes a complete path.
;;
;; It is looked for where the system keeps its libraries, and where Racket is installed. ffi-lib goes on after that: it takes a file of that name
;; in the current folder, and a program is started from any folder.
(require ffi/unsafe)
(provide system-library define-abi-fact c-type)

(define-syntax-rule (define-abi-fact name value #:c expression) (define name value))
(define-syntax-rule (c-type name type) type)

(define (system-library name [versions '(#f)] #:fail [fail #f])
  (define (load file) (if fail (ffi-lib file versions #:fail fail) (ffi-lib file versions)))
  (case (system-type 'os)
    [(windows) (load (build-path (find-system-path 'sys-dir) (if (regexp-match? #rx"[.]" name) name (string-append name ".dll"))))]
    [(macosx) (load (string-append "/usr/lib/" name))]
    ;; dlopen doesn't look in the current folder; what ffi-lib adds goes by this one, where only the system's owner writes
    [else (parameterize ([current-directory "/"]) (load name))]))
