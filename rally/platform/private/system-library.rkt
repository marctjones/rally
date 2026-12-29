#lang racket/base
;; A library of the system's own, by its name: (system-library "libcups" '("2" #f)), in the shape of ffi-lib, which takes a complete path.
;;
;; It is looked for where the system keeps its libraries, and where Racket is installed.
(require ffi/unsafe)
(provide system-library)

(define (system-library name [versions '(#f)] #:fail [fail #f])
  (define (load file) (if fail (ffi-lib file versions #:fail fail) (ffi-lib file versions)))
  (case (system-type 'os)
    [(windows) (load (build-path (find-system-path 'sys-dir) (if (regexp-match? #rx"[.]" name) name (string-append name ".dll"))))]
    [(macosx) (load (string-append "/usr/lib/" name))]
    ;; the system's loader knows its folders
    [else (parameterize ([current-directory "/"]) (load name))]))
