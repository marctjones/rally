#lang racket/base
;; A library of the system's own, by its name: (system-library "libcups" '("2" #f)), in the shape of ffi-lib, which takes a complete path.
;;
;; It is looked for where the system keeps its libraries, and where Racket is installed. ffi-lib goes on after that: it takes a file of that name
;; in the current folder, and a program is started from any folder.
(require ffi/unsafe)
(provide system-library)

(define (system-library name [versions '(#f)] #:fail [fail #f])
  (define (load file) (if fail (ffi-lib file versions #:fail fail) (ffi-lib file versions)))
  (case (system-type 'os)
    [(windows) (load (build-path (find-system-path 'sys-dir) (if (regexp-match? #rx"[.]" name) name (string-append name ".dll"))))]
    [(macosx) (load (string-append "/usr/lib/" name))]
    ;; dlopen doesn't look in the current folder; what ffi-lib adds goes by this one, where only the system's owner writes
    [else (parameterize ([current-directory "/"]) (load name))]))
