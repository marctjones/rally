#lang racket/base
;; Every procedure a host gives the OS is made by one guarded form (rally #117): the names that make an
;; unguarded one appear only in the two modules that define it. Reads the sources, so it runs on every
;; platform. host/gui/ goes with rally #77.
(require rackunit racket/file racket/path racket/runtime-path racket/string)
(define-runtime-path host-dir "../host")
(define host (simple-form-path host-dir))

(define raw
  '(("function-ptr" "native/callback.rkt")
    ("objc-block" "cocoa/ffi.rkt")
    ("define-objc-class" "cocoa/ffi.rkt")))

(define (code-of p) (regexp-replace* #px"(?m:;[^\n]*$)" (file->string p) ""))

(test-case "raw foreign callbacks are made only where the guarded form is defined"
  (define files
    (for*/list ([p (in-directory host)]
                #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                [rel (in-value (string-join (map path->string (explode-path (find-relative-path host p))) "/"))]
                #:unless (regexp-match? #rx"^gui/|compiled/" rel))
      rel))
  (check-true (> (length files) 15) "the listing finds the hosts")
  (for* ([rel (in-list files)] [r (in-list raw)])
    (define used? (regexp-match? (regexp (string-append "[( ]" (regexp-quote (car r)) "[ )\n]")) (code-of (build-path host rel))))
    (check-false (and used? (not (equal? rel (cadr r))))
                 (format "host/~a uses ~a: use host/~a's guarded form" rel (car r) (cadr r)))))
