#lang racket/base
;; rally/platform's one rule of layering (rally #46): no GUI. Its modules require Racket's base
;; libraries, the FFI and each other, never racket/gui, racket/draw, the rest of Rally or Rackmac, so a
;; program without a GUI can install it alone. Reads the sources, so it runs on every platform.
(require rackunit racket/file racket/path racket/runtime-path)
(define-runtime-path platform-dir "..")

(define (code-of p) (regexp-replace* #px"(?m:;[^\n]*$)" (file->string p) ""))

(test-case "rally/platform requires no GUI and nothing else of Rally"
  (define files (for/list ([p (in-directory platform-dir)]
                           #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                           ;; by path elements, so Windows' separators match too
                           #:unless (for/or ([e (in-list (explode-path (simple-form-path p)))])
                                      (member (path->string e) '("compiled" "tests" "scribblings"))))
                  p))
  (check-true (> (length files) 5) "the listing finds the modules")
  (for ([f (in-list files)])
    (define code (code-of f))
    (check-false (regexp-match? #rx"racket/gui|racket/draw|rackmac" code) (format "~a reaches a GUI or Rackmac" f))
    (for ([m (in-list (regexp-match* #px"\\brally/[a-z/-]+" code))])
      (check-true (regexp-match? #rx"^rally/platform(/|$)" m) (format "~a requires ~a" f m)))))

;; All of Racket's threads share the OS thread's stack of pools, so one may only be open where no other thread runs
(test-case "an autorelease pool on macOS is ffi/unsafe/nsalloc's, which is atomic (#664)"
  (for ([f (in-directory platform-dir)] #:when (regexp-match? #rx"-macos[.]rkt$" (path->string f)))
    (check-false (regexp-match? #rx"NSAutoreleasePool|autoreleasePoolPush" (code-of f)) (format "~a makes one itself" f))))
