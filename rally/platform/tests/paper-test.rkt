#lang racket/base
;; The paper-size service: the system's answer is a known size, the Linux lookup order, and the
;; test backend.
(require "temp.rkt" rackunit racket/file rally/platform/paper)

(test-case "the system's default is a known paper size"
  (check-not-false (memq (default-paper-size) known-paper-sizes)))

(test-case "the test backend answers as told"
  (parameterize ([current-paper-backend (make-test-paper-backend paper-legal)])
    (check-equal? (default-paper-size) paper-legal)))

(test-case "sizes are in points, portrait"
  (check-equal? (paper-size-width paper-letter) 612)
  (check-= (paper-size-height paper-a4) 841.89 0.01)
  (check-equal? (paper-size-from-points 842 595) paper-a4))

(when (eq? (system-type) 'unix)
  (local-require rally/platform/private/paper-unix)
  (test-case "Linux: the printer's first, then LC_PAPER, then /etc/papersize, then the locale's country, then A4"
    (define none (lambda () #f))
    (define file (make-temporary-file))
    (display-to-file "# comment\n\nletter\n" file #:exists 'truncate)
    (define (env h) (lambda (k) (hash-ref h k #f)))
    (check-equal? (unix-paper-size #:printer-paper none #:locale-paper (lambda () paper-a3) #:papersize-file file) paper-a3)
    (check-equal? (unix-paper-size #:printer-paper none #:locale-paper none #:papersize-file file #:getenv (env (hash "LANG" "de_DE.UTF-8")))
                  paper-letter)
    (check-equal? (unix-paper-size #:printer-paper none #:locale-paper none #:papersize-file "/no/such/file"
                                   #:getenv (env (hash "LANG" "de_DE.UTF-8" "LC_PAPER" "en_US.UTF-8")))
                  paper-letter)
    (check-equal? (unix-paper-size #:printer-paper none #:locale-paper none #:papersize-file "/no/such/file" #:getenv (env (hash "LANG" "C.UTF-8")))
                  paper-a4)
    (check-equal? (unix-paper-size #:printer-paper (lambda () paper-legal) #:locale-paper (lambda () paper-a3)) paper-legal
                  "the printer's own comes first")
    (delete-file file))
  (test-case "Linux: glibc's LC_PAPER of an installed locale"
    ;; en_US and de_DE are generated in CI (locale-gen). setlocale reads the process's own
    ;; environment, so this changes it (not a copy) and puts it back.
    (define saved (for/list ([k '(#"LC_ALL" #"LC_PAPER")]) (cons k (environment-variables-ref (current-environment-variables) k))))
    (define (set-paper! v) (environment-variables-set! (current-environment-variables) #"LC_PAPER" v))
    (dynamic-wind
     (lambda () (environment-variables-set! (current-environment-variables) #"LC_ALL" #f))
     (lambda ()
       (set-paper! #"en_US.UTF-8")
       (check-equal? (glibc-locale-paper) paper-letter)
       (set-paper! #"de_DE.UTF-8")
       (check-equal? (glibc-locale-paper) paper-a4)
       (set-paper! #"C")
       (check-false (glibc-locale-paper)))
     (lambda ()
       (for ([p (in-list saved)]) (environment-variables-set! (current-environment-variables) (car p) (cdr p)))))))
