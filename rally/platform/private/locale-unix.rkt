#lang racket/base
;; What the person chose on Linux and other Unix, from the locale environment variables, which is
;; where a desktop's "Formats" and "Language" settings go (GNOME sets LC_NUMERIC and LC_TIME apart
;; from LANG). There are no separators or patterns to change apart from the locale.
(require "../locale.rkt" "locale-names.rkt")
(provide unix-locale-backend)

(define (read-preferences)
  (locale-preferences (environment-locale "LC_NUMERIC" getenv)
                      (environment-locale "LC_TIME" getenv)
                      (environment-language getenv)
                      #f #f (hash) #f))

(define (unix-locale-backend)
  (make-locale-backend #:name 'unix #:preferences read-preferences))
