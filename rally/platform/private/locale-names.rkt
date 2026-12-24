#lang racket/base
;; The names and patterns a system writes its locale choices in, turned into ICU's. Text only, so
;; it is tested on every system.
(require racket/contract/base racket/string)
(provide (contract-out
          [environment-locale (-> string? (-> string? (or/c #f string?)) string?)]
          [environment-language (-> (-> string? (or/c #f string?)) string?)]
          [windows-date-pattern (-> string? string?)]))

;; "de_DE.UTF-8@euro" is de_DE; C and POSIX, a system nobody chose a locale for, are en_US.
(define (posix-locale name)
  (define id (car (regexp-split #rx"[.@]" name)))
  (if (member id '("" "C" "POSIX")) "en_US" id))

;; The locale of one category, LC_ALL first and LANG last, as POSIX orders them.
(define (environment-locale category getenv)
  (posix-locale (or (for/or ([name (list "LC_ALL" category "LANG")])
                      (define v (getenv name))
                      (and v (not (string=? v "")) v))
                    "")))

;; The language messages are in. LANGUAGE, GNU's list of preferred languages ("de:en"), comes
;; before the locale, except in the C locale, where gettext ignores it.
(define (environment-language getenv)
  (define messages (environment-locale "LC_MESSAGES" getenv))
  (define language (getenv "LANGUAGE"))
  (define unset?
    (for/and ([name '("LC_ALL" "LC_MESSAGES" "LANG")])
      (member (or (getenv name) "") '("" "C" "POSIX"))))
  (define preferred (if (and language (not unset?)) (string-split language ":") '()))
  (if (pair? preferred) (posix-locale (car preferred)) messages))

;; A Windows date picture as an ICU pattern. They agree on d, dd, M to MMMM, yyyy and quoted text;
;; Windows' weekdays are ddd and dddd, its one-letter year writes what ICU's yy does, and a letter
;; outside quotes that Windows would show as it is must be quoted for ICU.
(define (windows-date-pattern picture)
  (string-append*
   (for/list ([token (in-list (regexp-match* #px"'(?:[^']|'')*'?|d+|M+|y+|g+|[A-Za-z]|[^'A-Za-z]+"
                                             picture))])
     (case token
       [("ddd") "EEE"]
       [("dddd") "EEEE"]
       [("y") "yy"]
       [("g" "gg") "G"]
       [else
        (if (regexp-match? #px"^(?![dMy])[A-Za-z]$" token)
            (string-append "'" token "'")
            token)]))))

(module+ test
  (require rackunit)
  (define (env . pairs) (lambda (name) (hash-ref (apply hash pairs) name #f)))
  (check-equal? (environment-locale "LC_TIME" (env "LANG" "en_US.UTF-8" "LC_TIME" "de_DE.UTF-8@euro"))
                "de_DE")
  (check-equal? (environment-locale "LC_TIME" (env "LC_ALL" "fr_FR" "LC_TIME" "de_DE")) "fr_FR")
  (check-equal? (environment-locale "LC_NUMERIC" (env "LANG" "C.UTF-8")) "en_US")
  (check-equal? (environment-locale "LC_NUMERIC" (env)) "en_US")
  (check-equal? (environment-language (env "LANG" "de_DE.UTF-8" "LANGUAGE" "pl:en")) "pl")
  (check-equal? (environment-language (env "LANG" "C" "LANGUAGE" "pl")) "en_US")
  (check-equal? (environment-language (env "LANG" "en_GB" "LC_MESSAGES" "fr_CA.UTF-8")) "fr_CA")
  (check-equal? (windows-date-pattern "dddd, MMMM d, yyyy") "EEEE, MMMM d, yyyy")
  (check-equal? (windows-date-pattern "ddd dd/MM/y") "EEE dd/MM/yy")
  (check-equal? (windows-date-pattern "d' de 'MMMM' de 'yyyy") "d' de 'MMMM' de 'yyyy")
  (check-equal? (windows-date-pattern "yyyy h d") "yyyy 'h' d"))
