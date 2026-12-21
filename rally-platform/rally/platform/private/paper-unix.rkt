#lang racket/base
;; Paper size on Linux and other Unix, in the order a print dialog uses:
;; 1. the locale's LC_PAPER, through glibc's nl_langinfo(_NL_PAPER_WIDTH/HEIGHT), when the
;;    effective LC_PAPER locale is a real one (not C or POSIX, whose A4 says nothing about the user);
;; 2. /etc/papersize (Debian's libpaper default);
;; 3. the country of the locale named by LC_ALL, LC_PAPER or LANG;
;; 4. A4.
(require (rename-in racket/contract/base [-> c->]) racket/file racket/string ffi/unsafe "../paper.rkt")
(provide (contract-out
          [unix-paper-backend (c-> paper-backend?)]
          [unix-paper-size (->* () (#:locale-paper (c-> (or/c #f paper-size?))
                                     #:papersize-file path-string?
                                     #:getenv (c-> string? (or/c #f string?)))
                                paper-size?)]
          [glibc-locale-paper (c-> (or/c #f paper-size?))]))

(define (unix-paper-backend)
  (make-paper-backend #:name 'unix #:default-paper-size unix-paper-size))

(define (unix-paper-size #:locale-paper [locale-paper glibc-locale-paper]
                         #:papersize-file [papersize-file "/etc/papersize"]
                         #:getenv [env getenv])
  (or (locale-paper)
      (papersize-file-size papersize-file)
      (locale-country-size env)
      paper-a4))

;; ---- glibc ----------------------------------------------------------------------------------

(define LC_PAPER 7)                                  ; glibc's value
(define (nl-item category index) (bitwise-ior (arithmetic-shift category 16) index))
(define setlocale (get-ffi-obj "setlocale" #f (_fun _int _string/utf-8 -> _string/utf-8) (lambda () #f)))
;; For the _NL_PAPER items glibc returns the union { const char *string; unsigned int word; } that
;; holds the number: the word is the low 32 bits, and the rest is whatever the slot held before.
(define nl_langinfo (get-ffi-obj "nl_langinfo" #f (_fun _int -> _intptr) (lambda () #f)))
(define glibc? (and setlocale nl_langinfo (eq? (system-type 'os*) 'linux)
                    (get-ffi-obj "gnu_get_libc_version" #f _fpointer (lambda () #f))))

(define (glibc-locale-paper)
  (and glibc?
       (let ([saved (setlocale LC_PAPER #f)])
         (dynamic-wind
          void
          (lambda ()
            (define name (setlocale LC_PAPER ""))
            (and name
                 (not (regexp-match? #rx"^(C|POSIX)([.@]|$)" name))
                 (let ([h (bitwise-and #xFFFFFFFF (nl_langinfo (nl-item LC_PAPER 0)))]
                       [w (bitwise-and #xFFFFFFFF (nl_langinfo (nl-item LC_PAPER 1)))])
                   (and (< 0 w 10000) (< 0 h 10000)
                        (paper-size-from-points (* w 72 (/ 1 25.4)) (* h 72 (/ 1 25.4)))))))
          (lambda () (when saved (setlocale LC_PAPER saved)))))))

;; ---- /etc/papersize and the locale's country ------------------------------------------------

(define (papersize-file-size f)
  (and (file-exists? f)
       (for/first ([line (in-list (with-handlers ([exn:fail:filesystem? (lambda (e) '())]) (file->lines f)))]
                   #:unless (regexp-match? #rx"^[ \t]*(#|$)" line))
         (paper-size-by-name line))))

(define (locale-country-size env)
  (for/first ([var (in-list '("LC_ALL" "LC_PAPER" "LANG"))]
              #:when (let ([v (env var)]) (and v (regexp-match? #rx"^[a-zA-Z]+_[A-Za-z][A-Za-z]" v))))
    (country-paper-size (cadr (regexp-match #rx"^[a-zA-Z]+_([A-Za-z][A-Za-z])" (env var))))))
