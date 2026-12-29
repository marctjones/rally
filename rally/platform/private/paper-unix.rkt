#lang racket/base
;; Paper size on Linux and other Unix:
;; 0. what the person set for the default printer (CUPS' `media` option, as lpoptions and the settings write it);
;; 1. the locale's LC_PAPER, through glibc's nl_langinfo(_NL_PAPER_WIDTH/HEIGHT), when the
;;    effective LC_PAPER locale is a real one (not C or POSIX, whose A4 says nothing about the user);
;; 2. /etc/papersize (Debian's libpaper default);
;; 3. the country of the locale named by LC_ALL, LC_PAPER or LANG;
;; 4. A4.
(require "system-library.rkt" (rename-in racket/contract/base [-> c->]) racket/file racket/string ffi/unsafe "../paper.rkt")
(provide unix-paper-backend
         (contract-out [unix-paper-size (->* () (#:printer-paper (c-> (or/c #f paper-size?))
                                     #:locale-paper (c-> (or/c #f paper-size?))
                                     #:papersize-file path-string?
                                     #:getenv (c-> string? (or/c #f string?)))
                                paper-size?)]
          [glibc-locale-paper (c-> (or/c #f paper-size?))]))

(define (unix-paper-backend)
  (make-paper-backend #:name 'unix #:default-paper-size unix-paper-size))

(define (unix-paper-size #:printer-paper [printer-paper cups-paper]
                         #:locale-paper [locale-paper glibc-locale-paper]
                         #:papersize-file [papersize-file "/etc/papersize"]
                         #:getenv [env getenv])
  (or (printer-paper)
      (locale-paper)
      (papersize-file-size papersize-file)
      (locale-country-size env)
      paper-a4))

;; ---- CUPS -----------------------------------------------------------------------------------
(define cups (and (eq? (system-type) 'unix) (system-library "libcups" '("2" #f) #:fail (lambda () #f))))
(define-syntax-rule (define-cups name type)
  (define name (and cups (get-ffi-obj (symbol->string 'name) cups type (lambda () #f)))))
(define-cstruct _cups_dest ([name _pointer] [instance _pointer] [is_default _int] [num_options _int] [options _pointer]))
(define-cups cupsGetNamedDest (_fun _pointer _pointer _pointer -> _cups_dest-pointer/null))
(define-cups cupsGetOption (_fun _bytes _int _pointer -> _string/utf-8))
(define-cups cupsFreeDests (_fun _int _cups_dest-pointer -> _void))

;; #f without CUPS, without a default printer, or when nobody chose a paper for it
(define (cups-paper)
  (define dest (and cupsGetNamedDest cupsGetOption cupsFreeDests (cupsGetNamedDest #f #f #f)))
  (and dest
       (let ([media (cupsGetOption #"media\0" (cups_dest-num_options dest) (cups_dest-options dest))])
         (cupsFreeDests 1 dest)
         (and media (media-paper-size media)))))

;; ---- glibc ----------------------------------------------------------------------------------

(define LC_PAPER 7)                                  ; glibc's value
(define (nl-item category index) (bitwise-ior (arithmetic-shift category 16) index))
;; A locale of our own, so that the process's stays as it is, which other threads and libraries read (rally #95)
(define newlocale (get-ffi-obj "newlocale" #f (_fun _int _bytes (_pointer = #f) -> _pointer) (lambda () #f)))
(define freelocale (get-ffi-obj "freelocale" #f (_fun _pointer -> _void) (lambda () #f)))
;; For the _NL_PAPER items glibc returns the union { const char *string; unsigned int word; } that
;; holds the number: the word is the low 32 bits, and the rest is whatever the slot held before.
(define (langinfo type) (get-ffi-obj "nl_langinfo_l" #f (_fun _int _pointer -> type) (lambda () #f)))
(define nl_langinfo_l (langinfo _intptr))
(define name-in-locale (langinfo _string/utf-8))
(define LC_PAPER_NAME (nl-item LC_PAPER #xFFFF))    ; _NL_LOCALE_NAME (LC_PAPER)
(define glibc? (and newlocale freelocale nl_langinfo_l (eq? (system-type 'os*) 'linux)
                    (get-ffi-obj "gnu_get_libc_version" #f _fpointer (lambda () #f))))

(define (glibc-locale-paper)
  (define locale (and glibc? (newlocale (arithmetic-shift 1 LC_PAPER) #"\0" )))
  (and locale
       (let ([name (name-in-locale LC_PAPER_NAME locale)]
             [h (bitwise-and #xFFFFFFFF (nl_langinfo_l (nl-item LC_PAPER 0) locale))]
             [w (bitwise-and #xFFFFFFFF (nl_langinfo_l (nl-item LC_PAPER 1) locale))])
         (freelocale locale)
         (and name (not (regexp-match? #rx"^(C|POSIX)([.@]|$)" name))
              (< 0 w 10000) (< 0 h 10000)
              (paper-size-from-points (* w 72 (/ 1 25.4)) (* h 72 (/ 1 25.4)))))))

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
