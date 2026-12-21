#lang racket/base
;; The spelling backend for Linux and the BSDs: Enchant 2, the library GNOME and KDE applications
;; share, which answers from Hunspell (or Nuspell, Aspell) dictionaries and the user's personal word
;; list (~/.config/enchant). Enchant checks one word at a time, so the text is split into words here
;; (spelling-words.rkt). Enchant is not thread-safe: every call holds one lock.
(require (rename-in racket/contract/base [-> c->])
         ffi/unsafe
         "../spelling.rkt" "spelling-words.rkt")
(provide (contract-out [unix-spelling-backend (c-> spelling-backend?)]))

(define enchant (ffi-lib "libenchant-2" '("2" #f) #:fail (lambda () #f)))
(define-syntax-rule (define-enchant name type)
  (define name (and enchant (get-ffi-obj (symbol->string 'name) enchant type (lambda () #f)))))

(define-enchant enchant_broker_init (_fun -> _pointer))
(define-enchant enchant_broker_request_dict (_fun _pointer _string/utf-8 -> _pointer))
(define-enchant enchant_broker_list_dicts
  (_fun _pointer (_fun _string/utf-8 _pointer _pointer _pointer _pointer -> _void) _pointer -> _void))
(define-enchant enchant_dict_check (_fun _pointer _bytes _ssize -> _int))
(define-enchant enchant_dict_suggest (_fun _pointer _bytes _ssize (n : (_ptr o _size)) -> (p : _pointer) -> (values p n)))
(define-enchant enchant_dict_free_string_list (_fun _pointer _pointer -> _void))
(define-enchant enchant_dict_add (_fun _pointer _bytes _ssize -> _void))
(define-enchant enchant_dict_remove (_fun _pointer _bytes _ssize -> _void))

(define lock (make-semaphore 1))
(define broker #f)                       ; one for the process, made on first use
(define dicts (make-hash))               ; Enchant tag -> dictionary

(define (unix-spelling-backend)
  (unless (and enchant enchant_broker_init)
    (raise (exn:fail:unsupported
            "spelling: Enchant 2 (libenchant-2.so.2) was not found; install it with a dictionary, such as hunspell-en-us"
            (current-continuation-marks))))
  (make-spelling-backend #:name 'unix
                         #:check check
                         #:languages languages
                         #:learn! (lambda (w lang) (with-dict lang (lambda (d) (call-word enchant_dict_add d w))))
                         #:forget! (lambda (w lang) (with-dict lang (lambda (d) (call-word enchant_dict_remove d w))))))

(define (the-broker)
  (unless broker (set! broker (enchant_broker_init)))
  broker)

;; The user's language: LANGUAGE's first entry or LANG ("de_DE.UTF-8" -> "de_DE"), else English.
(define (default-tag)
  (define v (or (let ([l (getenv "LANGUAGE")]) (and l (car (regexp-split #rx":" l))))
                (getenv "LC_ALL") (getenv "LC_MESSAGES") (getenv "LANG")))
  (define base (and v (car (regexp-split #rx"[.@]" v))))
  (if (and base (regexp-match? #rx"^[a-z][a-z][a-z]?(_[A-Z][A-Z])?$" base)) base "en_US"))

(define (with-dict lang proc)
  (call-with-semaphore
   lock
   (lambda ()
     (define tag (if lang (language->underscore lang) (default-tag)))
     (define d (hash-ref! dicts tag (lambda () (enchant_broker_request_dict (the-broker) tag))))
     (unless d
       (hash-remove! dicts tag)
       (raise (exn:fail:unsupported (format "spelling: no dictionary for ~a" (language->hyphen tag))
                                    (current-continuation-marks))))
     (proc d))))

(define (call-word f d w)
  (define b (string->bytes/utf-8 (plain-apostrophes w)))
  (f d b (bytes-length b)))

(define (suggestions d w)
  (define b (string->bytes/utf-8 w))
  (define-values (lst n) (enchant_dict_suggest d b (bytes-length b)))
  (cond
    [(not lst) '()]
    [else
     (begin0 (for/list ([i (in-range n)])
               (bytes->string/utf-8 (cast (ptr-ref lst _pointer i) _pointer _bytes) #\uFFFD))
             (enchant_dict_free_string_list d lst))]))

(define (check text lang)
  (with-dict lang
    (lambda (d)
      (for*/list ([sp (in-list (word-spans text))]
                  [w (in-value (plain-apostrophes (substring text (car sp) (cdr sp))))]
                  [b (in-value (string->bytes/utf-8 w))]
                  #:when (positive? (enchant_dict_check d b (bytes-length b))))
        (misspelling (car sp) (cdr sp) (suggestions d w))))))

(define (languages)
  (call-with-semaphore
   lock
   (lambda ()
     (define found '())
     (enchant_broker_list_dicts (the-broker)
                                (lambda (tag name desc file data) (set! found (cons (language->hyphen tag) found)))
                                #f)
     found)))
