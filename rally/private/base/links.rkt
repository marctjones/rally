#lang racket/base
;; Links of a program's own, as notes:today (layer 0; rally #641). The desktop starts the program with one, or hands it to the copy that runs
;; (windows/application.rkt); raco rally-bundle declares the schemes. Any web page can send one, so what is no proper address goes no further.
;; It needs racket/base alone, for rally-bundle's start.rkt has nothing of Rally that could fail to load.
;;
;;   (link-scheme? v)          a scheme that a program can have for its own: lower case, and none that belongs to the web, to files or to scripts
;;   (own-link? s schemes)     s is a link with one of them, not longer than longest-link, and has only the characters of an address
;;   (starts-as-link? s schemes)   it begins as one, whatever follows
;;   (file-url->path s)        -> the file of this computer that a file: address names, or #f. Linux hands files over so when a program has links
;;   (take-links! take)        what waits for a link of its own, as a sign-in does (windows/sign-in.rkt), is asked before the program is:
;;                             (take link) -> whether it was for it. -> a procedure that ends this
;;   (link-taken? link)        asks them
;;   link-argument             what Windows starts the program with before a link; what comes after the link is not the desktop's
(provide link-scheme? own-link? starts-as-link? file-url->path longest-link take-links! link-taken? link-argument)

(define longest-link 16000)
(define link-argument "--rally-link")
(define taken '("http" "https" "file" "ftp" "javascript" "data" "about" "blob" "view-source" "vbscript"))

(define (link-scheme? v)
  (and (string? v) (regexp-match? #px"^[a-z][a-z0-9+.-]+$" v) (not (member v taken))))     ; one letter is a disk of Windows
(define (scheme-of s)
  (define m (regexp-match #px"^([a-zA-Z][a-zA-Z0-9+.-]+):" s))
  (and m (string-downcase (cadr m))))
(define (starts-as-link? s schemes) (and (member (scheme-of s) schemes) #t))
(define (own-link? s schemes)
  (and (<= (string-length s) longest-link)
       (starts-as-link? s schemes)
       (regexp-match? #px"^[]!#$%&'()*+,./0-9:;=?@A-Z[_a-z~-]*$" s)))      ; RFC 3986; a system writes any other as %

(define (file-url->path s)
  (define m (regexp-match #px"^(?i:file):(?://(?:localhost)?)?(/[^?#]*)" s))
  (and m
       (not (eq? (system-type 'os) 'windows))
       (not (regexp-match? #rx"^//" (cadr m)))
       (let ([bytes (percent-decoded (cadr m))])
         (and bytes (not (regexp-match? #rx#"\0" bytes)) (bytes->path bytes)))))
;; -> bytes, or #f when a % has no two digits after it
(define (percent-decoded s)
  (define parts (regexp-match* #px#"%[0-9a-fA-F]{2}|[^%]+|%" (string->bytes/utf-8 s)))
  (and (not (member #"%" parts))
       (apply bytes-append
              (for/list ([p (in-list parts)])
                (if (eqv? (bytes-ref p 0) 37) (bytes (string->number (bytes->string/latin-1 (subbytes p 1)) 16)) p)))))

(define takers (box '()))        ; more than one thread changes it
(define (change-takers! change) (let loop () (define old (unbox takers)) (unless (box-cas! takers old (change old)) (loop))))
(define (take-links! take)
  (define one (lambda (link) (take link)))       ; the same procedure given twice is two
  (change-takers! (lambda (all) (cons one all)))
  (lambda () (change-takers! (lambda (all) (remq one all)))))
(define (link-taken? link) (for/or ([take (in-list (unbox takers))]) (and (take link) #t)))
