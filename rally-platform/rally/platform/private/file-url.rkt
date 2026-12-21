#lang racket/base
;; Paths as RFC 3986 percent-encoded strings: the file: URIs D-Bus file managers take, and the Path=
;; line of a .trashinfo file (the trash spec escapes it the same way). Bytes are encoded, not
;; characters, so a file name that is not UTF-8 survives.
(require racket/contract/base)
(provide (contract-out [percent-encode-path (-> path? string?)]
                       [path->file-url (-> complete-path? string?)]))

(define (unreserved? b)
  (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (memv b '(45 46 95 126 47))))  ; 0-9 A-Z a-z - . _ ~ /

(define (percent-encode-path p)
  (define out (open-output-string))
  (for ([b (in-bytes (path->bytes p))])
    (if (unreserved? b)
        (write-char (integer->char b) out)
        (write-string (string-append "%" (if (< b 16) "0" "") (string-upcase (number->string b 16))) out)))
  (get-output-string out))

(define (path->file-url p) (string-append "file://" (percent-encode-path p)))

(module+ test
  (require rackunit)
  (check-equal? (path->file-url (bytes->path (string->bytes/utf-8 "/home/a b/ü.md"))) "file:///home/a%20b/%C3%BC.md")
  (check-equal? (percent-encode-path (string->path "x/y%z")) "x/y%25z"))
