#lang racket/base
;; A client of a site over HTTP that believes nothing it can't check. The key is given from outside, and never asked of the site.
(require racket/contract/base racket/match racket/port racket/string json net/http-client net/uri-codec net/url-string net/url-structs "item.rkt" "sign.rkt")
(provide
 (contract-out
  [struct site ([base string?] [key string?] [token (or/c #f string?)])]
  [get-item (->* (site? path/c) ((or/c #f exact-positive-integer?)) item?)]
  [get-text (-> site? string? string?)]
  [ask-plan (-> site? path/c string? (hash/c symbol? string?) (or/c hash? string?))]
  [carry-out (-> site? string? string? string?)]))
(struct site (base key token))
(define most 1000000)

(define (send s method address accept [data #f])
  (define u (string->url (site-base s)))
  (define-values (status _headers in)
    (http-sendrecv (url-host u) address #:port (or (url-port u) (if (equal? "https" (url-scheme u)) 443 80)) #:ssl? (and (equal? "https" (url-scheme u)) 'secure)
                   #:method method #:data data
                   #:headers (append (list (string-append "Accept: " accept)) (if (site-token s) (list (string-append "Authorization: Bearer " (site-token s))) '())
                                     (if data '("Content-Type: application/x-www-form-urlencoded") '()))))
  (define b (port->bytes (make-limited-input-port in (add1 most)) ))
  (when (> (bytes-length b) most) (raise-user-error "The answer is too long."))
  (values (string->number (cadr (regexp-match #rx"^HTTP/1.[01] ([0-9]+)" (bytes->string/latin-1 status)))) b))
(define (get s address accept)
  (define-values (n b) (send s "GET" address accept))
  (unless (= n 200) (raise-user-error (if (= n 404) (format "There is nothing at ~a." address) (format "~a answered ~a." address n))))
  b)
(define (get-text s address) (bytes->string/utf-8 (get s address "text/markdown") #\?))

;; The item as it was signed, checked: the key, that it is this site's and this path's, and the version that was asked for.
(define (get-item s path [version #f])
  (define v (or version
                (match (regexp-match #px"\nVersion: (\\d+), " (let-values ([(_n b) (send s "GET" path "text/markdown")]) (bytes->string/utf-8 b #\?)))
                  [(list _ v) (string->number v)] [_ (raise-user-error (format "There is nothing at ~a." path))])))
  (define b (get s (format "~a@~a.item" path v) "*/*"))
  (define said (or (verify (site-key s) b (get s (format "~a@~a.minisig" path v) "*/*")) (raise-user-error (format "~a: THE SIGNATURE IS WRONG. Don't use it." path))))
  (define i (read-item b))
  (unless (and (equal? path (item-path i)) (= v (item-version i)) (equal? said (format "~a~a version ~a" (item-site i) path v)))
    (raise-user-error (format "~a: this was signed as something else." path)))
  i)

(define (ask-plan s path digest answers)
  (define-values (n b) (send s "POST" path "application/json" (alist->form-urlencoded (cons (cons '|.action| digest) (hash->list answers)))))
  (define r (with-handlers ([exn:fail? (lambda (_) (hasheq))]) (bytes->jsexpr b)))
  (match r
    [(hash 'plan (? string? text) 'digest digest 'token (? string?) #:open)
     (unless (equal? digest (digest-of (string->bytes/utf-8 text))) (raise-user-error "The plan's digest is wrong."))
     r]
    [_ (hash-ref r 'refused (format "It was refused: ~a" n))]))
(define (carry-out s digest token)
  (define-values (_n b) (send s "POST" "/.do" "application/json" (alist->form-urlencoded (list (cons 'plan digest) (cons 'token token)))))
  (match (bytes->jsexpr b) [(hash 'done d #:open) d] [(hash 'refused d #:open) (raise-user-error d)]))
