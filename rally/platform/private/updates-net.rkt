#lang racket/base
;; Fetches what rally/platform/updates asks for. Loaded by it when a release is looked for: net/url loads the TLS library.
(require racket/string net/url (only-in net/url-connect current-https-protocol))
(provide get net-loaded)

;; for load-at-root
(define (net-loaded) (void))

;; The body at the address, after redirections that stay on https, which https? says.
(define (get address https? [redirections 5])
  (define-values (in headers) (parameterize ([current-https-protocol 'secure]) (get-pure-port/headers (string->url address) #:status? #t)))
  (define status (cond [(regexp-match #px"^HTTP/\\S+ ([0-9]{3})" headers) => (lambda (m) (string->number (cadr m)))] [else #f]))
  (define location (cond [(regexp-match #px"(?i:\r\nlocation:)[ \t]*([^\r\n]+)" headers) => cadr] [else #f]))
  (cond
    [(eqv? status 200) in]
    [(and (memv status '(301 302 303 307 308)) location (positive? redirections))
     (define next (url->string (combine-url/relative (string->url address) (string-trim location))))
     (unless (https? next) (error 'newer-release "~a leads to an address without https: ~a" address next))
     (get next https? (sub1 redirections))]
    [else (error 'newer-release "~a answered ~a" address (or status "with no status"))]))
