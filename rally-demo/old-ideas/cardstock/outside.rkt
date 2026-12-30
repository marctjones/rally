#lang racket/base
;; What a script may reach outside its stack, once the person has said yes: text files beside the stack, and texts from the Web.
;; Each gives a text, or (failure words). Names and addresses are checked in run.rkt; here they are only used.
(require racket/contract/base racket/file racket/match racket/port net/url-string net/http-client openssl "run.rkt")
(provide (contract-out
          [struct failure ([words string?])]
          [write-text! (-> path-string? string? string? (or/c #t failure?))]
          [read-text (-> path-string? string? (or/c string? failure?))]
          [fetch-text (->* (string?) (#:context (or/c ssl-client-context? symbol?)) (or/c string? failure?))]))
(struct failure (words) #:transparent)
(define most 100000)

(define (place folder name) (define wrong (file-name-trouble name)) (when wrong (raise-user-error wrong)) (build-path folder name))
(define-syntax-rule (or-failure what body ...) (with-handlers ([exn:fail? (lambda (e) (failure (format "~a: ~a" what (car (regexp-split #rx"\n" (exn-message e))))))]) body ...))
(define (write-text! folder name text)
  (or-failure (format "~a could not be written" name) (call-with-atomic-output-file (place folder name) (lambda (out _) (write-string text out))) #t))
(define (read-text folder name)
  (or-failure (format "~a could not be read" name) (call-with-input-file (place folder name) limited)))
(define (limited in)
  (define bytes (let ([b (read-bytes (add1 (* 4 most)) in)]) (if (eof-object? b) #"" b)))
  (define text (bytes->string/utf-8 bytes #\?))
  (if (or (> (bytes-length bytes) (* 4 most)) (> (string-length text) most)) (failure "The text is too long for a script.") text))

;; Only https, with the server's certificate checked. An answer that leads elsewhere is not followed: the person said yes to this address.
(define (fetch-text address #:context [context (ssl-secure-client-context)])
  (or-failure "The address could not be read"
    (define u (string->url address))
    (define c (make-custodian))
    (define answer (make-channel))
    (parameterize ([current-custodian c])
      (thread (lambda ()
                (channel-put answer
                  (or-failure "The address could not be read"
                    (define-values (status _headers in) (http-sendrecv (url-host u) (let ([path (url->string (struct-copy url u [scheme #f] [user #f] [host #f] [port #f] [fragment #f]))]) (if (string=? path "") "/" path))
                                                                       #:port (or (url-port u) 443) #:ssl? context #:headers '("Accept: text/*" "User-Agent: cardstock")))
                    (match (regexp-match #px#"^HTTP/\\S+ (\\d+)" status)
                      [(list _ #"200") (limited in)]
                      [(list _ code) (failure (format "The address answered ~a." code))]
                      [_ (failure "The address gave no answer that can be read.")]))))))
    (begin0 (or (sync/timeout 20 answer) (failure "The address did not answer in 20 seconds."))
            (custodian-shutdown-all c))))
