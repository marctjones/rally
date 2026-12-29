#lang racket/base
;; Signing in at a service on the web through the person's own browser (layer 8; rally #672), as RFC 8252 has it. A page inside a program is the wrong
;; place for that: the person can't see whose it is, and has no saved passwords there.
;;
;;   (start-sign-in "https://id.example.org/authorize" #:client "abc" #:scope "notes" #:then (lambda (outcome) ...))
;;                            opens the browser and returns a sign-in. The outcome comes later, once, on the interface thread
;;   (sign-in-cancel! s)      the person gave up: 'cancelled
;;   (sign-in-address s)      what the browser was sent to, for a person who opens it in another one
;;   (sign-in-form answer)    what the program sends to the service for the answer, to get a token (RFC 6749, 4.1.3)
;;
;; The outcome is a sign-in-answer or a sign-in-failure. Exchanging the answer, and what comes of it, are the program's: Rally keeps no password,
;; code or token.
;;
;; The service sends the browser back with the answer in the address: to a port of this computer that only this sign-in has open (127.0.0.1, the
;; system picks it), or to a link of the program's own (#641). Whoever guesses that address can send something there, any web page included. So what
;; comes without this sign-in's own state is turned away and the waiting goes on, and with PKCE (RFC 7636) a code that somebody else read is worthless.
(require "../base/contract.rkt" racket/list racket/random racket/string racket/tcp net/base64 net/uri-codec
         "../base/words.rkt" "../base/links.rkt" "../base/interface-thread.rkt" (only-in "../base/door-wire.rkt" same-token? fresh-token)
         "application.rkt" (only-in "window.rkt" call-soon) (only-in "../tree/owner.rkt" check-program) (only-in "../../platform/files.rkt" open-url))
(define (sign-in-page? v)      ; http only for a service that runs on this computer
  (and (string? v) (regexp-match? #px"^(?i:https://[^/?#@]+|http://(?:127[.]0[.]0[.]1|localhost)(?::[0-9]+)?)(?:[/?][^#\\s]*)?$" v)))
(define (answer-link? v) (and (string? v) (own-link? v (list (car (string-split v ":" #:trim? #f)))) (link-scheme? (car (string-split v ":" #:trim? #f))) (not (regexp-match? #rx"[?#]" v))))
(provide
 (contract-out
  [start-sign-in (->* (sign-in-page? #:client string? #:then (-> (or/c sign-in-answer? sign-in-failure?) any))
                      (#:scope (or/c #f string?) #:more (listof (cons/c symbol? string?)) #:issuer (or/c #f string?)
                       #:by (or/c 'port answer-link?) #:path (and/c string? #px"^/[A-Za-z0-9/._~-]*$") #:seconds (and/c real? positive?))
                      sign-in?)]
  [sign-in? (-> any/c boolean?)]
  [sign-in-address (-> sign-in? string?)]
  [sign-in-cancel! (-> sign-in? void?)]
  [sign-in-answer? (-> any/c boolean?)]
  [sign-in-answer-code (-> sign-in-answer? string?)]
  [sign-in-answer-verifier (-> sign-in-answer? string?)]
  [sign-in-answer-redirect (-> sign-in-answer? string?)]
  [sign-in-form (-> sign-in-answer? string?)]
  [sign-in-failure? (-> any/c boolean?)]
  [sign-in-failure-why (-> sign-in-failure? (or/c 'cancelled 'late 'refused))]
  [sign-in-failure-message (-> sign-in-failure? (or/c #f string?))]))

(struct sign-in (address finish!))
;; None is transparent, so that a log doesn't show a code
(struct sign-in-answer (code verifier redirect client))
(struct sign-in-failure (why message) #:transparent)

(define (sign-in-cancel! s) ((sign-in-finish! s) (sign-in-failure 'cancelled #f)))
(define (sign-in-form a)
  (form `((grant_type . "authorization_code") (code . ,(sign-in-answer-code a)) (redirect_uri . ,(sign-in-answer-redirect a))
          (client_id . ,(sign-in-answer-client a)) (code_verifier . ,(sign-in-answer-verifier a)))))
(define (form fields) (parameterize ([current-alist-separator-mode 'amp]) (alist->form-urlencoded fields)))

(define (start-sign-in page #:client client #:then then #:scope [scope #f] #:more [more '()] #:issuer [issuer #f] #:by [by 'port] #:path [path "/"] #:seconds [seconds 300])
  (check-program 'start-sign-in)
  (define-values (state verifier) (values (fresh-token) (base64url (crypto-random-bytes 32))))
  (define helpers (make-custodian))
  (define listener (and (eq? by 'port) (parameterize ([current-custodian helpers]) (tcp-listen 0 8 #f "127.0.0.1"))))
  (define port (and listener (let-values ([(_a port _b _c) (tcp-addresses listener #t)]) port)))
  (define redirect (if port (format "http://127.0.0.1:~a~a" port path) by))
  (define address
    (string-append page (if (regexp-match? #rx"[?]" page) "&" "?")
                   (form (append `((response_type . "code") (client_id . ,client) (redirect_uri . ,redirect) (state . ,state)
                                   (code_challenge . ,(base64url (sha256-bytes (string->bytes/utf-8 verifier)))) (code_challenge_method . "S256"))
                                 (if scope `((scope . ,scope)) '())
                                 more))))
  (define waiting (make-semaphore 1))
  (define stop-links void)
  (define (finish! outcome)
    (when (semaphore-try-wait? waiting)
      (stop-links)
      (call-soon (lambda () (then outcome)))
      (custodian-shutdown-all helpers)))
  ;; the fields of an address that the browser was sent to -> an outcome, or #f for what is not this sign-in's
  (define (outcome fields)
    (define (field name) (let ([found (filter (lambda (f) (eq? (car f) name)) fields)]) (and (= (length found) 1) (cdar found))))
    (define-values (code problem) (values (field 'code) (field 'error)))
    (cond
      [(not (let ([came (field 'state)]) (and came (same-token? came state)))) #f]
      [(and issuer (not (equal? (field 'iss) issuer))) (sign-in-failure 'refused "The answer is not from the service that was asked.")]
      [problem (sign-in-failure 'refused (shortened (or (field 'error_description) problem)))]
      [(and code (positive? (string-length code))) (sign-in-answer code verifier redirect client)]
      [else #f]))
  (cond
    [listener
     (define places (make-semaphore 8))      ; so many at once
     (parameterize ([current-custodian helpers])
       (thread
        (lambda ()
          (let loop ()
            (semaphore-wait places)
            (define own (make-custodian))
            (define-values (in out) (parameterize ([current-custodian own]) (tcp-accept listener)))
            (define talk
              (parameterize ([current-custodian own])
                (thread (lambda ()
                          (with-handlers ([exn:fail? (lambda (e) (log-debug "rally: a browser's request failed: ~a" (exn-message e)))])
                            (define found (serve in out port path outcome))
                            (close-output-port out)
                            (when found (finish! found)))))))
            (thread (lambda () (sync/timeout 10 talk) (custodian-shutdown-all own) (semaphore-post places)))
            (loop)))))]
    [else
     (set! stop-links
           (take-links! (lambda (link)
                          (define m (regexp-match #rx"^([^?#]*)(?:[?]([^#]*))?" link))
                          (and (equal? (cadr m) redirect)
                               (let ([found (outcome (fields-of (or (caddr m) "")))]) (when found (finish! found)) #t)))))])
  (parameterize ([current-custodian helpers])
    (thread (lambda () (sleep seconds) (finish! (sign-in-failure 'late #f)))))
  (with-handlers ([exn:fail? (lambda (e) (when (semaphore-try-wait? waiting) (stop-links) (custodian-shutdown-all helpers)) (raise e))])
    (open-url address))
  (sign-in address finish!))

(define (base64url bs) (string-replace (string-replace (string-trim (bytes->string/latin-1 (base64-encode bs #"")) "=" #:repeat? #t) "+" "-") "/" "_"))
(define (fields-of query)
  (with-handlers ([exn:fail? (lambda (_) '())])
    (parameterize ([current-alist-separator-mode 'amp])
      (for/list ([f (in-list (form-urlencoded->alist query))]) (cons (car f) (or (cdr f) ""))))))
;; What a service says is shown to a person, so no line breaks and no end of it
(define (shortened s)
  (define line (string-normalize-spaces (regexp-replace* #px"\\p{C}" s " ")))
  (if (> (string-length line) 300) (string-append (substring line 0 300) "…") line))

;; ---- the browser's requests ---------------------------------------------------------------------------------------

;; Answers one request; -> the outcome that it brought, or #f. One that brings none gets no word of what waits here.
(define most-bytes 16384)
(define (serve in out port path outcome)
  (define lines
    (let loop ([left most-bytes] [found '()])
      (define line (read-limited-line in left))
      (cond [(not line) #f]
            [(equal? line #"") (reverse found)]
            [else (loop (- left (bytes-length line) 1) (cons line found))])))
  (define asked (and (pair? lines) (regexp-match #px"^GET (/[^ ?#]*)(?:[?]([^ #]*))? HTTP/1[.][01]$" (bytes->string/latin-1 (car lines)))))
  ;; a page elsewhere whose name leads to this computer sends its own name
  (define here? (and asked (member (format "127.0.0.1:~a" port) (for*/list ([l (in-list (cdr lines))] [m (in-value (regexp-match #px"^(?i:host):[ \t]*(.*?)[ \t]*$" (bytes->string/latin-1 l)))] #:when m) (cadr m)))))
  (define found (and here? (equal? (cadr asked) path) (outcome (fields-of (or (caddr asked) "")))))
  (define-values (status words)
    (if found
        (values "200 OK" (let ([a (current-application)]) (if a (word 'go-back-to (application-name a)) (word 'go-back))))
        (values "404 Not Found" "")))
  (define body (string->bytes/utf-8 (page words)))
  (write-string (string-append "HTTP/1.1 " status "\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: " (number->string (bytes-length body))
                               "\r\nCache-Control: no-store\r\nReferrer-Policy: no-referrer\r\nX-Content-Type-Options: nosniff\r\n"
                               "Content-Security-Policy: default-src 'none'; style-src 'unsafe-inline'; frame-ancestors 'none'\r\nConnection: close\r\n\r\n")
                out)
  (write-bytes body out)
  (flush-output out)
  found)
;; -> the line without its end, or #f when there is none within `most` bytes
(define (read-limited-line in most)
  (define line (open-output-bytes))
  (let loop ([left most])
    (define b (if (positive? left) (read-byte in) eof))
    (cond [(eof-object? b) #f]
          [(eqv? b 10) (regexp-replace #rx#"\r$" (get-output-bytes line) #"")]
          [else (write-byte b line) (loop (sub1 left))])))
(define (page words)
  (define safe (regexp-replace* #rx"[&<>]" words (lambda (c) (case c [("&") "&amp;"] [("<") "&lt;"] [else "&gt;"]))))
  (string-append "<!doctype html><meta charset=utf-8><meta name=viewport content=\"width=device-width\"><meta name=color-scheme content=\"light dark\"><title>" safe
                 "</title><p style=\"font:1.1rem system-ui,sans-serif;margin:20vh auto;max-width:30em;padding:1em;text-align:center\">" safe "</p>"))
