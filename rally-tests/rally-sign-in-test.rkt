#lang racket/base
;; Signing in through the person's browser (windows/sign-in.rkt, #672), with a stand-in for the browser and the service: what the opener is given is read
;; as a service reads it, and answered as a browser that the service sends back does.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/list racket/match racket/port racket/string racket/tcp net/uri-codec net/url net/base64
         (submod "../rally/private/windows/sign-in.rkt" checked) "../rally/private/windows/application.rkt" "../rally/private/windows/window.rkt" "../rally/private/mechanisms/layout.rkt"
         "../rally/platform/files.rkt")

(define opened #f)
(define (opener open) (make-files-backend #:name 'browser #:trash! void #:reveal! void #:open-file void #:open-url open #:cloud-only? (lambda (_) #f) #:watch void))
(current-files-backend (opener (lambda (u) (set! opened u))))
(define (asked) (url-query (string->url opened)))
(define (field name) (cdr (assq name (asked))))

;; -> the first line of the answer and its page
(define (browser-goes-to address #:host [host #f] #:method [method "GET"])
  (define u (string->url address))
  (define-values (in out) (tcp-connect (url-host u) (url-port u)))
  (fprintf out "~a ~a HTTP/1.1\r\nHost: ~a\r\nUser-Agent: test\r\n\r\n" method (regexp-replace #rx"^http://[^/]*" address "") (or host (format "~a:~a" (url-host u) (url-port u))))
  (flush-output out)
  (define said (port->string in))
  (close-input-port in) (close-output-port out)
  said)
(define (back fields) (string-append (field 'redirect_uri) "?" (parameterize ([current-alist-separator-mode 'amp]) (alist->form-urlencoded fields))))

(define (by-name options) (sort options keyword<? #:key car))
;; Runs body on the interface thread's side while an application has a window; -> the outcomes
(define (outcomes-of body #:schemes [schemes '()] . more)
  (define outcomes '())
  (define others '())
  (define w #f)
  (run-application
   #:id "org.rally.sign-in" #:name "Notes & Co" #:one-copy? #f #:link-schemes schemes #:on-link (lambda (l) (set! others (cons l others)))
   (lambda (_files)
     (unless w
       (set! w (open-window (column) #:width 100))
       (define s (keyword-apply start-sign-in (map car (by-name more)) (map cdr (by-name more)) (list "https://id.example.org/authorize?tenant=7") #:client "abc" #:then (lambda (o) (set! outcomes (cons o outcomes)))))
       (thread (lambda ()
                 (dynamic-wind void
                               (lambda () (body s) (let loop ([n 300]) (when (and (null? outcomes) (positive? n)) (sleep 0.1) (loop (sub1 n)))) (sleep 0.05))
                               (lambda () (call-soon (lambda () (window-close! w))))))))))
  (values outcomes others))

(test-case "the address asks as RFC 6749 and 7636 say, and the answer comes back once"
  (define page #f)
  (define-values (outcomes _others)
    (outcomes-of (lambda (s)
                   (check-equal? (sign-in-address s) opened)
                   (check-equal? (map (lambda (k) (field k)) '(tenant response_type client_id scope code_challenge_method prompt)) '("7" "code" "abc" "notes read" "S256" "consent"))
                   (check-regexp-match #px"^http://127[.]0[.]0[.]1:[0-9]+/done$" (field 'redirect_uri))
                   (set! page (browser-goes-to (back `((code . "a b&c") (state . ,(field 'state)))))))
                 (cons '#:more '((prompt . "consent"))) (cons '#:path "/done") (cons '#:scope "notes read")))
  (match outcomes
    [(list (? sign-in-answer? a))
     (check-equal? (sign-in-answer-code a) "a b&c")
     (check-equal? (sign-in-answer-redirect a) (field 'redirect_uri))
     (define challenge (string-replace (string-replace (string-trim (bytes->string/latin-1 (base64-encode (sha256-bytes (string->bytes/latin-1 (sign-in-answer-verifier a))) #"")) "=" #:repeat? #t) "+" "-") "/" "_"))
     (check-equal? (field 'code_challenge) challenge)
     (check-true (>= (string-length (sign-in-answer-verifier a)) 43))
     (define form (parameterize ([current-alist-separator-mode 'amp]) (form-urlencoded->alist (sign-in-form a))))
     (check-equal? (map car form) '(grant_type code redirect_uri client_id code_verifier))
     (check-equal? (cdr (assq 'code form)) "a b&c")
     (check-false (regexp-match? #rx"a b&c" (format "~s" a)) "a log does not show the code")])
  (check-regexp-match #rx"^HTTP/1.1 200 " page)
  (check-regexp-match #rx"go back to Notes &amp; Co" page)
  (check-regexp-match #rx"no-store" page))

(test-case "what is not this sign-in's is turned away, and the waiting goes on"
  (define-values (outcomes _others)
    (outcomes-of (lambda (s)
                   (define state (field 'state))
                   (define right (back `((code . "yes") (state . ,state))))
                   (for ([wrong (list (back '((code . "stolen"))) (back '((code . "stolen") (state . "guess"))) (back `((code . "a") (code . "b") (state . ,state)))
                                      (back `((state . ,state))) (string-replace right "/?" "/other?") (field 'redirect_uri))])
                     (check-regexp-match #rx"^HTTP/1.1 404 " (browser-goes-to wrong)))
                   (check-regexp-match #rx"^HTTP/1.1 404 " (browser-goes-to right #:host "evil.example:80"))
                   (check-regexp-match #rx"^HTTP/1.1 404 " (browser-goes-to right #:method "POST"))
                   ;; one that sends nothing, and one that never ends its line, hold up nobody
                   (define u (string->url right))
                   (for ([_ 3]) (tcp-connect "127.0.0.1" (url-port u)))
                   (define-values (_in out) (tcp-connect "127.0.0.1" (url-port u)))
                   (with-handlers ([exn:fail? void]) (write-bytes (make-bytes 100000 65) out) (flush-output out))
                   (check-regexp-match #rx"^HTTP/1.1 200 " (browser-goes-to right)))))
  (check-equal? (map sign-in-answer-code outcomes) '("yes")))

(test-case "a refusal, a wrong issuer, giving up and time all end it"
  (define (why body . more) (define-values (o _) (apply outcomes-of body more)) (map (lambda (f) (list (sign-in-failure-why f) (sign-in-failure-message f))) o))
  (check-equal? (why (lambda (_) (browser-goes-to (back `((error . "access_denied") (error_description . "The person\nsaid no") (state . ,(field 'state))))))) '((refused "The person said no")))
  (check-match (why (lambda (_) (browser-goes-to (back `((code . "x") (iss . "https://other.example") (state . ,(field 'state)))))) (cons '#:issuer "https://id.example.org")) (list (list 'refused (? string?))))
  (define port #f)
  (check-equal? (why (lambda (s) (set! port (url-port (string->url (field 'redirect_uri)))) (sign-in-cancel! s) (sign-in-cancel! s))) '((cancelled #f)))
  (check-exn exn:fail:network? (lambda () (tcp-connect "127.0.0.1" port)) "nothing listens any more")
  (check-equal? (why void (cons '#:seconds 0.2)) '((late #f))))

(test-case "the answer may come by a link of the program's own, which the program does not see"
  (define-values (outcomes others)
    (outcomes-of #:schemes '("org.example.notes")
                 (lambda (_)
                   (check-equal? (field 'redirect_uri) "org.example.notes:/in")
                   (headless-open-files! '() #:links (list "org.example.notes:/in?code=a&state=guess" "org.example.notes:today" (back `((code . "yes") (state . ,(field 'state)))))))
                 (cons '#:by "org.example.notes:/in")))
  (check-equal? (map sign-in-answer-code outcomes) '("yes"))
  (check-equal? others '("org.example.notes:today")))

(test-case "a page that is not a service's is refused, and a browser that can't be opened leaves nothing behind"
  (for ([bad '("http://id.example.org/a" "https://id.example.org/a#b" "file:///etc/passwd" "javascript:x" "https://me@id.example.org/" "notes")])
    (check-exn exn:fail:contract? (lambda () (start-sign-in bad #:client "a" #:then void)) bad))
  (parameterize ([current-files-backend (opener (lambda (u) (set! opened u) (error "no browser")))])
    (check-exn #rx"no browser" (lambda () (start-sign-in "https://id.example.org/" #:client "a" #:then void))))
  (check-exn exn:fail:network? (lambda () (tcp-connect "127.0.0.1" (url-port (string->url (field 'redirect_uri)))))))
