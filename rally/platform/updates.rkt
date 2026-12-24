#lang racket/base
;; Whether a newer version of a program is out (rally #349). The publisher keeps a small JSON file on the web, and a program
;; asks for it when it wants to; nothing here asks by itself, keeps a timer, or downloads and installs anything.
;;
;;   {"version": "1.2", "page": "https://example.org/tasks", "notes": "Lists can be printed."}
;;
;;   (define r (newer-release "1.1" "https://example.org/tasks/release.json"))   ; waits for the network: use a thread
;;   (when r (open-url (release-page r)))
;;
;; Only https, with the server's certificate checked, for the file and for the page: both decide what a person installs.
(require racket/contract/base racket/port racket/string json net/url (only-in net/url-connect current-https-protocol))
(provide
 (contract-out
  [struct release ([version version-number?] [page https?] [notes string?])]
  [newer-release (->* (version-number? https?) (#:timeout (>/c 0)) (or/c #f release?))]
  [read-release (-> input-port? release?)]
  [version-number? (-> any/c boolean?)]
  [version<? (-> version-number? version-number? boolean?)]))

(struct release (version page notes) #:transparent)

(define (https? v) (and (string? v) (regexp-match? #px"^https://[^\\s/]+" v)))
(define (version-number? v) (and (string? v) (regexp-match? #px"^[0-9]+([.][0-9]+)*$" v)))

;; By its numbers, so that 1.10 comes after 1.9, and 1.0 is 1.
(define (version<? a b)
  (define (numbers v) (map string->number (string-split v ".")))
  (let loop ([a (numbers a)] [b (numbers b)])
    (cond [(and (null? a) (null? b)) #f]
          [else
           (define-values (x y) (values (if (pair? a) (car a) 0) (if (pair? b) (car b) 0)))
           (or (< x y)
               (and (= x y) (loop (if (pair? a) (cdr a) '()) (if (pair? b) (cdr b) '()))))])))

(define most 65536)   ; bytes that are read of the file

(define (read-release in)
  (define v (with-handlers ([exn:fail:read? (lambda (_) #f)]) (read-json (make-limited-input-port in most #f))))
  (define (field name) (and (hash? v) (hash-ref v name #f)))
  (define notes (or (field 'notes) ""))
  (unless (and (version-number? (field 'version)) (https? (field 'page)) (string? notes))
    (error 'read-release "expected a JSON object with a version such as \"1.2\", an https page and, if any, notes as a string"))
  (release (field 'version) (field 'page) notes))

;; The release at the address when it is newer than `current`, else #f. Raises exn:fail when there is no answer within
;; `timeout` seconds, or none that can be read.
(define (newer-release current address #:timeout [timeout 20])
  (define custodian (make-custodian))
  (define answer (make-channel))
  (parameterize ([current-custodian custodian])
    (thread
     (lambda ()
       (channel-put answer
                    (with-handlers ([exn:fail? values])
                      (parameterize ([current-https-protocol 'secure])
                        (read-release (get address))))))))
  (define result (dynamic-wind void
                               (lambda () (sync/timeout timeout answer))
                               (lambda () (custodian-shutdown-all custodian))))
  (cond [(not result) (error 'newer-release "no answer in ~a seconds from ~a" timeout address)]
        [(exn? result) (raise result)]
        [(version<? current (release-version result)) result]
        [else #f]))

;; The body at the address, after redirections that stay on https.
(define (get address [redirections 5])
  (define-values (in headers) (get-pure-port/headers (string->url address) #:status? #t))
  (define status (cond [(regexp-match #px"^HTTP/\\S+ ([0-9]{3})" headers) => (lambda (m) (string->number (cadr m)))] [else #f]))
  (define location (cond [(regexp-match #px"(?i:\r\nlocation:)[ \t]*([^\r\n]+)" headers) => cadr] [else #f]))
  (cond
    [(eqv? status 200) in]
    [(and (memv status '(301 302 303 307 308)) location (positive? redirections))
     (define next (url->string (combine-url/relative (string->url address) (string-trim location))))
     (unless (https? next) (error 'newer-release "~a leads to an address without https: ~a" address next))
     (get next (sub1 redirections))]
    [else (error 'newer-release "~a answered ~a" address (or status "with no status"))]))
