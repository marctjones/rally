#lang racket/base
;; Gopher, as RFC 1436 has it: a client sends one line and gets a menu or a text, and that is all. Any Gopher client can read what this
;; serves:  curl gopher://127.0.0.1:7070/
;;
;; The server listens on this computer only. There is no password: whoever runs a program on this computer can read what is served, so
;; serve only what may be read, and only while the person wants it. Nothing can be changed through it.
(require racket/contract/base racket/list racket/match racket/port racket/string racket/tcp)
(provide
 (contract-out
  [struct item ([type item-type/c] [label string?] [selector string?] [host (or/c #f string?)] [port (or/c #f port/c)] [box (or/c #f (list/c natural/c natural/c natural/c natural/c))])]
  [menu (-> string? string? item?)] [document (-> string? string? item?)] [search (-> string? string? item?)] [info (-> string? item?)]
  [boxed (-> item? natural/c natural/c natural/c natural/c item?)]
  [struct address ([host string?] [port port/c] [type item-type/c] [selector string?] [query string?])]
  [address->string (-> address? string?)]
  [string->address (-> string? (or/c #f address?))]
  [this-computer? (-> string? boolean?)]
  [item-address (-> item? address? address?)]
  [serve (->* ((-> string? string? (or/c #f string? (listof item?)))) (#:port (or/c 0 port/c)) server?)]
  [server? (-> any/c boolean?)] [server-port (-> server? port/c)] [server-close! (-> server? void?)]
  [fetch (->* (address?) (#:seconds (>/c 0)) (or/c string? (listof item?)))])
 port/c item-type/c)

(define port/c (integer-in 1 65535))
(define natural/c exact-nonnegative-integer?)
(define item-type/c (or/c 'text 'menu 'search 'info 'error 'other))
(define letters '((text . "0") (menu . "1") (error . "3") (search . "7") (info . "i")))
(define (type->letter t) (cond [(assq t letters) => cdr] [else "9"]))
(define (letter->type s) (or (for/first ([l (in-list letters)] #:when (equal? s (cdr l))) (car l)) 'other))

;; host and port: #f for the server that gives it.
;; box: #f, or (list row column width lines): where the line, "Label: value", stands on a form of 12 columns. It goes in a field after the
;; four of Gopher. Other clients leave out what they don't know, and show the same form as lines.
(struct item (type label selector host port box) #:transparent)
(define (menu label selector) (item 'menu label selector #f #f #f))
(define (document label selector) (item 'text label selector #f #f #f))
(define (search label selector) (item 'search label selector #f #f #f))
(define (info label) (item 'info label "" #f #f #f))
(define (boxed i row column width lines) (struct-copy item i [box (list row column width lines)]))
(define (box->field b) (if b (list (string-join (cons "box" (map number->string b)) " ")) '()))
(define (fields->box more)
  (for/or ([f (in-list more)])
    (match (regexp-match #px"^box (\\d{1,3}) (\\d{1,2}) (\\d{1,2}) (\\d{1,2})$" f)
      [(list _ (app string->number row) (app string->number column) (app string->number width) (app string->number lines))
       (and (<= 1 width) (<= (+ column width) 12) (<= 1 lines) (list row column width lines))]
      [_ #f])))

(struct address (host port type selector query) #:transparent)
(define (this-computer? host) (and (member host '("127.0.0.1" "localhost")) #t))
(define (address->string a)
  (match-define (address host port type selector query) a)
  (format "gopher://~a:~a/~a~a~a" host port (type->letter type) selector (if (string=? query "") "" (string-append "?" query))))
(define (string->address s)
  (match (regexp-match #px"^(?:gopher://)?([A-Za-z0-9.-]+)(?::(\\d{1,5}))?(?:/(?:([0-9a-zA-Z])([^?\t\r\n]*)(?:[?]([^\t\r\n]*))?)?)?$" (string-trim s))
    [(list _ host port letter selector query)
     (define n (if port (string->number port) 70))
     (and (<= 1 n 65535) (address host n (if letter (letter->type letter) 'menu) (or selector "") (or query "")))]
    [_ #f]))
(define (item-address i from) (address (or (item-host i) (address-host from)) (or (item-port i) (address-port from)) (item-type i) (item-selector i) ""))

;; One line of a menu holds no tab and no line break, and no letter that would move or hide others.
(define (clean s) (regexp-replace* #px"(?:\\p{Cc}|\\p{Cf})+" s " "))

;; ---- the server -------------------------------------------------------------------------------------

(struct server (port custodian))
(define most-clients 16)
(define seconds-for-one 10)

;; answer: gets the selector and what is searched for, and gives a menu, a text, or #f where there is nothing. It runs on a thread of its own.
(define (serve answer #:port [port 0])
  (define custodian (make-custodian))
  (parameterize ([current-custodian custodian])
    (define listener (tcp-listen port 8 #t "127.0.0.1"))
    (define-values (_host own _h _p) (tcp-addresses listener #t))
    (define room (make-semaphore most-clients))
    (thread
     (lambda ()
       (let loop ()
         (semaphore-wait room)
         (define one (make-custodian))
         (parameterize ([current-custodian one])
           (define-values (in out) (tcp-accept listener))
           (define work (thread (lambda () (with-handlers ([exn:fail? void]) (answer-one answer in out own)))))
           ;; a client that says nothing, or reads nothing, is let go
           (parameterize ([current-custodian custodian])
             (thread (lambda () (sync/timeout seconds-for-one work) (custodian-shutdown-all one) (semaphore-post room)))))
         (loop))))
    (server own custodian)))
(define (server-close! s) (custodian-shutdown-all (server-custodian s)))

(define (answer-one answer in out port)
  (define line (read-bytes-line (make-limited-input-port in 2000 #f) 'any))
  (unless (eof-object? line)
    (define parts (string-split (bytes->string/utf-8 line #\?) "\t" #:trim? #f))
    (define r (with-handlers ([exn:fail? (lambda (_) (list (item 'error "Something went wrong here." "" #f #f #f)))])
                (answer (if (pair? parts) (car parts) "") (if (and (pair? parts) (pair? (cdr parts))) (cadr parts) ""))))
    (define (line! s) (write-string s out) (write-string "\r\n" out))
    (match r
      [(? string?) (for ([l (in-list (regexp-split #rx"\r?\n" r))]) (line! (if (string-prefix? l ".") (string-append "." l) l)))]
      [_ (for ([i (in-list (or r (list (item 'error "There is nothing here." "" #f #f #f))))])
           (line! (string-append (type->letter (item-type i)) (string-join (list* (clean (item-label i)) (clean (item-selector i)) (or (item-host i) "127.0.0.1") (number->string (or (item-port i) port)) (box->field (item-box i))) "\t"))))])
    (line! "."))
  (flush-output out)
  (close-output-port out))

;; ---- the client -------------------------------------------------------------------------------------

(define most-bytes 1000000)
;; Gives a menu or a text, or raises with what is wrong in words for the person. What comes is a stranger's: it is cut, cleaned and only shown.
(define (fetch a #:seconds [seconds 5])
  (define custodian (make-custodian))
  (define result #f)
  (define where (format "~a:~a" (address-host a) (address-port a)))
  (define work
    (parameterize ([current-custodian custodian])
      (thread
       (lambda ()
         (set! result
               (with-handlers ([exn:fail:network? (lambda (_) (cons 'failed (format "Nobody answers at ~a. Is that program running, and does it share?" where)))]
                               [exn:fail? (lambda (e) (cons 'failed (exn-message e)))])
                 (define-values (in out) (tcp-connect (address-host a) (address-port a)))
                 (write-string (string-append (address-selector a) (if (eq? 'search (address-type a)) (string-append "\t" (clean (address-query a))) "") "\r\n") out)
                 (flush-output out)
                 (define got (read-bytes (add1 most-bytes) in))
                 (define bytes (if (eof-object? got) #"" got))
                 (when (> (bytes-length bytes) most-bytes) (error "It is too long to show."))
                 (cons 'came (bytes->string/utf-8 bytes #\?))))))))
  (define in-time? (sync/timeout seconds work))
  (custodian-shutdown-all custodian)
  (match (if in-time? result (cons 'failed (format "~a takes too long to answer." where)))
    [(cons 'failed why) (raise-user-error why)]
    [(cons 'came s) (define lines (until-dot (regexp-split #rx"\r?\n" s)))
                    (if (eq? 'text (address-type a))
                        (string-join (for/list ([l (in-list lines)]) (clean-text (if (string-prefix? l "..") (substring l 1) l))) "\n")
                        (filter-map parse-item lines))]))
(define (clean-text l) (regexp-replace* #px"(?:\\p{Cc}|\\p{Cf})" (string-replace l "\t" "    ") ""))
(define (until-dot lines) (takef (if (and (pair? lines) (equal? "" (last lines))) (drop-right lines 1) lines) (lambda (l) (not (equal? l ".")))))
(define (parse-item line)
  (match (and (positive? (string-length line)) (string-split (substring line 1) "\t" #:trim? #f))
    [(list label selector host port more ...)
     (define n (string->number (string-trim port)))
     (define type (letter->type (substring line 0 1)))
     (cond [(memq type '(info error)) (item type (clean label) "" #f #f (fields->box more))]
           [(and (exact-integer? n) (<= 1 n 65535) (regexp-match? #px"^[A-Za-z0-9.-]+$" host)) (item type (clean label) selector host n (fields->box more))]
           [else #f])]
    [_ #f]))
