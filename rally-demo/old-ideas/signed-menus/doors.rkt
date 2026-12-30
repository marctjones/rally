#lang racket/base
;; One library at three kinds of door: Gopher with what of Gopher+ reads, Gemini, and HTTP. This computer only.
;;
;; At each:  /PATH   /PATH@2   /PATH@2.item (what was signed)   /PATH@2.minisig   /.find   /.changes   /.index   /.key
;;           /.items/PATH, a menu and all that it names, as they were signed, in one answer. /.items is everything. That is what Gopher+ had, and can be checked
;; and over HTTP  /PATH@2.full, the whole of a paid text for who has a pass, and /.passes, where a subscriber makes and ends passes
;; Only HTTP can ask for something to be done, and shows what is not for everybody, to who has a token. Reading is always GET.
(require racket/contract/base racket/list racket/match racket/port racket/string racket/tcp openssl json net/uri-codec
         "item.rkt" "library.rkt" "action.rkt" "passes.rkt" "faces.rkt")
(provide
 (contract-out
  [struct door ([port port/c] [close! (-> any)])]
  [open-gopher (->* (library?) ((or/c 0 port/c)) door?)]
  [open-gemini (->* (library? path-string? path-string?) ((or/c 0 port/c)) door?)]           ; the certificate and its key
  [open-http (->* ((-> (or/c #f string?) (or/c #f library?)) desk?) ((or/c 0 port/c) #:passes passes?) door?)]))     ; a token, or #f for none, to what its holder sees
(define port/c (integer-in 1 65535))
(struct door (port close!))

(define (listen handle port)
  (define custodian (make-custodian))
  (parameterize ([current-custodian custodian])
    (define listener (tcp-listen port 16 #t "127.0.0.1"))
    (define-values (_h own _a _b) (tcp-addresses listener #t))
    (define room (make-semaphore 32))
    (thread
     (lambda ()
       (let loop ()
         (semaphore-wait room)
         (define one (make-custodian custodian))
         (define-values (in out) (parameterize ([current-custodian one]) (tcp-accept listener)))
         (define work (parameterize ([current-custodian one]) (thread (lambda () (with-handlers ([exn:fail? void]) (handle in out own))))))
         (thread (lambda () (sync/timeout 10 work) (custodian-shutdown-all one) (semaphore-post room)))
         (loop))))
    (door own (lambda () (custodian-shutdown-all custodian)))))
(define (line-of in) (define l (read-bytes-line (make-limited-input-port in 4000 #f) 'any)) (if (eof-object? l) "" (bytes->string/utf-8 l #\?)))

;; ---- what an address means, the same at every door
;; -> (cons 'edition e) (cons 'bytes b) (list 'list title abstract items) (list 'find top) or #f
(define (look lib address)
  (match address
    ["/.changes" (list 'list "Changes" "The newest version of each item, the latest first." (changes lib))]
    ["/.index" (list 'list "Everything here" "Every item with its abstract, to search without asking this site." (library-items lib))]
    ["/.key" (cons 'bytes (string->bytes/utf-8 (string-append "untrusted comment: the key of " (library-site lib) "\n" (library-key lib) "\n")))]
    ["/.items" (cons 'bytes (signed-items (map (lambda (i) (library-newest lib (item-path i))) (library-items lib))))]
    [(regexp #px"^/[.]items(/.*)$" (list _ path))
     (define e (library-newest lib path))
     (and e (equal? "menu" (item-type (edition-item e)))
          (cons 'bytes (signed-items (cons e (for/list ([l (in-list (menu-lines lib (edition-item e)))] #:when (entry? l)) (library-newest lib (item-path (entry-item l))))))))]
    [(regexp #px"^/[.]find(/.*)?$" (list _ top)) (list 'find (if (path/c top) top "/"))]
    [(regexp #px"^(/[^@]*)@(\\d{1,9})[.](item|minisig)$" (list _ path n kind))
     (define e (library-edition lib path (max 1 (string->number n))))
     (and e (= (string->number n) (item-version (edition-item e))) (cons 'bytes (if (equal? kind "item") (item-bytes (edition-item e)) (edition-signature e))))]
    [(regexp #px"^(/[^@]*)@(\\d{1,9})[.]full$" (list _ path n))
     (define e (library-edition lib path (max 1 (string->number n))))
     (and e (edition-full e) (= (string->number n) (item-version (edition-item e))) (cons 'full e))]
    [(regexp #px"^(/[^@]*)(?:@(\\d{1,9}))?$" (list _ path n)) (define e (library-edition lib path (and n (max 1 (string->number n))))) (and e (cons 'edition e))]
    [_ #f]))
(define (signed-items es) (jsexpr->bytes (for/list ([e (in-list es)]) (hasheq 'item (bytes->string/utf-8 (item-bytes (edition-item e))) 'signature (bytes->string/utf-8 (edition-signature e))))))
(define (found lib top words) (list (format "Search: ~a" (show-hidden words)) (let ([n (length (find-items lib words top))]) (format "~a item~a below ~a" n (if (= n 1) "" "s") top)) (find-items lib words top)))
(define (removed? e) (equal? "removed" (item-field (edition-item e) "State")))

;; ---- Gopher
(define (open-gopher lib [port 0])
  (define (answer in out port)
    (match-define (list* selector more) (regexp-split #rx"\t" (line-of in)))
    (define (say b) (write-bytes b out))
    (define (dotted s) (for ([l (in-list (string-split (string-trim s #rx"\r?\n" #:left? #f #:repeat? #t) #rx"\r?\n" #:trim? #f))]) (say (string->bytes/utf-8 (string-append (if (string-prefix? l ".") "." "") l "\r\n")))) (say #".\r\n"))
    ;; Gopher+ says how long the answer is, so that a cut one is known and nothing is changed on the way
    (define plus (and (pair? more) (regexp-match #rx"^[+!$]" (last more)) (last more)))
    (define (give s) (if plus (let ([b (if (bytes? s) s (string->bytes/utf-8 s))]) (say (string->bytes/utf-8 (format "+~a\r\n" (bytes-length b)))) (say b)) (if (bytes? s) (say s) (dotted s))))
    (define (nothing [why "There is nothing here."]) (if plus (say (string->bytes/utf-8 (format "--1\r\n1 <~a>\r\n~a\r\n.\r\n" (library-site lib) why))) (dotted (format "3~a\t\t127.0.0.1\t1" why))))
    (match (look lib (if (equal? selector "") "/" selector))
      [(cons 'edition (app edition-item i))
       (cond [(and plus (string-prefix? plus "!")) (give (gopher-attributes i port))]
             [(and plus (string-prefix? plus "$")) (if (equal? "menu" (item-type i)) (give (gopher-all-attributes lib i port)) (nothing "This is no menu."))]
             [(and plus (pair? more) (equal? "1" (last more))) (nothing "Nothing can be done over Gopher.")]
             [(equal? "menu" (item-type i)) (give (gopher-menu lib i port))]
             [else (give (gopher-text i))])]
      [(cons 'bytes b) (give b)]
      [(list 'list _ _ items) (give (gopher-list items port))]
      [(cons 'full _) (nothing "The whole text is not given out over Gopher.")]
      [(list 'find top) (give (gopher-list (third (found lib top (if (pair? more) (car more) ""))) port))]
      [_ (nothing)]))
  (listen (lambda (in out port) (answer in out port) (close-output-port out)) port))

;; ---- Gemini
(define (open-gemini lib certificate key [port 0])
  (define context (ssl-make-server-context 'secure))
  (ssl-load-certificate-chain! context certificate)
  (ssl-load-private-key! context key #f)
  (define (answer line port)
    (match (and (<= (string-length line) 1024) (regexp-match #px"^gemini://(localhost|127[.]0[.]0[.]1)(?::(\\d+))?(/[^?#]*)?(?:[?]([^#]*))?$" line))
      [(list _ _ p path query)
       #:when (equal? (if p (string->number p) 1965) port)
       (define (gem s) (values "20 text/gemini; charset=utf-8" (string->bytes/utf-8 s)))
       (match (look lib (or path "/"))
         [(cons 'edition e) (if (removed? e) (values "52 It was removed." #"") (gem (gemtext lib (edition-item e))))]
         [(cons 'bytes b) (values "20 application/octet-stream" b)]
         [(cons 'full _) (values "50 The whole text is only at the web address." #"")]
         [(list 'list t a items) (gem (list-gemtext t a items))]
         [(list 'find top) (if (and query (non-empty-string? query)) (gem (apply list-gemtext (found lib top (uri-decode query)))) (values "10 What to look for? The words are sent to this site." #""))]
         [_ (values "51 There is nothing here." #"")])]
      [_ (values "53 This is not served here." #"")]))
  (listen
   (lambda (in out port)
     (define-values (sin sout) (ports->ssl-ports in out #:mode 'accept #:context context #:close-original? #t))
     (define-values (status b) (answer (line-of sin) port))
     (write-string (string-append status "\r\n") sout) (write-bytes b sout)
     (close-output-port sout) (close-input-port sin))
   port))

;; ---- HTTP
(define (open-http library-of desk [port 0] #:passes [passes (new-passes (lambda (_) #f))])
  (define (answer in out port)
    (define asked (regexp-match #px"^([A-Z]+) (/[^ ?#]*)(?:[?]([^ #]*))? HTTP/1[.][01]$" (line-of in)))
    (define headers
      (let loop ([h (hash)] [n 0])
        (match (line-of in)
          ["" h]
          [(regexp #px"^([^:\\s]+):\\s*(.*?)\\s*$" (list _ k v)) #:when (< n 60) (loop (hash-set h (string-downcase k) v) (add1 n))]
          [_ (hash-set h "bad" "1")])))
    (define (header k) (hash-ref headers k ""))
    (define (reply status type s [more '()] #:head? [head? #f] #:private? [private? #f])
      (define b (if (bytes? s) s (string->bytes/utf-8 s)))
      (define tag (format "\"~a\"" (substring (digest-of b) 7 39)))
      (define same? (and (equal? status "200 OK") (equal? tag (header "if-none-match"))))
      (write-string (format "HTTP/1.1 ~a\r\n" (if same? "304 Not Modified" status)) out)
      (for ([p (in-list (append (list (cons "Content-Type" type) (cons "ETag" tag) (cons "Vary" "Accept, Authorization") (cons "Cache-Control" (if private? "no-store" "no-cache"))
                                      (cons "Content-Security-Policy" "default-src 'none'; style-src 'unsafe-inline'; form-action 'self'; frame-ancestors 'none'")
                                      (cons "Referrer-Policy" "same-origin")   ; with no-referrer a browser sends even this page's own form with Origin: null
                                      (cons "X-Content-Type-Options" "nosniff") (cons "Connection" "close"))
                                (if same? '() (list (cons "Content-Length" (bytes-length b)))) more))])
        (write-string (format "~a: ~a\r\n" (car p) (cdr p)) out))
      (write-string "\r\n" out)
      (unless (or same? head?) (write-bytes b out)))
    (define token (match (header "authorization") [(regexp #px"^Bearer (\\S+)$" (list _ t)) t] [_ #f]))
    (define pass? (and token (pass-good? passes token)))
    (define lib (library-of (if pass? #f token)))      ; a pass opens paid texts, and shows nothing else that others do not see
    ;; a page of another site that has its own name lead here, or that sends a form here, is refused
    (define here (list (format "127.0.0.1:~a" port) (format "localhost:~a" port)))
    (define strange? (or (not (member (header "host") here)) (and (hash-ref headers "origin" #f) (not (member (header "origin") (map (lambda (h) (string-append "http://" h)) here))))))
    (define page? (regexp-match? #rx"text/html" (header "accept")))
    (define (gone) (reply "404 Not Found" "text/plain; charset=utf-8" "There is nothing here.\n"))
    (define (form) (with-handlers ([exn:fail? (lambda (_) #f)])
                     (define n (string->number (header "content-length")))
                     (define b (and (exact-nonnegative-integer? n) (<= n 20000) (regexp-match? #rx"^application/x-www-form-urlencoded" (header "content-type")) (read-bytes n in)))
                     (and (bytes? b) (for/hash ([p (in-list (form-urlencoded->alist (bytes->string/utf-8 b)))]) (values (symbol->string (car p)) (or (cdr p) ""))))))
    (define (whole-number s low high) (define n (and (regexp-match? #px"^\\d{1,3}$" s) (string->number s))) (and n (<= low n high) n))
    (define (passes-page sent)
      (define reader (and sent (passes-reader passes (hash-ref sent "reader" ""))))
      (define made
        (match (and reader (hash-ref sent "do" ""))
          ["make" (match* ((hash-ref sent "under" "") (whole-number (hash-ref sent "texts" "") 1 100) (whole-number (hash-ref sent "days" "") 1 90))
                    [((? path/c under) (? values texts) (? values days)) (format "<p>Your pass, shown only this once. Put it into the program's settings, and never into a chat:</p><pre>~a</pre>" (make-pass! passes reader under texts days))]
                    [(_ _ _) "<p>It was not made: a place begins with /, there are 1 to 100 texts and 1 to 90 days.</p>"])]
          ["end" (end-pass! passes reader (hash-ref sent "pass" "")) "<p>That pass is ended.</p>"]
          [_ ""]))
      (define sign-in "<label>Your sign-in<br><input type=\"password\" name=\"reader\" required></label>")
      (reply (if (and sent (not reader)) "403 Forbidden" "200 OK") "text/html; charset=utf-8" #:private? #t
             (page "Passes"
               (string-append "<p><a href=\"/\">Start</a></p><h1>Passes</h1><p>A pass lets a program, such as an assistant, read some paid texts for you. It never gets your sign-in. We count what a pass is used for and don't keep which texts it were.</p>"
                 (if (and sent (not reader)) "<p>That sign-in is not known.</p>" made)
                 (if reader
                     (string-append "<ul>" (string-append* (for/list ([p (in-list (passes-of passes reader))])
                       (format "<li>~a: below ~a, ~a left, ~a days</li>" (car p) (escape (pass-under (cdr p))) (pass-left (cdr p)) (quotient (+ 86399 (- (pass-expires (cdr p)) (current-seconds))) 86400)))) "</ul>")
                     "")
                 (format "<h2>Make one, or see yours</h2><form method=\"post\">~a<label>Only below<br><input name=\"under\" value=\"/letter\"></label><label>How many texts<br><input name=\"texts\" value=\"10\"></label><label>For how many days<br><input name=\"days\" value=\"30\"></label><button name=\"do\" value=\"make\">Make a pass</button> <button name=\"do\" value=\"see\">Only show mine</button></form>" sign-in)
                 (format "<h2>End one</h2><form method=\"post\">~a<label>Which<br><input name=\"pass\" required></label><button name=\"do\" value=\"end\">End it</button></form>" sign-in)))))
    (match asked
      [_ #:when (or (not asked) (hash-ref headers "bad" #f)) (reply "400 Bad Request" "text/plain" "This is no request.\n")]
      [_ #:when strange? (reply "421 Misdirected Request" "text/plain" "This is not served here.\n")]
      [_ #:when (not lib) (reply "401 Unauthorized" "text/plain" "This token or pass is not known, or is over.\n" '(("WWW-Authenticate" . "Bearer")))]
      [(list _ "GET" "/.passes" _) (passes-page #f)]
      [(list _ "POST" "/.passes" _) (passes-page (or (form) (hash)))]
      [(list _ (and method (or "GET" "HEAD")) address query)
       (define head? (equal? method "HEAD"))
       (define-values (place form)
         (match address
           ["/llms.txt" (values "/" 'md)] [(regexp #rx"^(/.+)/llms.txt$" (list _ p)) (values p 'md)]
           [(regexp #rx"^(/[^.].*)[.]md$" (list _ p)) #:when (not (library-newest lib address)) (values p 'md)] [_ (values address (if page? 'html 'md))]))
       (define (show of-md of-html args more [status "200 OK"])
         (if (eq? form 'html) (reply status "text/html; charset=utf-8" (apply of-html args) more #:head? head?) (reply status "text/markdown; charset=utf-8" (apply of-md args) more #:head? head?)))
       (match (look lib place)
         [(cons 'edition (and e (app edition-item i)))
          (show markdown html (list lib i)
                (append (list (cons "Link" (format "<~a>; rel=\"alternate\"; type=\"text/markdown\", </llms.txt>; rel=\"describedby\"" (if (equal? "/" (item-path i)) "/llms.txt" (string-append (item-path i) ".md")))))
                        (if (item-field i "Usage") (list (cons "Content-Usage" (item-field i "Usage"))) '()))
                (if (removed? e) "410 Gone" "200 OK"))]
         [(cons 'bytes b) (reply "200 OK" "application/octet-stream" b #:head? head?)]
         [(cons 'full e)
          (cond [(not pass?) (reply "401 Unauthorized" "text/plain; charset=utf-8" (format "This is for: ~a. A subscriber makes a pass at /.passes.\n" (item-field (edition-item e) "Offer")) '(("WWW-Authenticate" . "Bearer")) #:head? head?)]
                [head? (reply "200 OK" "text/plain; charset=utf-8" "" #:head? #t #:private? #t)]
                [else (match (use-pass! passes token (item-path (edition-item e)))
                        [(? string? why) (reply "403 Forbidden" "text/plain; charset=utf-8" (string-append why "\n"))]
                        [left (reply "200 OK" "text/plain; charset=utf-8" (edition-full e) (list (cons "Pass-Left" left) (cons "Content-Usage" (item-field (edition-item e) "Usage" "train-ai=n"))) #:private? #t)])])]
         [(list 'list t a items) (show list-markdown list-html (list t a items) '())]
         [(list 'find top) (show list-markdown list-html (found lib top (match (assq 'q (form-urlencoded->alist (or query ""))) [(cons _ (? string? q)) q] [_ ""])) '())]
         [_ (gone)])]
      [(list _ "POST" "/.do" _)
       (define sent (or (form) (hash)))
       (match (commit desk (hash-ref sent "plan" "") (hash-ref sent "token" ""))
         [(cons 'done s) (if page? (reply "200 OK" "text/html; charset=utf-8" (page "Done" (format "<h1>Done</h1><p>~a</p><p><a href=\"/\">Start</a></p>" (escape s)))) (reply "200 OK" "application/json" (jsexpr->bytes (hasheq 'done s))))]
         [(cons 'refused s) (reply "409 Conflict" "application/json" (jsexpr->bytes (hasheq 'refused s)))])]
      [(list _ "POST" address _)
       (define answers (form))
       (match (look lib address)
         [(cons 'edition (and e (app edition-item i))) #:when (and answers (edition-full e) (equal? address (item-path i)))
          (if (passes-reader passes (hash-ref answers "reader" ""))
              (reply "200 OK" "text/html; charset=utf-8" (full-html i (edition-full e)) #:private? #t)
              (reply "403 Forbidden" "text/plain; charset=utf-8" "That sign-in is not known.\n"))]
         [(cons 'edition (app edition-item i)) #:when (and answers (equal? "action" (item-type i)) (equal? address (item-path i)))
          (match (prepare desk i (hash-ref answers ".action" "") (hash-remove answers ".action"))
            [(? string? why) (reply "422 Unprocessable Content" (if page? "text/plain; charset=utf-8" "application/json") (if page? why (jsexpr->bytes (hasheq 'refused why))))]
            [(plan text digest token expires)
             (if page?
                 (reply "200 OK" "text/html; charset=utf-8"
                        (page "Is this right?" (format "<h1>Is this right?</h1><p>Nothing has been done yet. This is exactly what will be.</p><pre>~a</pre><form method=\"post\" action=\"/.do\"><input type=\"hidden\" name=\"plan\" value=\"~a\"><input type=\"hidden\" name=\"token\" value=\"~a\"><button>Do it</button> <a href=\"~a\">No</a></form>" (escape text) digest token address)))
                 (reply "200 OK" "application/json" (jsexpr->bytes (hasheq 'plan text 'digest digest 'token token 'expires expires))))])]
         [_ (gone)])]
      [_ (reply "405 Method Not Allowed" "text/plain" "Only GET, HEAD and POST.\n")]))
  (listen (lambda (in out port) (answer in out port) (close-output-port out)) port))
