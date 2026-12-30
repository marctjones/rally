#lang racket/base
;; A web page in a window of its own (layer 8; rally #673), with the system's web view: WebKit on macOS, WebView2 on Windows, WebKitGTK on Linux.
;;
;;   (open-web-page "https://docs.example.org/start" #:title "Help")    opens it and returns a web-page
;;   (open-web-text "<h1>...</h1>" #:title "Help")                      the same of a page that the program has as text
;;   (web-page-state p)       a signal: 'opening, 'open, 'browser (the person's browser has it), 'closed or 'failed
;;   (web-page-problem p)     why it is in the browser or failed, for a log
;;   (web-page-go! p address) (web-page-front! p) (web-page-close! p)
;;
;; The window is a program's of its own (platform/web-page.rkt), so nothing of a page or of a web view is in this process, and there is no way from a page
;; into the program. The page may go to the sites that it was given. Where it goes elsewhere, opens a window or loads a file down, that is refused and
;; #:on-refused hears the address. docs/DESIGN.md has the rest, with what can't be prevented.
;;
;; What the program says is a stranger's word: a line has a greatest length, an address is checked, and a line is read once the one before was dealt with,
;; so a page that tries things all the time keeps nobody else from the interface thread.
(require "../base/contract.rkt" racket/file racket/list racket/port racket/string
         "../base/open-url.rkt" "../base/own-program.rkt" "../base/web-page-program.rkt" (only-in "../tree/signal.rkt" signal signal-set! signal-peek signal?) (only-in "../tree/owner.rkt" check-program)
         (only-in "../tree/invoker.rkt" invoke-callback) (only-in "window.rkt" call-soon))

;; An address's site, as native/rally-webpage/src/sites.rs has it: "https://host" or "https://host:port" in small letters, or #f
(define (site-of address)
  (define m (regexp-match #px"^(?i:(https?))://([A-Za-z0-9._-]+|\\[[0-9A-Fa-f:.]+\\])(?::([0-9]{0,5}))?(?:[/?#]|$)" address))
  (and m
       (let ([scheme (string-downcase (cadr m))] [port (cadddr m)])
         (string-append scheme "://" (string-downcase (caddr m))
                        (if (or (not port) (member port (list "" (if (equal? scheme "https") "443" "80")))) "" (string-append ":" port))))))
(define longest-address 4000)
(define (web-address? v) (and (string? v) (<= (string-length v) longest-address) (not (regexp-match? #px"\\s|\\p{C}" v)) (site-of v) #t))
(define (web-site? v) (and (web-address? v) (regexp-match? #px"^[^/]*//[^/?#]*/?$" v)))
;; WebView2 takes no more than 2 MB as text, in two bytes a character
(define (web-text? v) (and (string? v) (<= (string-length v) 1000000)))
(define side/c (integer-in 100 10000))
(provide
 (contract-out
  [open-web-page (->i ([address web-address?])
                      (#:title [title string?] #:width [width side/c] #:height [height side/c] #:sites [sites (listof web-site?)]
                       #:on-refused [on-refused (-> string? any)] #:browser? [browser? boolean?])
                      [_ web-page?])]
  [open-web-text (->* (web-text?) (#:title string? #:width side/c #:height side/c #:sites (listof web-site?) #:on-refused (-> string? any)) web-page?)]
  [web-page? (-> any/c boolean?)]
  [web-page-state (-> web-page? signal?)]
  [web-page-problem (-> web-page? (or/c #f string?))]
  [web-page-go! (->i ([p web-page?] [address web-address?])
                     #:pre/name (p address) "the address is of a site that the page may go to" (and (member (site-of address) (web-page-sites p)) #t)
                     [_ void?])]
  [web-page-front! (-> web-page? void?)]
  [web-page-close! (-> web-page? void?)]))
(module+ checks (provide site-of current-web-page-starter))     ; rally-tests/rally-web-page-test.rkt

;; tell: sends a line to the program
(struct web-page (state [problem #:mutable] sites [tell #:mutable]))

(define (web-page-go! p address) ((web-page-tell p) (string-append "go " address)))
(define (web-page-front! p) ((web-page-tell p) "front"))
(define (web-page-close! p) ((web-page-tell p) "close"))

(define (open-web-page address #:title [title (caddr (regexp-match #rx"^([^/]*)//([^/?#]*)" address))] #:width [width 900] #:height [height 700]
                       #:sites [sites '()] #:on-refused [on-refused void] #:browser? [browser? #t])
  (check-program 'open-web-page)
  (open (string-append "go " address) title width height (cons address sites) on-refused (and browser? address)))
(define (open-web-text text #:title [title ""] #:width [width 900] #:height [height 700] #:sites [sites '()] #:on-refused [on-refused void])
  (check-program 'open-web-text)
  (open (string-append "text " (escaped text)) title width height sites on-refused #f))

(define (escaped s) (regexp-replace* #rx"[\\\n\r]" s (lambda (c) (case c [("\n") "\\n"] [("\r") "\\r"] [else "\\\\"]))))

;; For tests: what stands for start-web-page-program and its program. Without it the headless host starts nothing, and no browser either.
(define current-web-page-starter (make-parameter #f))

;; By raco rally-bundle, or by raco exe, whose modules have no file as their source
(define (packaged?)
  (define-values (program _folder) (own-program))
  (or (and program #t) (not (path? (variable-reference->module-source (#%variable-reference))))))

(define (open first-line title width height sites on-refused address-for-browser)
  (define allowed (remove-duplicates (map site-of sites)))
  (define p (web-page (signal 'opening #:name 'web-page) #f allowed void))
  (define (state! s) (signal-set! (web-page-state p) s))
  (define (fail! why) (set-web-page-problem! p why) (state! 'failed))
  ;; no page can be shown here: on the interface thread
  (define (cannot! why #:browser? [browser? #t])
    (cond
      [(and browser? address-for-browser)
       (set-web-page-problem! p why)
       (with-handlers ([exn:fail? (lambda (e) (fail! (string-append why "; and no browser opened: " (exn-message e))))])
         (open-url address-for-browser)
         (state! 'browser))]
      [else (fail! why)]))
  (define starter (current-web-page-starter))
  (define program (and (not starter) (web-page-program #:named? (not (packaged?)))))
  (cond
    [(and (not starter) (equal? (getenv "RALLY_HOST") "headless")) (call-soon (lambda () (cannot! #:browser? #f "the headless host shows no web page")))]
    [(not (or starter program)) (call-soon (lambda () (cannot! (string-append "the program that shows a page is not installed; the package rally-web-page brings it: " (optional-package-command "rally-web-page")))))]
    [else
     (define data (and (eq? (system-type 'os) 'windows) (make-temporary-directory "rally-page-~a")))      ; WebView2 wants a folder, by itself beside the program
     (define before `(,@(for/list ([s (in-list allowed)]) (string-append "site " s)) ,(string-append "title " (escaped title)) ,(format "size ~a ~a" width height)
                      ,@(if data (list (string-append "data " (escaped (path->string data)))) '()) ,first-line "open"))
     ;; Starting a program takes a moment, and one that hangs doesn't read: neither is the interface thread's to wait for
     (define pipe (make-channel))
     (define writer
       (thread (lambda ()
                 (define in (channel-get pipe))
                 (with-handlers ([exn:fail? void]) (let loop () (write-string (string-append (thread-receive) "\n") in) (flush-output in) (loop))))))
     (define stop! void)
     (define closing? #f)
     (define (tell! l) (thread-send writer l void))
     (for-each tell! before)
     (set-web-page-tell! p (lambda (l)
                             (when (and (equal? l "close") (not closing?))      ; asked to close, it does; or it is ended
                               (set! closing? #t)
                               (thread (lambda () (sleep 5) (stop!))))
                             (tell! l)))
     (thread
      (lambda ()
        (with-handlers ([exn:fail? (lambda (e) (call-soon (lambda () (cannot! (exn-message e)))))])
          (define-values (process out in err) (if starter (starter) (start-web-page-program program)))
          (set! stop! (lambda () (when process (subprocess-kill process #t))))
          (channel-put pipe in)
          (define last-words (box ""))
          (define listener (thread (lambda () (keep-last err last-words))))
          (hear p out (lambda () (sync/timeout 2 listener) (unbox last-words)) (lambda () closing?) stop! state! fail! cannot! on-refused)
          (when process (unless (sync/timeout 5 process) (stop!)))      ; it said that it was over
          (kill-thread writer)
          (close-output-port in) (close-input-port out)
          (when process (subprocess-wait process))
          (kill-thread listener) (close-input-port err)
          (when data (remove-soon data)))))])
  p)

;; Reads what the program says until it is gone
(define (hear p out last-words closing? stop! state! fail! cannot! on-refused)
  (define (on-interface-thread thunk)
    (define done (make-semaphore))
    (call-soon (lambda () (dynamic-wind void thunk (lambda () (semaphore-post done)))))
    (semaphore-wait done))
  (define patience (thread (lambda () (sleep 60) (stop!))))      ; the first page on a Windows machine took 7 s
  (let loop ([open? #f])
    (define line (read-short-line out))
    (define m (and line (regexp-match #rx"^([a-z]+) ?(.*)$" line)))
    (define-values (word rest) (if m (values (cadr m) (caddr m)) (values #f "")))
    (cond
      [(not line)
       (stop!)
       (define why (let ([said (last-words)]) (if (string=? said "") "the page's program ended" said)))
       (on-interface-thread (lambda () (cond [(closing?) (state! 'closed)] [open? (fail! why)] [else (cannot! why)])))]
      [(equal? word "open") (kill-thread patience) (on-interface-thread (lambda () (state! 'open))) (loop #t)]
      [(equal? word "closed") (on-interface-thread (lambda () (state! 'closed)))]
      [(equal? word "failed") (on-interface-thread (lambda () (if open? (fail! (short rest)) (cannot! (short rest)))))]
      [else
       (when (and (equal? word "refused") (web-address? rest)) (on-interface-thread (lambda () (invoke-callback on-refused rest #:name 'on-refused))))
       (loop open?)]))
  (kill-thread patience))

;; -> the line, or #f at the end and for one that is too long, after which nothing is believed
(define (read-short-line in)
  (define line (open-output-bytes))
  (let loop ([left (* 4 longest-address)])
    (define b (if (positive? left) (read-byte in) eof))
    (cond [(eof-object? b) #f]
          [(eqv? b 10) (string-trim (bytes->string/utf-8 (get-output-bytes line) #\?) "\r" #:left? #f)]
          [else (write-byte b line) (loop (sub1 left))])))
;; The web view's libraries write a good deal; the last line tells why the program didn't start
(define (keep-last err last-words)
  (with-handlers ([exn:fail? void])
    (let loop ()
      (define m (regexp-match #rx#"^[^\n]*" err 0 2000))      ; at most so many bytes of a line at a time
      (define l (short (bytes->string/utf-8 (car m) #\?)))
      (unless (string=? l "")
        (log-debug "rally: a web page's program: ~a" l)
        (set-box! last-words l))
      (define next (peek-byte err))
      (unless (eof-object? next)
        (when (eqv? next 10) (read-byte err))
        (loop)))))
;; For a log and for a person to read
(define (short s)
  (define line (string-normalize-spaces (regexp-replace* #px"\\p{C}" s " ")))
  (if (> (string-length line) 300) (string-append (substring line 0 300) "…") line))
;; Windows lets a folder go once the browser's processes are gone, a moment after ours
(define (remove-soon folder)
  (let loop ([n 20])
    (unless (with-handlers ([exn:fail? (lambda (_) #f)]) (delete-directory/files folder #:must-exist? #f) #t)
      (sleep 0.5)
      (if (positive? n) (loop (sub1 n)) (log-debug "rally: ~a stays behind" folder)))))
