#lang racket/base
;; A web page in a window of its own (windows/web-page.rkt, #673): what the program is told, what is made of what it says, and, where a screen and the program
;; are there, a page that tries what it must not. On a person's own Mac no window may open: that part runs on Linux and on GitHub's machines only.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/port racket/string racket/tcp
         (submod "../rally/private/windows/web-page.rkt" checked) (submod "../rally/private/windows/web-page.rkt" checks)
         "../rally/private/windows/application.rkt" "../rally/private/windows/window.rkt" "../rally/private/mechanisms/layout.rkt" (only-in "../rally/private/tree/signal.rkt" signal-peek)
         "../rally/platform/files.rkt" "../rally/platform/web-page.rkt")

(define opened '())
(define (browser #:works? [works? #t])
  (current-files-backend (make-files-backend #:name 'browser #:trash! void #:reveal! void #:open-file void #:cloud-only? (lambda (_) #f) #:watch void
                                             #:open-url (lambda (u) (unless works? (error "no browser")) (set! opened (cons u opened))))))
(browser)

;; Runs open on the interface thread while an application has a window, and body beside it with what open gave
(define (with-page open body)
  (define w #f)
  (define failure #f)
  (run-application
   #:id "org.rally.web-page" #:name "Pages" #:one-copy? #f
   (lambda (_files)
     (unless w
       (set! w (open-window (column) #:width 100))
       (define p (open))
       (thread (lambda ()
                 (with-handlers ([void (lambda (e) (set! failure e))]) (body p))
                 (web-page-close! p)
                 (call-soon (lambda () (window-close! w))))))))
  (when failure (raise failure)))
(define (state p) (call-now (lambda () (signal-peek (web-page-state p)))))   ; a signal is read on the interface thread
(define-syntax-rule (wait-for what more ...) (wait-until (lambda () what) more ...))      ; what is worked out when it is told
(define (wait-until what ok? #:seconds [seconds 10])
  (let loop ([n (* 50 seconds)])
    (cond [(ok?) (void)] [(zero? n) (error 'wait-for "never: ~a" (what))] [else (sleep 0.02) (loop (sub1 n))])))
(define (wait-state p s #:seconds [seconds 10]) (wait-for (format "~a, but ~a: ~a" s (state p) (web-page-problem p)) (lambda () (eq? (state p) s)) #:seconds seconds))

;; ---- with a stand-in for the program --------------------------------------------------------------------------

;; -> a starter, the lines that the program was told, and what makes it say one, or end with #f
(define (stand-in)
  (define-values (told-in told-out) (make-pipe))
  (define-values (say-in say-out) (make-pipe))
  (define-values (err-in err-out) (make-pipe))
  (define told '())
  (define reader (thread (lambda () (for ([l (in-lines told-in)]) (set! told (cons l told))))))
  (values (lambda () (values #f say-in told-out err-in))
          (lambda () (reverse told))
          (lambda (l #:error [e #f])
            (when e (write-string e err-out))
            (cond [l (write-string (string-append l "\n") say-out)] [else (close-output-port err-out) (close-output-port say-out)]))))
(define-syntax-rule (with-stand-in (told say!) open body ...)
  (let-values ([(starter told say!) (stand-in)])
    (set! opened '())
    (with-page (lambda () (parameterize ([current-web-page-starter starter]) open)) (lambda (p) (body ... p) (void)))))
(define-syntax-rule (page-test name open (p told say!) body ...)
  (test-case name (with-stand-in (told say!) open (lambda (p) body ...))))

(test-case "an address has the site that a browser gives it"
  (for ([c (in-list '(("https://docs.example.org/a?b#c" "https://docs.example.org") ("HTTPS://Docs.Example.org" "https://docs.example.org") ("https://example.org:443/" "https://example.org")
                      ("http://example.org:443/" "http://example.org:443") ("http://127.0.0.1:8080/x" "http://127.0.0.1:8080") ("http://[::1]:80/" "http://[::1]")
                      ("https://example.org?u=https://other.org" "https://example.org")
                      ("about:blank" #f) ("file:///etc/passwd" #f) ("javascript:alert(1)" #f) ("https://" #f) ("https:///a" #f) ("https://docs.example.org@other.org/" #f)
                      ("https://docs.example.org\\@other.org/" #f) ("https://a b/" #f) ("ftp://example.org/" #f) ("https://:80/" #f)))])
    (check-equal? (site-of (car c)) (cadr c) (car c))))

(page-test "the program is told the sites, the window and the address, and then what the program asks"
           (open-web-page "https://Docs.example.org/start" #:title "Help\nand more" #:width 500 #:height 400 #:sites '("https://other.example.org/"))
           (p told say!)
  (check-eq? (state p) 'opening)
  (wait-for "told" (lambda () (member "open" (told))))
  (check-equal? (filter (lambda (l) (not (string-prefix? l "data "))) (told))
                '("site https://docs.example.org" "site https://other.example.org" "title Help\\nand more" "size 500 400" "go https://Docs.example.org/start" "open"))
  (say! "open") (wait-state p 'open)
  (web-page-go! p "https://other.example.org/x")
  (check-exn exn:fail:contract? (lambda () (web-page-go! p "https://third.example.org/")))
  (check-exn exn:fail:contract? (lambda () (web-page-go! p "https://other.example.org/\nclose")))
  (web-page-front! p)
  (web-page-close! p)
  (wait-for "asked to close" (lambda () (member "close" (told))))
  (check-equal? (take-right (told) 3) '("go https://other.example.org/x" "front" "close"))
  (say! "closed") (wait-state p 'closed)
  (check-equal? opened '()))

(page-test "a text of the program's goes to no site and never to the browser" (open-web-text "<p>a\\b\n</p>" #:title "T") (p told say!)
  (wait-for "told" (lambda () (member "open" (told))))
  (check-equal? (filter (lambda (l) (regexp-match? #rx"^(site|text|go)" l)) (told)) '("text <p>a\\\\b\\n</p>"))
  (say! "failed this system can't") (wait-state p 'failed)
  (check-equal? (web-page-problem p) "this system can't")
  (check-equal? opened '()))

(page-test "what can't be shown here goes to the person's browser" (open-web-page "https://example.org/a") (p told say!)
  (say! "failed bubblewrap is not allowed") (wait-state p 'browser)
  (check-equal? opened '("https://example.org/a"))
  (check-equal? (web-page-problem p) "bubblewrap is not allowed"))
(page-test "also when the program doesn't start at all" (open-web-page "https://example.org/a") (p told say!)
  (say! #f #:error "libwebkit2gtk-4.1.so.0: cannot open shared object file\n") (wait-state p 'browser)
  (check-regexp-match #rx"libwebkit2gtk" (web-page-problem p)))
(page-test "or only the problem is told" (open-web-page "https://example.org/a" #:browser? #f) (p told say!)
  (say! "failed reason") (wait-state p 'failed)
  (check-equal? opened '()))
;; Something else in the program's place, or the program led astray by a page
(define told-of 0)
(page-test "what the program says is not believed blindly, and keeps nobody waiting"
           (open-web-page "https://docs.example.org/" #:on-refused (lambda (a) (check-regexp-match #rx"^https?://[^ ]+$" a) (set! told-of (add1 told-of))))
           (p told say!)
  (say! "open") (wait-state p 'open)
  (for ([l (in-list '("refused javascript:alert(1)" "refused file:///etc/passwd" "refused https://a.org/ b" "refused" "" "OPEN" "browser https://a.org/" "go https://a.org/" "\0\1\2"))]) (say! l))
  (define flood (thread (lambda () (for ([i 3000]) (say! (format "refused https://a.org/~a" i))))))
  (define slowest
    (for/fold ([slowest 0]) ([_ 50])
      (define began (current-inexact-milliseconds))
      (define turn (make-semaphore))
      (call-soon (lambda () (semaphore-post turn)))
      (semaphore-wait turn)
      (max slowest (- (current-inexact-milliseconds) began))))
  (thread-wait flood)
  (wait-for "all of them" (lambda () (= told-of 3000)))
  (check-true (< slowest 500) (format "~a ms" slowest))
  (check-eq? (state p) 'open)
  (check-equal? opened '())
  (say! (make-string 200000 #\a))      ; a line without an end
  (wait-state p 'failed)
  (check-equal? opened '()))
(page-test "why it failed is a short line" (open-web-page "https://docs.example.org/" #:browser? #f) (p told say!)
  (say! (string-append "failed " "one\ttwo\e[31m " (make-string 5000 #\w)))
  (wait-state p 'failed)
  (check-regexp-match #px"^one two \\[31m w+…$" (web-page-problem p))
  (check-true (< (string-length (web-page-problem p)) 310)))

(test-case "a browser that doesn't open either is a failure"
  (browser #:works? #f)
  (with-stand-in (told say!) (open-web-page "https://example.org/a") (lambda (p) (say! "failed reason") (wait-state p 'failed) (check-regexp-match #rx"reason.*no browser" (web-page-problem p))))
  (browser))
(page-test "a page that was open doesn't come up in the browser when it ends" (open-web-page "https://example.org/a") (p told say!)
  (say! "open") (wait-state p 'open)
  (say! "failed the page's process ended") (wait-state p 'failed)
  (check-equal? opened '()))

(define refused '())
(page-test "what was refused is told, when it is an address" (open-web-page "https://example.org/a" #:on-refused (lambda (a) (set! refused (cons a refused)) (when (= (length refused) 1) (error "the program's mistake")))) (p told say!)
  (say! "open")
  (for ([l '("refused https://other.org/x" "refused javascript:alert(1)" "refused file:///etc/passwd" "refused" "nonsense" "refused https://other.org/y")]) (say! l))
  (wait-for "two" (lambda () (= (length refused) 2)))
  (check-equal? refused '("https://other.org/y" "https://other.org/x"))
  (check-eq? (state p) 'open)
  (say! (string-append "refused https://other.org/" (make-string 20000 #\a)))
  (wait-state p 'failed))      ; nothing is believed after a line without an end

(test-case "without a starter the headless host shows nothing, and an owner may not ask"
  (set! opened '())
  (with-page (lambda () (open-web-page "https://example.org/a")) (lambda (p) (wait-state p 'failed)))
  (check-equal? opened '())
  (for ([bad '("file:///etc/passwd" "example.org" "https://a@b.org/" "https://example.org/a b")]) (check-exn exn:fail:contract? (lambda () (open-web-page bad)) bad)))

;; ---- with the program itself -----------------------------------------------------------------------------------

(define os (system-type 'os))
(define shows? (and (web-page-program) (if (eq? os 'unix) (or (getenv "DISPLAY") (getenv "WAYLAND_DISPLAY")) (getenv "GITHUB_ACTIONS")) #t))
(unless shows? (printf "The program itself is not tried: ~a\n" (if (web-page-program) "no window may open here" "it is not here")))

;; A server on this computer; answer: path -> head and body
(define (serve answer)
  (define l (tcp-listen 0 20 #f "127.0.0.1"))
  (define-values (_a port _b _c) (tcp-addresses l #t))
  (thread (lambda ()
            (let loop ()
              (define-values (in out) (tcp-accept l))
              (thread (lambda ()
                        (with-handlers ([exn:fail? void])
                          (define path (cadr (string-split (read-line in 'any) " ")))
                          (let skip () (unless (member (read-line in 'any) (list "" eof)) (skip)))
                          (define-values (head body) (answer path))
                          (fprintf out "HTTP/1.1 ~a\r\nContent-Length: ~a\r\nConnection: close\r\n\r\n~a" head (bytes-length (string->bytes/utf-8 body)) body))
                        (close-output-port out) (close-input-port in)))
              (loop))))
  port)
(define reports '())
(define (reported what) (for/first ([r (in-list reports)] #:when (string-prefix? r (string-append what "="))) (substring r (add1 (string-length what)))))
(define (percent->string s)
  (bytes->string/utf-8 (regexp-replace* #rx#"%([0-9A-Fa-f][0-9A-Fa-f])" (string->bytes/utf-8 s) (lambda (_all h) (bytes (string->number (bytes->string/latin-1 h) 16))))))
(define asked-of-stranger '())
(define (the-real-one) (define-values (sp out in err) (start-web-page-program (web-page-program))) (values sp out in err))
(define-syntax-rule (real open) (parameterize ([current-web-page-starter the-real-one]) open))
;; -> whether the page came up; a system that holds no page has it in the browser, or a failure for a text
(define (shown? p)
  (wait-for "a page or none" (lambda () (not (eq? (state p) 'opening))) #:seconds 60)
  (cond [(eq? (state p) 'open) #t]
        [else (check-regexp-match #rx"hold a page|hold its pages" (web-page-problem p) "the only reason that a test machine may have")
              (printf "Not held here: ~a\n" (web-page-problem p)) #f]))

(when shows?
  (define secret (make-temporary-file "rally-secret-~a.html"))
  (define secret-url (string-append "file://" (if (eq? os 'windows) "/" "") (string-replace (path->string secret) "\\" "/")))
  (define stranger
    (serve (lambda (path) (set! asked-of-stranger (cons path asked-of-stranger)) (values "200 OK\r\nContent-Type: text/html" "<title>stranger</title>"))))
  (define (at-stranger path) (format "http://127.0.0.1:~a~a" stranger path))
  (define hostile
    (format #<<PAGE
<!doctype html><title>Rally's own window</title><h1>A page that tries</h1><a id=d download="x.txt" href="/file">file</a>
<script>
const wait = ms => new Promise(r => setTimeout(r, ms));
// said again when the connection is lost, or a report would be missing that nobody could tell from one that was never made
const say = async (k, v) => { for (let n = 0; n < 20; n++) { try { return await fetch('/report?' + encodeURIComponent(k + '=' + v)) } catch (e) { await wait(100) } } };
const put = (kind, more) => { const e = Object.assign(document.createElement(kind), more); document.body.append(e); return e };
const within = p => Promise.race([p.then(() => 'yes', e => 'no'), wait(3000).then(() => 'no')]);
(async () => {
  const kit = (window.webkit || {}).messageHandlers;
  await say('a way into the program', typeof window.ipc + ' ' + (kit ? Object.getOwnPropertyNames(kit).join() : 'none'));
  await say('kept', localStorage.getItem('x') + document.cookie); localStorage.setItem('x', 'kept'); document.cookie = 'c=kept; max-age=99999';
  await say('full screen', document.fullscreenEnabled || document.webkitFullscreenEnabled || false);
  await say('goes on without a password', await within(new Promise(y => put('img', {onload: y, onerror: y, src: '/asks'}))));
  await say('file', await within(fetch('~a')));
  await say('window', window.open('~a') ? 'yes' : 'no');
  await say('place', await within(new Promise((y, n) => navigator.geolocation ? navigator.geolocation.getCurrentPosition(y, n) : n())));
  await say('camera', await within(navigator.mediaDevices ? navigator.mediaDevices.getUserMedia({audio: true, video: true}) : Promise.reject()));
  await say('clipboard', await within(navigator.clipboard ? navigator.clipboard.readText() : Promise.reject()));
  try { if (window.chrome && chrome.webview) chrome.webview.postMessage('close') } catch (e) {}
  document.getElementById('d').click(); await wait(400);
  for (const a of ['~a', 'mailto:a@example.org', '~a', '/away']) { location.href = a; await wait(500) }
  await say('end', location.pathname);
})();
</script>
PAGE
            secret-url (at-stranger "/opened") secret-url (at-stranger "/gone")))
  (define own
    (serve (lambda (path)
             (cond [(regexp-match #rx"^/report[?](.*)$" path) => (lambda (m) (set! reports (cons (percent->string (cadr m)) reports)) (values "200 OK\r\nContent-Type: text/plain" "ok"))]
                   [(equal? path "/file") (values "200 OK\r\nContent-Type: application/octet-stream\r\nContent-Disposition: attachment; filename=x.txt" "x")]
                   [(equal? path "/asks") (values "401 Unauthorized\r\nWWW-Authenticate: Basic realm=\"Your computer's password\"" "")]
                   [(equal? path "/away") (values (string-append "302 Found\r\nLocation: " (at-stranger "/redirected")) "")]
                   [(string-prefix? path "/text?") (set! reports (cons (percent->string path) reports)) (values "200 OK\r\nContent-Type: text/html" "<title>t</title>")]
                   [else (values "200 OK\r\nContent-Type: text/html; charset=utf-8" hostile)]))))
  (define address (format "http://127.0.0.1:~a/" own))

  (for ([time '("the first time" "the second time, and nothing was kept")])
    (test-case (string-append "a page can't get out: " time)
      (set!-values (reports refused opened) (values '() '() '()))
      (with-page
       (lambda () (real (open-web-page address #:on-refused (lambda (a) (set! refused (cons a refused))))))
       (lambda (p)
         (cond
           [(shown? p)
            (wait-for (format "the page's end: ~s" reports) (lambda () (reported "end")) #:seconds 40)
            (check-equal? (reported "end") "/" "it is where it was")
            (check-equal? (reported "a way into the program") "undefined none" (format "of ~s" reports))
            (check-equal? (reported "kept") "null")
            (unless (eq? os 'windows) (check-equal? (reported "full screen") "false"))      ; there a page fills its window at most
            (check-equal? (reported "goes on without a password") "yes" "no question in the system's look")
            (for ([what '("file" "window" "place" "camera" "clipboard")]) (check-equal? (reported what) "no" what))
            (for ([path '("/opened" "/gone" "/redirected")] #:unless (and (eq? os 'windows) (equal? path "/redirected")))      ; WebView2 asks once it is there
              (check-false (member path asked-of-stranger) path))
            (check-not-false (member (at-stranger "/gone") refused))
            (check-not-false (member (string-append address "file") refused) "the download")
            (check-eq? (state p) 'open)
            (web-page-close! p)
            (wait-state p 'closed)]
           [else (check-equal? opened (list address))])))))

  (test-case "a text of the program's shows, may go to the site it was given, and nowhere else"
    (set!-values (reports refused) (values '() '()))
    (with-page
     (lambda ()
       (real (open-web-text (format "<title>é</title><a id=here href='#part'>x</a><p id=part>é</p><script>document.getElementById('here').click(); setTimeout(() => location.href = '~a', 500); setTimeout(() => location.href = '~a?' + document.getElementById('part').textContent, 1000)</script>"
                                    (at-stranger "/from-text") (string-append address "text"))
                            #:sites (list address) #:on-refused (lambda (a) (set! refused (cons a refused))))))
     (lambda (p)
       (when (shown? p)
         (wait-for "the refusal" (lambda () (member (at-stranger "/from-text") refused)))
         (wait-for "the site it was given" (lambda () (member "/text?é" reports)))
         (sleep 0.3)
         (check-equal? refused (list (at-stranger "/from-text")))
         (check-eq? (state p) 'open)))))      ; and the program ends with the page still open

  ;; Every other way that a page has of leading a window elsewhere
  (define ways
    (format #<<PAGE
<!doctype html><body>A page that tries more<script>
const S = '~a', wait = ms => new Promise(r => setTimeout(r, ms)), say = (k, v) => fetch('/report?' + encodeURIComponent(k + '=' + v)).catch(() => 0);
const put = (kind, more) => { const e = Object.assign(document.createElement(kind), more); document.body.append(e); return e };
const asks = path => '<script>fetch("' + S + path + '", {mode: "no-cors"})<\/script>';
(async () => {
  for (const a of ['data:text/html,' + asks('/data'), URL.createObjectURL(new Blob([asks('/blob')], {type: 'text/html'})), 'about:config', 'view-source:' + S + '/source', 'ftp://127.0.0.1/',
                   S.replace('//', '//' + location.host + '@') + '/user', S.replace('127.0.0.1', 'LOCALHOST') + '/case', S.replace('//', '\\\\') + '/slash'])
    { try { location.href = a } catch (e) {} await wait(200); await say('tried', a.slice(0, 12)) }
  put('iframe', {srcdoc: '<script>top.location = "' + S + '/srcdoc"<\/script>'}); await wait(300);
  put('form', {method: 'post', action: S + '/form'}).submit(); await wait(300);
  put('a', {href: S + '/blank', target: '_blank', rel: 'noopener'}).click(); await wait(300);
  put('meta', {httpEquiv: 'refresh', content: '0;url=' + S + '/meta'}); await wait(500);
  put('iframe', {src: S + '/frame'}); await wait(500);
  await say('ended', location.pathname);
})();
</script>
PAGE
            (at-stranger "")))
  (define special #f)
  (define special-port (serve (lambda (path) (cond [(regexp-match #rx"^/report[?](.*)$" path) => (lambda (m) (set! reports (cons (percent->string (cadr m)) reports)) (values "200 OK" "ok"))]
                                                   [else (values "200 OK\r\nContent-Type: text/html; charset=utf-8" special)]))))
  (define special-address (format "http://127.0.0.1:~a/" special-port))
  (test-case "nor by any other way"
    (set! special ways)
    (set!-values (reports refused asked-of-stranger) (values '() '() '()))
    (with-page (lambda () (real (open-web-page special-address #:browser? #f #:on-refused (lambda (a) (set! refused (cons a refused))))))
               (lambda (p)
                 (when (shown? p)
                   (wait-for (format "the page's end, ~a ~a: ~s ~s" (state p) (web-page-problem p) reports refused) (lambda () (reported "ended")) #:seconds 30)
                   (check-equal? (reported "ended") "/")
                   (check-equal? asked-of-stranger '())
                   (for ([path '("/form" "/frame")]) (check-not-false (member (at-stranger path) refused) (format "~a, but ~s" path refused)))))))

  (for ([(what script) (in-hash (hash "never stops" "setTimeout(() => { while (true); }, 200)" "asks and asks" "setTimeout(() => { while (true) alert('x') }, 200)"
                                      "prints and prints" "setInterval(() => window.print(), 100)"
                                      "leaves and leaves" (format "let i = 0; setInterval(() => { for (let k = 0; k < 50; k++) location.href = '~a' + i++ }, 1)" (at-stranger "/f"))))])
    (test-case (format "a page that ~a closes, and keeps nobody waiting" what)
      (set! special (string-append "<!doctype html><body>x<script>" script "</script>"))
      (set! refused '())
      (define turns '())      ; how long each of the program's turns was waited for, in ms
      (with-page (lambda () (real (open-web-page special-address #:browser? #f #:on-refused (lambda (a) (set! refused (cons a refused))))))
                 (lambda (p)
                   (when (shown? p)
                     (for ([_ 100])
                       (define began (current-inexact-milliseconds))
                       (define turn (make-semaphore))
                       (call-soon (lambda () (semaphore-post turn)))
                       (semaphore-wait turn)
                       (set! turns (cons (- (current-inexact-milliseconds) began) turns))
                       (sleep 0.02))
                     (web-page-close! p)
                     (wait-state p 'closed))))
      ;; a page that holds the program up does so again and again; a machine of GitHub's stands still once (rally #523)
      (define slow (filter (lambda (ms) (>= ms 500)) turns))
      (check-true (<= (length slow) 2) (format "waited for ~a ms" slow))
      (check-true (< (length refused) 100))))
  (delete-file secret))
