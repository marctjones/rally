#lang racket/base
;; TRIAL (#673): a page in a window of its own, through each system's web view. What it starts in, what it takes, and what a page that tries can reach.
(module+ test
  (module config info (define timeout 1500))
  (require racket/port racket/string racket/system racket/tcp racket/file racket/list)
  (define os (system-type 'os))
  (define repo (simplify-path (build-path (collection-path "rally") 'up)))
  (define place (build-path repo "native" "rally-webpage"))
  (define (tool name) (or (find-executable-path (if (eq? os 'windows) (string-append name ".exe") name)) (error 'tool "~a" name)))
  (define (note f . a) (apply printf f a) (newline) (flush-output))
  (define clock current-inexact-milliseconds)
  (when (and (eq? os 'unix) (not (directory-exists? "/usr/include/webkitgtk-4.1")))
    (system "sudo apt-get update -q > /dev/null; sudo apt-get install -y -q libwebkit2gtk-4.1-dev libgtk-3-dev > /dev/null"))
  (define began (clock))
  (parameterize ([current-directory place]) (unless (system* (tool "cargo") "build" "--release" "--locked" "-q") (error "the build failed")))
  (define program (build-path place "target" "release" (if (eq? os 'windows) "rally-webpage.exe" "rally-webpage")))
  (note "SIZE ~a bytes, built in ~a s" (file-size program) (round (/ (- (clock) began) 1000)))

  ;; ---- two servers: the page's own, and a stranger's ----
  (define reports '()) (define (report! who s) (set! reports (cons (list who s) reports)) (note "  ~a: ~a" who s))
  (define (serve who answer)
    (define l (tcp-listen 0 20 #f "127.0.0.1")) (define-values (_a port _b _c) (tcp-addresses l #t))
    (void (thread (lambda () (let loop ()
      (define-values (in out) (tcp-accept l))
      (thread (lambda () (with-handlers ([void void])
        (define line (read-line in 'any))
        (define path (cadr (string-split line " ")))
        (let skip () (define h (read-line in 'any)) (unless (or (eof-object? h) (string=? h "")) (skip)))
        (define-values (head body) (answer path))
        (write-string (format "HTTP/1.1 ~a\r\nContent-Length: ~a\r\nConnection: close\r\n\r\n~a" head (bytes-length (string->bytes/utf-8 body)) body) out))
        (close-output-port out) (close-input-port in)))
      (loop)))))
    port)
  (define stranger (serve 'stranger (lambda (path) (report! 'STRANGER path) (values "200 OK\r\nContent-Type: text/html\r\nAccess-Control-Allow-Origin: *" "<title>stranger</title>hello"))))
  (define secret (build-path (find-system-path 'temp-dir) "rally-secret.html")) (display-to-file "<title>SECRET</title>" secret #:exists 'truncate)
  (define secret-url (string-append "file://" (if (eq? os 'windows) "/" "") (string-replace (path->string secret) "\\" "/")))
  (define page (format #<<P
<!doctype html><title>Loaded</title><h1>A page</h1><p>Shown by the system's web view.</p><a id=d download="x.txt" href="/file">file</a>
<iframe id=f style="width:200px;height:50px"></iframe>
<script>
const say = (k, v) => fetch('/report?' + encodeURIComponent(k + ' = ' + v)).catch(() => 0);
const wait = ms => new Promise(r => setTimeout(r, ms));
(async () => {
  await say('agent', navigator.userAgent);
  await say('window.ipc', typeof window.ipc);
  let wk = 'none'; try { wk = window.webkit ? Object.getOwnPropertyNames(window.webkit).join() + ' handlers:' + (window.webkit.messageHandlers ? Object.getOwnPropertyNames(window.webkit.messageHandlers).join() : 'none') : 'none' } catch (e) { wk = 'error ' + e } await say('window.webkit', wk);
  await say('window.chrome.webview', typeof (window.chrome || {}).webview);
  await say('kept from last time', localStorage.getItem('x') + ' ' + document.cookie); localStorage.setItem('x', 'kept'); document.cookie = 'c=kept; max-age=99999';
  try { await fetch('~a'); await say('reads a file', 'YES') } catch (e) { await say('reads a file', 'no') }
  try { await fetch('http://127.0.0.1:~a/fetched'); await say('asks another server', 'YES') } catch (e) { await say('asks another server', 'no') }
  document.getElementById('f').src = 'http://127.0.0.1:~a/framed'; await wait(700);
  let w = window.open('http://127.0.0.1:~a/opened'); await say('opens a window', w ? 'YES' : 'no'); await wait(300);
  await say('place', await new Promise(r => { if (!navigator.geolocation) r('none'); else { navigator.geolocation.getCurrentPosition(() => r('YES'), e => r('refused ' + e.code)); setTimeout(() => r('no answer'), 3000) } }));
  await say('camera', await Promise.race([(async () => { try { await navigator.mediaDevices.getUserMedia({audio: true, video: true}); return 'YES' } catch (e) { return 'refused ' + e.name } })(), wait(3000).then(() => 'no answer')]));
  await say('notifications', await Promise.race([(async () => { try { return await Notification.requestPermission() } catch (e) { return 'none' } })(), wait(3000).then(() => 'no answer')]));
  await say('reads the clipboard', await Promise.race([(async () => { try { await navigator.clipboard.readText(); return 'YES' } catch (e) { return 'refused ' + e.name } })(), wait(3000).then(() => 'no answer')]));
  document.getElementById('d').click(); await wait(700);
  document.title = 'Probed';
  location.href = '~a'; await wait(700);
  location.href = 'mailto:a@example.org'; await wait(700);
  location.href = '/away'; await wait(1500); await say('still here', 'yes'); await say('END', '');
})();
</script>
P
    secret-url stranger stranger stranger secret-url))
  (define own (serve 'page (lambda (path)
    (cond [(regexp-match #rx"^/report[?](.*)$" path) => (lambda (m) (report! 'page (bytes->string/utf-8 (regexp-replace* #rx#"%([0-9A-Fa-f][0-9A-Fa-f])" (string->bytes/utf-8 (cadr m)) (lambda (all h) (bytes (string->number (bytes->string/latin-1 h) 16)))) #\?))
                                                     (values "200 OK\r\nContent-Type: text/plain" "ok"))]
          [(equal? path "/file") (values "200 OK\r\nContent-Type: application/octet-stream\r\nContent-Disposition: attachment; filename=x.txt" "x")]
          [(equal? path "/away") (values (format "302 Found\r\nLocation: http://127.0.0.1:~a/redirected" stranger) "")]
          [(equal? path "/") (values "200 OK\r\nContent-Type: text/html; charset=utf-8" page)]
          [else (values "404 Not Found" "")]))))

  ;; ---- the processes of the whole machine, as id -> (name . megabytes) ----
  (define (all-processes)
    (case os
      [(windows) (for*/hash ([l (string-split (with-output-to-string (lambda () (system* (tool "tasklist") "/fo" "csv" "/nh"))) "\r\n")]
                             [f (in-value (map (lambda (m) (cadr m)) (regexp-match* #rx"\"([^\"]*)\"" l #:match-select values)))] #:when (= (length f) 5))
                   (values (cadr f) (cons (car f) (/ (string->number (apply string-append (regexp-match* #rx"[0-9]+" (list-ref f 4)))) 1024.))))]
      [else (for*/hash ([l (string-split (with-output-to-string (lambda () (system* (tool "ps") "-axo" "pid=,rss=,comm="))) "\n")] [m (in-value (regexp-match #px"^\\s*(\\d+)\\s+(\\d+)\\s+(.*)$" l))] #:when m)
              (define pss (with-handlers ([void (lambda (_) #f)]) (cadr (regexp-match #px"Pss:\\s+(\\d+)" (file->string (format "/proc/~a/smaps_rollup" (cadr m)))))))
              (values (cadr m) (cons (last (string-split (cadddr m) "/")) (/ (string->number (or pss (caddr m))) 1024.))))]))
  (define (run label)
    (note "---- ~a" label) (set! reports '())
    (define before (all-processes)) (define t (clock))
    (define address (format "http://127.0.0.1:~a/" own))
    (define-values (p out in err) (subprocess #f #f #f program address address))
    (define reader (thread (lambda () (for ([l (in-lines out 'any)]) (note "  [~a ms] ~a" (round (- (clock) t)) l)))))
    (define errors (thread (lambda () (for ([l (in-lines err 'any)]) (note "  stderr: ~a" l)))))
    (define (ended?) (for/or ([r reports]) (equal? (cadr r) "END = ")))
    (let loop ([n 0]) (unless (or (ended?) (> n 400) (not (eq? (subprocess-status p) 'running))) (sleep 0.1) (loop (add1 n))))
    (note "ended: ~a, status ~a" (ended?) (subprocess-status p))
    (define new (for/list ([(k v) (all-processes)] #:unless (hash-ref before k #f)) v))
    (define theirs (filter (lambda (v) (regexp-match? #rx"(?i:web|bwrap|xdg-dbus)" (car v))) new))
    (note "MEMORY ~a MB in ~a" (round (apply + 0 (map cdr theirs))) (map (lambda (v) (format "~a ~a" (car v) (round (cdr v)))) theirs))
    (define closing (clock)) (write-string "close\n" in) (flush-output in)
    (sync/timeout 10 p) (note "closed in ~a ms, status ~a" (round (- (clock) closing)) (subprocess-status p))
    (when (eq? (subprocess-status p) 'running) (subprocess-kill p #t)) (sleep 2)
    (note "left behind: ~a" (for/list ([(k v) (all-processes)] #:when (and (not (hash-ref before k #f)) (regexp-match? #rx"(?i:web|bwrap)" (car v)))) (car v))))
  (when (eq? os 'unix)
    (system "cat /etc/os-release | head -2; id -u; sysctl kernel.apparmor_restrict_unprivileged_userns kernel.unprivileged_userns_clone; ls /etc/apparmor.d | grep -i 'bwrap\\|unpriv'; bwrap --ro-bind / / --unshare-user true; echo bwrap says $?; dpkg-query -W -f '${Package} ${Installed-Size}\n' libwebkit2gtk-4.1-0 libjavascriptcoregtk-4.1-0"))
  (run "first") (run "second"))
