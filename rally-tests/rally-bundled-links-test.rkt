#lang racket/base
;; Links of a packaged program's own (rally #641): what its description may say, what each system is told of them, and what the program sees when it is
;; started as the desktop starts it. That the desktop does is checked with windows: rally-tests/macos and rally-tests/windows/bundle-checks.rkt. On
;; Linux GLib's own `gio open` starts it here, where there is one.
(require "temp.rkt" rackunit racket/file racket/list racket/port racket/string racket/system "packed.rkt" "missing.rkt"
         "../rally-bundle/plist.rkt" "../rally-bundle/linux.rkt" "../rally-bundle/windows.rkt" "../rally-bundle/description.rkt" "../rally/private/base/links.rkt")

(write-program! "links.rkt"
  `(require racket/file ,(module-of "rally" "main.rkt"))
  '(module+ main
     (define result (getenv "RESULT"))
     (define files '())
     (define links '())
     (void (run-application (lambda (f)
                              (set! files (append files (map path->string f)))
                              (define w (open-window (column) #:width 100))
                              (call-after 300 (lambda () (write-to-file (list files links) (string-append result ".part")) (rename-file-or-directory (string-append result ".part") result) (window-close! w))))
                            #:id "org.example.tried" #:name "Tried" #:one-copy? #f #:files (vector->list (current-command-line-arguments))
                            #:link-schemes '("tried" "org.example.tried") #:on-link (lambda (l) (set! links (append links (list l))))))))
(define a (described "links.rkt" '(link "tried" "org.example.tried") '(file-type "Tried" "tried")))

(test-case "a description names schemes that are the program's own"
  (check-equal? (app-link-schemes a) '("tried" "org.example.tried"))
  (check-equal? (app-link-schemes (described "links.rkt")) '())
  (for ([bad '("https" "file" "javascript" "Tried" "t" "tried:" "a b" "1a" "a\"b")])
    (check-exn #rx"scheme" (lambda () (described "links.rkt" (list 'link bad))) bad)))

(test-case "what each system is told"
  (check-regexp-match #rx"\nExec=org.example.tried %U\n" (desktop-entry a))
  (check-regexp-match #rx"\nMimeType=application/x-org.example.tried-tried;x-scheme-handler/tried;x-scheme-handler/org.example.tried;\n" (desktop-entry a))
  (check-regexp-match #rx"\nExec=org.example.tried\n" (desktop-entry (described "links.rkt")))
  (define plist (format "~s" (app-plist '(dict) a)))
  (check-true (string-contains? plist "(assoc-pair \"CFBundleURLSchemes\" (array \"tried\" \"org.example.tried\"))"))
  (check-false (string-contains? (format "~s" (app-plist '(dict) (described "links.rkt"))) "CFBundleURLTypes"))
  (define script (setup-script a 'x86_64))
  (check-true (string-contains? script "Subkey: \"Software\\Classes\\tried\"; ValueType: string; ValueName: \"URL Protocol\""))
  (check-true (string-contains? script "ValueData: \"\"\"{app}\\Tried.exe\"\" --rally-link \"\"%1\"\"\"")))

(define program (packed a))
(define result (build-path dir "result"))
(define env (environment-variables-copy (current-environment-variables)))
(for ([(name value) (in-hash (hash #"RALLY_HOST" #"headless" #"RESULT" (path->bytes result)))]) (environment-variables-set! env name value))
(define (seen-after start)
  (when (file-exists? result) (delete-file result))
  (define said (open-output-string))
  (parameterize ([current-environment-variables env] [current-output-port said] [current-error-port said] [current-input-port (open-input-string "")]) (start))
  (for ([_ (in-range 300)] #:unless (file-exists? result)) (sleep 0.1))
  (if (file-exists? result) (file->value result) (get-output-string said)))
(define (started-with . arguments) (seen-after (lambda () (apply system* program arguments))))

(test-case "a link and a file each come where they belong"
  (define file (build-path dir "a b.tried"))
  (check-equal? (started-with "tried:today?a=1" (path->string file)) (list (list (path->string file)) '("tried:today?a=1")))
  (unless windows?
    (check-equal? (started-with (string-append "file://" (string-replace (path->string file) " " "%20"))) (list (list (path->string file)) '()))))
(test-case "what is no proper link does not come to the program"
  (check-equal? (started-with "tried:a b" "tried:<x>" (string-append "tried:" (make-string longest-link #\a)) "TRIED:ok") '(() ("TRIED:ok"))))
(test-case "after a link, nothing counts that a page could have added"
  (check-equal? (started-with link-argument "tried:x" (path->string (build-path dir "other")) "tried:y") '(() ("tried:x"))))

(when (eq? (system-type 'os) 'unix)
  (define gio (find-executable-path "gio"))
  (define update (find-executable-path "update-desktop-database"))
  (if (and gio update)
      (test-case "the desktop's own opener starts it for a link"
        (define data (build-path dir "data"))
        (make-directory* (build-path data "applications"))
        (display-to-file (desktop-entry a (path->string program)) (build-path data "applications" "org.example.tried.desktop"))
        (check-true (system* update (build-path data "applications")))
        (environment-variables-set! env #"XDG_DATA_HOME" (path->bytes data))
        (check-equal? (seen-after (lambda () (system* gio "open" "tried:hello%20there"))) '(() ("tried:hello%20there"))))
      (missing! "gio and update-desktop-database")))
