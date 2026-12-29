#lang racket/base
;; A packaged program that shows a web page (rally #673): it carries the program that does, its licences, and on Linux the .deb asks for WebKitGTK and brings
;; the rule by which Ubuntu lets a page be held. The page is shown where a screen is there that nobody sits at; the .deb is installed on GitHub's machines only.
(require "temp.rkt" rackunit racket/file racket/path racket/port racket/string racket/system compiler/find-exe "packed.rkt" "missing.rkt"
         "../rally-bundle/build.rkt" "../rally-bundle/linux.rkt" "../rally-bundle/description.rkt" "../rally-bundle/notices.rkt")

(define os (system-type 'os))
(define github? (and (getenv "GITHUB_ACTIONS") #t))
(define screen? (if (eq? os 'unix) (or (getenv "DISPLAY") (getenv "WAYLAND_DISPLAY")) github?))

(write-program! "pages.rkt"
  `(require racket/file ,(module-of "rally" "main.rkt") ,(module-of "rally" "web-page.rkt"))
  '(module+ main
     (define result (getenv "RESULT"))
     (define w (open-window (text "Pages") #:title "Pages" #:width 200))
     (define p (open-web-text "<title>x</title><h1>Help</h1>" #:title "Help"))
     (define (told s)
       (write-to-file (list s (web-page-problem p)) (string-append result ".part"))
       (rename-file-or-directory (string-append result ".part") result)
       (window-close! w))
     (void (signal-observe! (web-page-state p) (lambda (s) (unless (eq? s 'opening) (told s)))))
     (wait-for-windows)))
(define a (described "pages.rkt"))
(define result (build-path dir "result"))
(define env (environment-variables-copy (current-environment-variables)))
(environment-variables-set! env #"RESULT" (path->bytes result))
(environment-variables-set! env #"RALLY_HOST" #f)
;; Nobody puts another program in its place: this one is there and shows nothing
(environment-variables-set! env #"RALLY_WEBPAGE" (path->bytes (find-exe)))
(define (seen-of program)
  (when (file-exists? result) (delete-file result))
  (define said (open-output-string))
  (parameterize ([current-environment-variables env] [current-output-port said] [current-error-port said] [current-input-port (open-input-string "")])
    (define control (list-ref (process*/ports said (open-input-string "") said program) 4))
    (for ([_ (in-range 600)] #:unless (or (file-exists? result) (memq (control 'status) '(done-ok done-error)))) (sleep 0.1))
    (for ([_ (in-range 50)] #:when (eq? (control 'status) 'running)) (sleep 0.1))
    (control 'kill))
  (if (file-exists? result) (file->value result) (get-output-string said)))
(define (carried folder)
  (for/list ([f (in-directory folder)] #:when (regexp-match? #rx"rally_webpage(-[0-9]+)?([.](so|dylib|dll|exe))?$" (path->string f))) f))
(define (check-shown seen)
  (unless (equal? seen '(open #f))      ; a machine that lets no page be held says so
    (check-regexp-match #rx"hold a page" (format "~a" seen))
    (printf "Not held here: ~a\n" seen)))

(define program (packed a))
(define made (if windows? (path-only program) (simplify-path (build-path program 'up 'up))))
(test-case "the packaged program carries what shows a page"
  (check-equal? (length (carried made)) 1 (format "~a" (carried made))))
(if screen?
    (test-case "and shows one" (check-shown (seen-of program)))
    (missing! "a screen that nobody sits at"))

(define dpkg-deb (find-executable-path "dpkg-deb"))
(when (and (eq? os 'unix) dpkg-deb)
  (define application (make-linux-application a (build-path dir "linux")))
  (define deb (make-deb a application dir))
  (define (output . args) (with-output-to-string (lambda () (check-true (apply system* args)))))
  (test-case "the .deb asks for WebKitGTK and has a rule for that one file"
    (check-regexp-match #rx"\nDepends: [^\n]*, libwebkit2gtk-4[.]1-0" (string-append "\n" (output dpkg-deb "--info" deb "control")))
    (define unpacked (build-path dir "unpacked"))
    (output dpkg-deb "-R" deb unpacked)
    (define rule (file->string (build-path unpacked "opt" (app-identifier a) (string-append (app-identifier a) "-web-page.apparmor"))))
    (define file (cadr (regexp-match #px"\nprofile \\S+ /(\\S+) flags=[(]unconfined[)] [{]\n  userns,\n[}]\n$" rule)))
    (check-true (file-exists? (build-path unpacked file)) file)
    (check-regexp-match #rx"/librally_webpage-[0-9]+[.]so$|/rally_webpage$" file)
    (for ([script '("postinst" "prerm")]) (check-true (system* (find-executable-path "sh") "-n" (build-path unpacked "DEBIAN" script)) script)))
  (define sudo (find-executable-path "sudo"))
  (when (and github? sudo screen?)
    (test-case "installed, it shows a page whatever the system asks for, and leaves no rule behind"
      (define rule (format "/etc/apparmor.d/~a-web-page" (app-identifier a)))
      (output sudo "apt-get" "install" "-y" "-q" deb)
      (check-equal? (seen-of (build-path "/opt" (app-identifier a) "bin" (app-identifier a))) '(open #f))
      (output sudo "apt-get" "remove" "-y" "-q" (string-downcase (app-identifier a)))
      (check-false (file-exists? rule)))))
