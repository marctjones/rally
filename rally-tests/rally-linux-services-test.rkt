#lang racket/base
;; What the GTK backend asks of a Linux desktop over D-Bus: notifications through the server or the portal (#570), and keeping awake
;; (#494). Each kind of desktop is a stand-in on a session bus of its own (linux/service-checks.rkt).
(require rackunit racket/list racket/string racket/system racket/port racket/runtime-path compiler/find-exe "missing.rkt")
(define-runtime-path checks "linux/service-checks.rkt")
(define-runtime-path empty-bus "linux/empty-bus.conf")

(define bus (find-executable-path "dbus-run-session"))
(define python (or (find-executable-path "python3.12") (find-executable-path "python3")))
(define gio? (and python (parameterize ([current-error-port (open-output-nowhere)]) (system* python "-c" "from gi.repository import Gio"))))

(cond
  [(not (eq? (system-type 'os) 'unix)) (void)]
  [(not (and bus gio?)) (missing! "the desktop's services on Linux: dbus-run-session, or python3 with gi's Gio")]
  [else
   (define kinds '(("portal" "server" "sandboxed") ("portal" "server") ("portal") ("screensaver" "server") ("sandboxed")))
   (define runs
     (for/list ([k (in-list kinds)])
       (define out (open-output-string))
       (define done (make-channel))
       (thread (lambda ()
                 (channel-put done (parameterize ([current-output-port out] [current-error-port out])
                                     (apply system* bus (format "--config-file=~a" empty-bus) "--" (find-exe) (path->string checks) k)))))
       (list k done out)))
   (for ([r (in-list runs)])
     (test-case (string-append "a desktop with " (string-join (first r) ", "))
       (define passed? (channel-get (second r)))
       (define said (get-output-string (third r)))
       (with-check-info (['said said])
         (check-true passed?)
         (check-false (regexp-match? #rx"FAILURE|ERROR" said)))))])
