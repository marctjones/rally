#lang racket/base
;; The demo editor (rally-demo/editor.rkt) as a program of its own on GTK, driven from outside (rally #252): it opens at the size it
;; was closed with, and its Find is a window that belongs to it. On X11 with xdotool and xprop, or on sway (sway.rkt).
;; Neither lets a program place its window, so where it was on the screen is not looked at. Run by rally-tools/gtk-host-checks.sh.
(require "../temp.rkt" rackunit racket/file racket/port racket/runtime-path racket/string racket/system compiler/find-exe "sway.rkt" "../missing.rkt" "../../rally/private/base/geom.rkt")
(define-runtime-path demo "../../rally-demo/editor.rkt")
(define-runtime-path x11-close "x11-close.py")

(define (x11 . args)
  (string-trim (with-output-to-string (lambda () (parameterize ([current-error-port (open-output-nowhere)]) (system (string-join args)))))))
;; only what is shown: GDK has a window of the program's name that never is
(define (id-of title) (let ([s (x11 "xdotool search --onlyvisible --name" (format "'^~a$'" title) "| head -1")]) (and (non-empty-string? s) s)))
;; what drives a window of that title: whether it is there, its size on the screen, whom it belongs to, another size,
;; the way a person closes it, and a key to the program
(struct desk (there? size owned-by? resize! close! key!))
(define on-x11
  (desk id-of
        (lambda (t) (let ([m (regexp-match #rx"WIDTH=([0-9]+)\nHEIGHT=([0-9]+)" (x11 "xdotool getwindowgeometry --shell" (id-of t)))])
                      (map string->number (cdr m))))
        (lambda (t owner)
          (define m (regexp-match #rx"window id # (0x[0-9a-f]+)" (x11 "xprop -id" (id-of t) "WM_TRANSIENT_FOR")))
          (and m (equal? (string->number (substring (cadr m) 2) 16) (string->number (id-of owner)))))
        (lambda (t w h) (x11 "xdotool windowsize" (id-of t) (format "~a ~a" w h)))
        (lambda (t) (x11 "python3" (format "'~a'" x11-close) (id-of t)))
        ;; there is no window manager to give a window the keyboard
        (lambda (t k) (x11 "xdotool windowfocus --sync" (id-of t) "key" k))))
(define on-sway
  (desk sway-window
        (lambda (t) (define r (node-content (sway-window t))) (list (rect-w r) (rect-h r)))
        ;; sway tiles what stands alone and floats what belongs to another
        (lambda (t owner) (node-floating? (sway-window t)))
        (lambda (t w h) (sway! "[title=\"^~a$\"] resize set ~a px ~a px" t w h))
        (lambda (t) (sway! "[title=\"^~a$\"] kill" t))
        (lambda (t k) (sway! "[title=\"^~a$\"] focus" t) (key! k))))

(define d (cond [(sway?) on-sway]
                [(and (getenv "DISPLAY") (find-executable-path "xdotool") (find-executable-path "xprop")) on-x11]
                [else #f]))
(define main "Rally Editor")
(define home (make-temporary-directory))
(define (wait-for what done?)
  (unless (for/or ([_ 200]) (or (done?) (begin (sleep 0.1) #f))) (error 'demo-editor "waited in vain: ~a" what)))
(define (there? t) (and ((desk-there? d) t) #t))
(define (start)
  (define env (environment-variables-copy (current-environment-variables)))
  (parameterize ([current-environment-variables env])
    (putenv "PLTADDONDIR" (path->string (find-system-path 'addon-dir)))   ; the packages stay as they are
    (putenv "PLTUSERHOME" (path->string home))
    (environment-variables-set! env #"XDG_CONFIG_HOME" #f)   ; its settings are in that home: a GitHub machine has this set
    (putenv "RALLY_HOST" "gtk")
    (define-values (p _out in _err) (subprocess (current-output-port) #f (current-error-port) (find-exe) demo))
    (close-output-port in)
    (wait-for "the editor's window" (lambda () (there? main)))
    (sleep 1.5)
    p))
(define (quit! p)
  ((desk-close! d) main)
  (wait-for "the end of the program" (lambda () (not (eq? (subprocess-status p) 'running))))
  (check-equal? (subprocess-status p) 0))

(cond
  [(not d) (missing! "the demo editor needs xdotool and xprop on X11, or sway")]
  [else
   (test-case "the demo editor opens at the size it was closed with, and its Find belongs to its window (#252)"
     ;; a tiled window has the size the compositor gives it
     (when (sway?) (sway! "for_window [title=\"^~a$\"] floating enable" main))
     (define p #f)
     (dynamic-wind
      void
      (lambda ()
        (set! p (start))
        (define first-size ((desk-size d) main))
        ((desk-key! d) main "ctrl+f")
        (wait-for "Find" (lambda () (there? "Find")))
        (sleep 0.5)
        (check-true ((desk-owned-by? d) "Find" main))
        ((desk-key! d) "Find" "Escape")
        (wait-for "Find to close" (lambda () (not (there? "Find"))))
        (check-true (there? main) "Escape closes Find alone")
        ((desk-key! d) main "ctrl+f")
        (wait-for "Find again" (lambda () (there? "Find")))
        ((desk-resize! d) main 700 500)
        (sleep 1)
        (define size ((desk-size d) main))
        (check-not-equal? size first-size)
        (quit! p)
        (check-false (there? "Find") "it closed with its owner")
        (set! p (start))
        (check-equal? ((desk-size d) main) size "as it was closed")
        (quit! p))
      (lambda ()
        (when (and p (eq? (subprocess-status p) 'running)) (subprocess-kill p #t))
        (delete-directory/files home))))])
