#lang racket/base
;; The GTK 4 host (Linux; rally #53): a Rally window on GTK 4 with no racket/gui. GTK 4 and
;; racket/gui's GTK 3 cannot share a process, and `raco test rally-tests` runs every file in one, so on
;; Linux with a display this runs linux/gtk-host-checks.rkt in a child process; elsewhere it checks
;; nothing. The child skips what its machine cannot do (see that file). linux/gtk-menu-bar-checks.rkt
;; drives the drawn menu bar (rally #37) the same way, through windows/window.rkt with RALLY_HOST=gtk.
;; linux/gtk-card-checks.rkt draws with OpenGL, with the software driver that RALLY_GPU=any allows.
;; The first two press real keys and buttons, so on X11 each gets a screen of its own: on the suite's, the window of a test that runs beside them
;; lies over theirs or takes the keyboard, and a menu never hears its Escape (rally #754).
(require rackunit racket/system racket/runtime-path compiler/find-exe "missing.rkt")
(define-runtime-path checks "linux/gtk-host-checks.rkt")
(define-runtime-path card-checks "linux/gtk-card-checks.rkt")
(define-runtime-path menu-bar-checks "linux/gtk-menu-bar-checks.rkt")

(define display? (or (getenv "DISPLAY") (getenv "WAYLAND_DISPLAY")))
(when (and (eq? (system-type 'os) 'unix) (not display?))
  (missing! "the GTK 4 host's checks: there is no display"))
(define own-screen (and (not (getenv "WAYLAND_DISPLAY")) (find-executable-path "xvfb-run")))
(define (run-checks file)
  (define command (list (find-exe) "-l-" "raco" "test" (path->string file)))
  (apply system* (if own-screen (list* own-screen "-a" "-s" "-screen 0 1280x1024x24" command) command)))
(when (and (eq? (system-type 'os) 'unix) display?)
  (test-case "the GTK 4 host's checks pass in a process of their own"
    (check-true (run-checks checks)))
  (test-case "windows drawn with OpenGL show what the processor would draw, in a process of its own"
    (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "RALLY_GPU" "any")
      (check-true (run-checks card-checks))))
  (test-case "the drawn menu bar on GTK 4 takes real keys, in a process of its own"
    (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "RALLY_HOST" "gtk")
      (check-true (run-checks menu-bar-checks)))))
