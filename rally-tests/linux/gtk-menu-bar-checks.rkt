#lang racket/base
;; The drawn menu bar on the GTK 4 host (rally #37), through windows/window.rkt with RALLY_HOST=gtk:
;; run by rally-tests/rally-gtk-host-test.rkt in a process of its own. Real key events from xdotool (X11
;; only) reach the bar: Alt alone, Alt+letter, the arrows and a Control shortcut. Skipped without
;; GTK 4, a display or xdotool. RALLY_MENU_BAR_SHOT=path saves the window with File open (PNG).
(require rackunit racket/string racket/system racket/port
         "../../rally/private/host/gtk/backend.rkt" "../../rally/private/windows/window.rkt" "../../rally/private/mechanisms/menu-bar.rkt" "../../rally/private/runtime/root.rkt"
         "../../rally/private/mechanisms/layout.rkt" "../../rally/private/elements/menu-strip.rkt" "../../rally/private/elements/text-field.rkt"
         "../../rally/private/theme/default.rkt" "../missing.rkt")

(define (run ms)
  (define t0 (current-inexact-milliseconds))
  (let loop () (when (< (current-inexact-milliseconds) (+ t0 ms)) (run-host-step! #:timeout 0.01) (loop))))
(define (sh fmt . args) (string-trim (with-output-to-string (lambda () (system (apply format fmt args))))))
(define x11? (and (getenv "DISPLAY") (not (getenv "WAYLAND_DISPLAY"))))

(current-host-loop 'stepped)
(define ok? (gtk-available?))
(cond
  [(not (eq? ok? #t)) (missing! ok?)]
  [(not (eq? (current-host) 'gtk)) (missing! "RALLY_HOST=gtk")]
  [(not x11?) (skip "menu bar keys: xdotool drives X11 only, and this is Wayland")]
  [(not (find-executable-path "xdotool")) (missing! "menu bar keys: xdotool is not installed")]
  [else
   (define ran '())
   (define (did! x) (lambda () (set! ran (cons x ran))))
   (define wrap? #f)
   (define (bar)
     (menu-bar (bar-menu "&File" (menu-command "&New" (did! 'new) #:shortcut '(meta #\n))
                         (menu-command "&Open…" (did! 'open) #:shortcut '(meta #\o))
                         menu-separator
                         (menu-command "&Quit" (did! 'quit) #:shortcut '(meta #\q)))
               (bar-menu "&Edit" (menu-command "&Undo" (did! 'undo) #:shortcut '(meta #\z))
                         (menu-command "&Redo" (did! 'redo) #:shortcut '(meta shift #\z)))
               (bar-menu "&View" (menu-command "&Wrap Lines" (lambda () (set! wrap? (not wrap?)) (set-menu-bar! (bar)))
                                               #:checked? wrap?))))
   (set-menu-bar! (bar))
   (define field (text-field "editor"))
   (define w (open-window (column #:padding 8 field) #:title "Rally menu bar checks" #:width 420 #:height 240
                          #:theme light-theme))
   (define r (window-root w)) (define strip (window-menu-strip w))
   (run 800)
   (root-focus! r field)
   (run 200)
   (define wid (sh "xdotool search --name 'Rally menu bar checks' | head -1"))
   (sh "xdotool windowactivate --sync ~a" wid) (run 300)

   (test-case "a Control shortcut from the keyboard runs its command"
     (sh "xdotool key --window ~a ctrl+o" wid) (run 300)
     (check-equal? ran '(open)))

   (test-case "Alt alone enters the bar; Right, Down open Edit; Return runs Undo"
     (sh "xdotool key --window ~a Alt_L" wid) (run 300)
     (check-eqv? (menu-strip-active-index strip) 0)
     (sh "xdotool key --window ~a Right Down" wid) (run 300)
     (check-eqv? (menu-strip-open-index strip) 1)
     (sh "xdotool key --window ~a Return" wid) (run 300)
     (check-equal? (car ran) 'undo)
     (check-false (menu-strip-active-index strip))
     (check-eq? (root-focused r) field))

   (test-case "Alt+V opens View; W runs Wrap Lines, and the check shows next time"
     (sh "xdotool key --window ~a alt+v" wid) (run 300)
     (check-eqv? (menu-strip-open-index strip) 2)
     (sh "xdotool key --window ~a w" wid) (run 300)
     (check-true wrap?)
     (sh "xdotool key --window ~a F10 Right Right Down" wid) (run 300)
     (check-eqv? (menu-strip-open-index strip) 2)
     (sh "xdotool key --window ~a Escape Escape" wid) (run 300)
     (check-false (menu-strip-active-index strip)))

   (let ([shot (getenv "RALLY_MENU_BAR_SHOT")])
     (when shot
       (sh "xdotool key --window ~a alt+f" wid) (run 500)
       (sh "import -window ~a ~a" wid shot)
       (sh "xdotool key --window ~a Escape Escape" wid) (run 200)))

   (window-close! w)
   (run 200)])
