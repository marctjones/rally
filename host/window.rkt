#lang racket/base
;; Rally's windows, on the host chosen at startup (layer 8): the same operations whichever host runs
;; them. RALLY_HOST names it:
;;   gui     racket/gui (host/gui/window.rkt), on every platform: the fallback, and the default
;;           except on macOS
;;   cocoa   macOS: AppKit directly, through the native driver (host/native/driver.rkt) and the Cocoa
;;           backend (host/cocoa/), with no racket/gui
;;   gtk     Linux (GNOME and others, Wayland or X11): GTK 4 through the native driver and the GTK
;;           backend (host/gtk/). GTK 4 cannot share a process with racket/gui's GTK 3, so this
;;           host and the gui host never mix; its menu bar is drawn by Rally (rally #37), so
;;           set-menu-bar! does nothing there yet
;;   headless  no OS: the driver over host/native/test-backend.rkt, for tests of an application.
;;           The clipboard is in memory, choose-file answers from current-file-choice
;;           (test-backend.rkt: mode title directory name filters multiple? -> paths or #f),
;;           and nothing runs until run-host-step! (or wait-for-windows) does
;; Unset means cocoa on macOS (go/no-go, rally #52) unless racket/gui is already loaded in the
;; process, and gui elsewhere (GTK 4 is opt-in until its own go, rally #53). Only the chosen host's
;; modules are instantiated: with cocoa or gtk, racket/gui is never loaded.
;;
;; A native host's windows are driven while wait-for-windows (or run-host-step!) runs on the thread
;; that opened them; racket/gui's run on its own eventspace.
;;
;;   (current-host) -> 'cocoa, 'gtk, 'gui or 'headless
;;   (open-window tree #:title #:width #:height #:theme #:follow-appearance #:on-close) -> a window
;;       #:follow-appearance: ('light or 'dark -> theme); the window follows the desktop's mode
;;       #:on-close: a thunk run once, on the host's thread, when the person closes the window
;;       (close box, Command-W, Quit), before it closes; window-close! does not run it
;;   (set-app-name! s)       the application's name in the menu bar and the Dock (macOS); call it
;;                           before the first window opens
;;   (window-root w)  (window-close! w)  (window-closed? w)  (window-run-frame! w)
;;   (set-menu-bar! mb)      menu-bar.rkt's data as the menu bar, updated in place
;;   (wait-for-windows)      returns when every window is closed
;;   (run-host-step! #:timeout s)   one turn of a native host's loop (tests, benchmarks)
;;
;; Services, on the host's thread (a native host's loop, racket/gui's eventspace):
;;   (call-soon thunk)                 at the host's next turn
;;   (call-after ms thunk) -> cancel   once, after ms milliseconds; (cancel) before then stops it
;;   (clipboard-text) -> string or #f  (set-clipboard-text! s)      plain text
;;   (choose-file w mode on-done #:title #:directory #:name #:filters #:multiple?)
;;       the OS's open (mode 'open) or save ('save) dialog, attached to window w where the OS can;
;;       it does not block: (on-done paths) runs later, paths a list of path strings or #f if
;;       cancelled. filters: (list (list label (list glob ...)) ...), e.g. '(("Markdown" ("*.md")))
;;   (system-appearance) -> 'light or 'dark
;;   (ask-choice w message buttons on-done #:title #:detail #:default)
;;       the OS's alert over window w (or the oldest open one), not blocking: buttons 1 to 3
;;       labels, the affirmative first; #:default the index Return presses. (on-done index) runs
;;       later, index 0-based, or #f when dismissed
;;   (wait-for-answer start) -> v    start: (done -> any) begins a request that calls (done v)
;;       later; the host's loop runs until it does, then v is returned. The modal pattern, for a
;;       command that must have the answer before it returns; safe to call from a handler (it nests)
;; The headless host's alerts answer from current-choice-answer (message buttons -> index or #f).
(require racket/runtime-path racket/contract/base "../menu-bar.rkt" (only-in "../element.rkt" element?)
         (only-in "../root.rkt" root?) "native/driver.rkt" "native/test-backend.rkt"
         (only-in "native/backend.rkt" backend-window-set-menu-bar! backend-appearance))
(define size/c (and/c real? positive?))
(define mode/c (or/c 'light 'dark))
(define filters/c (listof (list/c string? (listof string?))))
(define paths/c (or/c #f (listof string?)))
(provide
 current-file-choice current-choice-answer
 (contract-out
  [current-host (-> (or/c 'cocoa 'gtk 'gui 'headless))]
  [open-window (->* (element?) (#:title string? #:width size/c #:height size/c #:theme any/c
                                #:follow-appearance (or/c #f (-> mode/c any/c)) #:on-close (-> any))
                    any/c)]
  [window-root (-> any/c root?)]
  [window-close! (-> any/c any)]
  [window-closed? (-> any/c boolean?)]
  [window-run-frame! (-> any/c any)]
  [set-menu-bar! (-> menu-bar*? any)]
  [wait-for-windows (-> any)]
  [run-host-step! (->* () (#:timeout (or/c #f (>=/c 0))) any)]
  [call-soon (-> (-> any) void?)]
  [call-after (-> (>=/c 0) (-> any) (-> void?))]
  [clipboard-text (-> (or/c #f string?))]
  [set-clipboard-text! (-> string? void?)]
  [choose-file (->* ((or/c #f any/c) (or/c 'open 'save) (-> paths/c any))
                    (#:title (or/c #f string?) #:directory (or/c #f path-string?)
                     #:name (or/c #f string?) #:filters filters/c #:multiple? boolean?)
                    void?)]
  [system-appearance (-> mode/c)]
  [ask-choice (->* ((or/c #f any/c) string? (and/c (listof string?) pair? (lambda (l) (<= (length l) 3)))
                    (-> (or/c #f exact-nonnegative-integer?) any))
                   (#:title (or/c #f string?) #:detail (or/c #f string?)
                    #:default (or/c #f exact-nonnegative-integer?))
                   void?)]
  [wait-for-answer (-> (-> (-> any/c void?) any) any/c)]
  [headless-control (-> procedure?)]
  [headless-close-box! (-> any/c void?)]
  [set-app-name! (-> string? void?)]))

(define-runtime-module-path-index gui-host "gui/window.rkt")
(define-runtime-module-path-index cocoa-backend-module "cocoa/backend.rkt")
(define-runtime-module-path-index gtk-backend-module "gtk/backend.rkt")
(define-runtime-module-path-index cocoa-app-module "cocoa/app.rkt")

(define (choose)
  (define h (getenv "RALLY_HOST"))
  (cond
    [(equal? h "cocoa")
     (if (eq? (system-type 'os) 'macosx) 'cocoa
         (begin (log-warning "rally: RALLY_HOST=cocoa needs macOS; using racket/gui") 'gui))]
    [(equal? h "gtk")
     (if (eq? (system-type 'os) 'unix) 'gtk
         (begin (log-warning "rally: RALLY_HOST=gtk needs Linux or another Unix; using racket/gui") 'gui))]
    [(equal? h "headless") 'headless]
    [(equal? h "gui") 'gui]
    ;; unset: Cocoa on macOS (owner's decision, 2026-12-21), racket/gui elsewhere. AppKit's
    ;; application and racket/gui's cannot share a process, so a program that has already loaded
    ;; racket/gui (a test suite, an editor embedding Rally) keeps racket/gui's.
    [(member h '(#f "")) (choose-default)]
    [else (log-warning "rally: unknown RALLY_HOST ~s; using the default" h) (choose-default)]))
(define (choose-default)
  (if (and (eq? (system-type 'os) 'macosx) (not (module-declared? 'racket/gui/base #f))) 'cocoa 'gui))
(define host (choose))
(define (current-host) host)

(define (gui name) (dynamic-require gui-host name))
(define the-backend #f)
(define the-control #f)
(define (backend)
  (unless the-backend
    (set! the-backend
          (case host
            [(gtk) (dynamic-require gtk-backend-module 'gtk-backend)]
            [(cocoa) (dynamic-require cocoa-backend-module 'cocoa-backend)]
            [else (let-values ([(b control) (make-test-backend)])
                    (set! the-control control)
                    b)])))
  the-backend)
(define (native?) (and (memq host '(cocoa gtk headless)) #t))

;; The headless host's close box: the person closes w, as a click on it would
(define (headless-close-box! w) ((headless-control) 'close! (native-window-handle w)) (void))

;; The application's name, before the first window: on Cocoa the process's name (menu bar, Dock);
;; elsewhere the window titles carry the name
(define (set-app-name! s)
  (when (eq? host 'cocoa) ((dynamic-require cocoa-app-module 'set-app-name!) s))
  (void))

;; The headless host's control (test-backend.rkt): post host events, read its windows' presents.
(define (headless-control)
  (unless (eq? host 'headless) (raise-arguments-error 'headless-control "the host is not headless" "host" host))
  (backend)
  the-control)


(define current-bar #f)

(define (open-window tree #:title [title ""] #:width [width 480] #:height [height 320] #:theme [theme #f]
                     #:follow-appearance [follow #f] #:on-close [on-close void])
  (cond
    [(native?)
     (define w (open-native-window (backend) tree #:title title #:width width #:height height #:theme theme
                                   #:follow-appearance follow #:on-close on-close))
     (when current-bar (set-bar! w current-bar))
     w]
    [else ((gui 'open-window) tree #:title title #:width width #:height height #:theme theme
                              #:follow-appearance follow #:on-close on-close)]))

(define (window-root w) (if (native?) (native-window-root w) ((gui 'window-root) w)))
(define (window-close! w) (if (native?) (native-window-close! w) ((gui 'window-close!) w)))
(define (window-closed? w)
  (if (native?) (not (memq w (open-windows (backend)))) ((gui 'window-closed?) w)))
(define (window-run-frame! w) (if (native?) (native-window-render! w) ((gui 'window-run-frame!) w)))

(define (set-bar! w mb) ((backend-window-set-menu-bar! (backend)) (native-window-handle w) mb))
(define (set-menu-bar! mb)
  (cond
    [(native?) (set! current-bar mb)
               (for ([w (in-list (open-windows (backend)))]) (set-bar! w mb))]
    [else ((gui 'set-menu-bar!) mb)]))

(define (wait-for-windows) (if (native?) (native-host-run! (backend)) ((gui 'wait-for-windows))))
(define (run-host-step! #:timeout [timeout 0])
  (if (native?) (native-host-step! (backend) #:timeout timeout) (void)))

;; ---- services -----------------------------------------------------------------------------------

(define (call-soon thunk) (if (native?) (native-host-queue! (backend) thunk) ((gui 'call-soon) thunk)) (void))
(define (call-after ms thunk)
  (define cancel (if (native?) (native-host-after! (backend) ms thunk) ((gui 'call-after) ms thunk)))
  (lambda () (cancel) (void)))
(define (clipboard-text) (if (native?) (native-clipboard-text (backend)) ((gui 'clipboard-text))))
(define (set-clipboard-text! s)
  (if (native?) (native-set-clipboard-text! (backend) s) ((gui 'set-clipboard-text!) s))
  (void))
(define (choose-file w mode on-done #:title [title #f] #:directory [dir #f] #:name [name #f]
                     #:filters [filters '()] #:multiple? [multiple? #f])
  (define d (and dir (if (path? dir) (path->string dir) dir)))
  (cond
    [(native?)
     ;; a native dialog belongs to a window: w, or else the oldest open one
     (define nw (or w (let ([ws (open-windows (backend))]) (and (pair? ws) (car ws)))))
     (if nw
         (native-window-choose-file! nw mode on-done #:title title #:directory d #:name name
                                     #:filters filters #:multiple? multiple?)
         (call-soon (lambda () (on-done #f))))]
    [else ((gui 'choose-file) w mode on-done #:title title #:directory d #:name name
                              #:filters filters #:multiple? multiple?)])
  (void))
(define (system-appearance)
  (if (native?) ((backend-appearance (backend))) ((gui 'system-appearance))))

(define (ask-choice w message buttons on-done #:title [title #f] #:detail [detail #f] #:default [default #f])
  (cond
    [(native?)
     (define nw (or w (let ([ws (open-windows (backend))]) (and (pair? ws) (car ws)))))
     (if nw
         (native-window-ask-choice! nw message buttons on-done #:title title #:detail detail #:default default)
         ;; no window to attach it to: dismissed (headless: answered as with one)
         (let ([answer (and (eq? host 'headless) ((current-choice-answer) message buttons))])
           (call-soon (lambda () (on-done answer)))))]
    [else ((gui 'ask-choice) w message buttons on-done #:title title #:detail detail #:default default)])
  (void))
(define (wait-for-answer start)
  (if (native?) (native-host-wait (backend) start) ((gui 'wait-for-answer) start)))
