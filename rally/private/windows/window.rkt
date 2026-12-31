#lang racket/base
;; Rally's windows, on the host chosen when one is first used (layer 8): the same operations whichever host runs
;; them. Every host is native; racket/gui is never loaded. RALLY_HOST names one:
;;   cocoa     macOS: AppKit directly, through the native driver (host/native/driver.rkt) and the
;;             Cocoa backend (host/cocoa/). The default on macOS.
;;   gtk       Linux and other Unix (Wayland or X11): GTK 4 through the driver and host/gtk/. The
;;             default there.
;;   win32     Windows 10 and 11: user32, gdi32 and IMM32 through the driver and host/win32/ (rally
;;             #54). The default there.
;;   headless  no OS: the driver over host/native/test-backend.rkt, for tests of an application.
;;             The clipboard is in memory, choose-file answers from current-file-choice
;;             (test-backend.rkt: mode title directory name filters multiple? -> paths or #f),
;;             and nothing runs until run-host-step! (or wait-for-windows) does. headless-window-key! and
;;             headless-window-type! press a key or type text in a window as the keyboard would.
;; Only the chosen host's modules are instantiated.
;;
;; The menu bar: macOS (cocoa) shows set-menu-bar!'s data as the application's native menu bar.
;; Every other host draws it (rally #37): open-window puts the tree under a menu-bar frame
;; (elements/menu-strip.rkt) whose strip shows the data, and set-menu-bar! updates that strip in
;; place. The window's shortcuts, Alt, F10 and mnemonics are the strip's there. So window-root's
;; root-element is the frame on those hosts and the tree itself on cocoa; window-content is the
;; tree on every host.
;;
;; Windows are driven by the host's loop, on one thread, the interface thread (base/interface-thread.rkt). A native host's
;; loop has a thread of its own, which the first window starts, so a window lives while the REPL's prompt is free or a
;; server goes on. The headless host's is turned by the test, with run-host-step! (or wait-for-windows), and the thread that
;; does is the interface thread. open-window, window-close!, window-request-close!, ask-choice, choose-file, wait-for-answer
;; and wait-for-windows may be called on any thread, and so may what only looks. What changes a window, an element that is in
;; one, or a signal raises on any other thread: it is for call-soon, call-now or signal-post!.
;;
;; A window is closed when the custodian that was current when it was opened is shut down.
;;
;; A window is a value of its own type, window?, which prints with its title. Closing one that is closed does nothing;
;; every other operation on it is an error of whoever asks. It is an event, ready once the window has closed.
;;
;;   (current-host) -> 'cocoa, 'gtk, 'win32 or 'headless
;;   (current-host-loop)         a parameter, looked at when the host is first used: 'own, the loop runs on a thread of its own;
;;       'stepped, the program turns it with run-host-step!; #f, the default, is 'own but on the headless host
;;   (current-event-wrapper)     a parameter: each event, call-soon thunk, timer and tick runs as (wrap thunk), so that an
;;       application runs them outside whatever it was doing when it entered the loop (rackmac: a command)
;;   A callback runs in the parameterization of the code that gave it: a window's own of its open-window, a call-soon thunk, a
;;       timer and a dialog's answer of the call that was given them
;;   (open-window tree #:title #:width #:height #:theme #:follow-appearance #:can-close? #:on-close #:on-activate #:menu-bar?
;;                     #:x #:y #:screen #:placement #:min-width #:min-height #:resizable? #:owner #:modal? #:icon)
;;       -> a window
;;       #:x #:y: its top left corner in the display #:screen (an index into (screens), default the main one), in
;;       points; #f is the middle. With none of them the system finds it a place, or it is over its owner's middle.
;;       #:placement: where a window was (window-placement), or #f; it wins over those and the size
;;       #:width #:height #:min-width #:min-height: also 'content, what the tree takes by itself
;;       #:min-width #:min-height: the smallest size its content can be given; #:resizable? #f: none at all
;;       #:owner: a window this one stays in front of, and closes with. #:modal? #t: the owner takes no input until then
;;       #:icon: a picture or #f, on Windows; macOS and GNOME show the program's icon
;;       #:follow-appearance: (system-look -> theme); the window follows what the desktop says of looks, and the
;;       signals that the procedure asks, such as a setting. With neither
;;       this nor #:theme, it does so with system-theme, or has the app's theme source (theme.rkt)
;;       #:title: a string, or a signal of one that the window follows. #:edited?, a boolean or a signal: whether there is
;;       something to save, shown by the dot in the close box on macOS and by a dot before the title elsewhere.
;;       #:file: the path of what it shows, #f, or a signal: macOS shows its icon beside the title
;;       #:can-close?: asked when the person closes the window (close box, Command-W, Quit), or the program does with
;;       window-request-close!. A thunk: on #f, or when it raises, the window stays. A procedure of one argument: the
;;       window stays until that argument, a thunk, is called, as from the answer to ask-choice
;;       #:on-close: a thunk run once, on the host's thread, when the person closes the window
;;       (close box, Command-W, Quit), before it closes; window-close! does not run it
;;       #:on-activate: (on? -> any), on the host's thread: #t when the window becomes the key window
;;       (it gets the keyboard: the app came to the front, or the person clicked it), #f when it stops
;;       #:menu-bar: a menu bar of the window's own, for a program whose windows differ in what New, Save or Undo is about
;;       #:menu-bar? (default #t): whether the window shows the drawn menu bar where the host draws
;;       one; #f for a palette or a dialog. On macOS the bar is the application's: ignored there
;;   (set-app-name! s)       the application's name: the menu bar and Dock (macOS), recent files (GTK); call it
;;                           before the first window opens
;;   (window-request-close! w)    closes it as the person does, for a program's own Close command
;;   (window-resize! w width height)   its content's size from now on; #f for one is what the content takes by itself
;;   (window? v)  (window-root w)  (window-close! w)  (window-closed? w)  (window-run-frame! w)
;;   (focus! el)  (focus! el w)       el gets the keyboard focus, in the window it is in. Where it is in none yet, because
;;                                    a signal was set just now that shows it, w is the window that is about to
;;   (window-placement w)             where w is, for #:placement; in a file with placement->datum and
;;                                    datum->placement (native/placement.rkt). Ask in #:on-close to open it there again
;;   (window-width w)  (window-height w)   its content's size now, in whole points
;;   (window-active? w)               whether it has the keyboard. These four are what the window says of itself: a computed
;;                                    that asks one follows it, and only the person, the system and the operations change it
;;   (window-to-front! w)             in front of the program's others, with the keyboard
;;   (set-window-title! w s)          the title bar's text, e.g. the document now shown
;;   (window-content w)      the tree open-window was given (window-root's element on cocoa; below
;;                           the drawn menu bar elsewhere)
;;   (window-menu-strip w)   the drawn menu bar's strip, or #f on cocoa (tests, accessibility)
;;   (set-menu-bar! mb)      menu-bar.rkt's data as the menu bar, updated in place
;;   (wait-for-windows)      returns when every window is closed. A program's main thread ends with it, since Racket exits
;;                           when that thread is done
;;   (run-host-step! #:timeout s)   one turn of a loop that is 'stepped (tests, benchmarks)
;;
;; Services, on the host's thread (the loop wait-for-windows or run-host-step! runs):
;;   (call-soon thunk)                 at the host's next turn
;;   (call-now thunk) -> what it returns   on the interface thread: at once there, and from another thread at the next turn,
;;                                     while this one waits. What it raises is raised here
;;   (call-after ms thunk) -> cancel   once, after ms milliseconds; (cancel) before then stops it
;;   (request-clipboard-text on-text)  (set-clipboard-text! s)      plain text; on-text gets the string or #f
;;                                     once it has come, from the host's loop or at once
;;   (choose-file w mode on-done #:title #:directory #:name #:filters #:multiple? #:add-ending?)
;;       the OS's open (mode 'open), save ('save) or choose-a-folder ('folder) dialog, attached to
;;       window w where the OS can;
;;       it does not block: (on-done paths) runs later, paths a list of paths or #f if
;;       cancelled. filters: (list (list label (list glob ...)) ...), e.g. '(("Markdown" ("*.md")))
;;   (system-appearance) -> what the desktop says of looks now (system-look.rkt); a computed that asks follows it
;;   (screens) -> (listof host-screen)   the displays, the main one first: host-screen-x -y (in the desktop) -w -h,
;;                                       in its own points, -scale, and -work, what bars and docks leave free of it
;;   (window-set-fullscreen! w on? #:screen i)   w fills display i (default: the main one), or leaves
;;                                       full screen; the window hears of its new size as a resize
;;   (ask-choice w message buttons on-done #:title #:detail #:default #:until)
;;       the OS's alert over window w (or the oldest open one, or alone), not blocking: buttons 1 to 3
;;       labels, the affirmative first; #:default the index Return presses. (on-done index) runs
;;       later, index 0-based, or #f when dismissed
;;   (wait-for-answer start) -> v    start: (done -> any) begins a request that calls (done v)
;;       later; the host's loop runs until it does, then v is returned. The modal pattern, for a
;;       command that must have the answer before it returns; safe to call from a handler (it nests), and from another
;;       thread, which waits
;; The headless host's alerts answer from current-choice-answer (message buttons -> index or #f).
(require racket/runtime-path racket/contract/base (for-syntax racket/base) "../mechanisms/menu-bar.rkt" (only-in "../tree/action.rkt" action?) (only-in "../tree/element-author.rkt" element?)
         "../tree/signal.rkt" (only-in "../tree/clipboard.rkt" request-clipboard set-clipboard! clip as-text) (only-in "../base/late.rkt" load-late) (only-in "../base/interface-thread.rkt" check-interface-thread)
         (only-in "../tree/element.rkt" element-focusable? element-descendants element-data) (only-in "../tree/service.rkt" set-host-service-source! host-service program-name)
         (only-in "../tree/backdrop.rkt" backdrop-service? backdrop-service-names backdrop-service-show!)
         (only-in "../drawing/theme.rkt" theme/c has-theme-source?) (only-in "../theme/default.rkt" system-theme) (only-in "../drawing/system-look.rkt" system-look?) (only-in "../runtime/root.rkt" root? root-set-backdrops! root-set-menus! root-focus! element-root-of root-element root-edits root-add-key-hook! root-add-frame-hook! root-perform!) "../host/native/driver.rkt" "../host/native/test-answers.rkt"
         (only-in "../host/native/backend.rkt" backend-window-set-menu-bar! backend-screens
                  backend-window-set-fullscreen! backend-capabilities host-capabilities-os host-capabilities-key-os
                  host-capabilities-native-menu-bar? host-focus host-key host-text host-screen host-screen? host-screen-x host-screen-y
                  host-screen-w host-screen-h host-screen-scale host-screen-work) (only-in "../drawing/picture.rkt" picture?)
         (only-in "../host/native/save-name.rkt" with-ending) (only-in "../base/words.rkt" word)
         "../host/native/placement.rkt" "../base/renamed.rkt" (only-in "../tree/keys.rkt" key/c current-key-os more-keys? await-more-keys!)
         (only-in "../base/host-os.rkt" current-host-os machine-host-os)
         (only-in "../controls/menu.rkt" menus)
         (only-in "../elements/menu-strip.rkt" menu-bar-frame menu-bar-frame-set-bar! menu-bar-frame-content
                  menu-bar-frame-strip)
         (only-in "../tree/owner.rkt" check-program)
         (only-in "../tree/element.rkt" element-within-reach?))
(define size/c (and/c real? positive?))
(define least/c (or/c (>=/c 0) 'content))
(define filters/c (listof (list/c string? (listof string?))))
(define paths/c (or/c #f (listof path?)))
;; What every operation on a window takes but the closing ones: closing a closed window is fine, and anything else is an error.
(define open/c (flat-named-contract 'open-window? (lambda (v) (and (native-window? v) (not (native-window-closed? v))))))
(provide
 current-file-choice current-choice-answer set-event-wrapper!
 host-screen host-screen? host-screen-x host-screen-y host-screen-w host-screen-h host-screen-scale host-screen-work
 (struct-out placement) placement->datum datum->placement
 (contract-out
  [rename native-window? window? (-> any/c boolean?)]
  [screens (-> (listof host-screen?))]
  [window-set-fullscreen! (->* (open/c boolean?) (#:screen exact-nonnegative-integer?) void?)]
  [current-host (-> (or/c 'cocoa 'gtk 'win32 'headless))]
  [open-window (->* (element?) (#:title (or/c string? signal?) #:edited? (or/c boolean? signal?) #:file (or/c #f path-string? signal?)
                                #:width (or/c size/c 'content) #:height (or/c size/c 'content) #:theme (or/c #f theme/c)
                                #:follow-appearance (or/c #f (-> system-look? (or/c #f theme/c))) #:can-close? can-close/c #:on-close (-> any)
                                #:on-activate (-> boolean? any) #:menu-bar? boolean? #:menu-bar (or/c #f menu-bar*?)
                                #:x (or/c #f rational?) #:y (or/c #f rational?) #:screen (or/c #f exact-nonnegative-integer?)
                                #:placement (or/c #f placement?) #:min-width least/c #:min-height least/c #:resizable? boolean?
                                #:owner (or/c #f open/c) #:modal? boolean? #:icon (or/c #f picture?))
                    native-window?)]
  [window-placement (-> open/c placement?)]
  [window-width (-> open/c exact-positive-integer?)]
  [window-height (-> open/c exact-positive-integer?)]
  [window-active? (-> open/c boolean?)]
  [window-to-front! (-> open/c void?)]
  [window-root (-> open/c root?)]
  [focus! (->* (element?) ((or/c #f open/c)) any)]
  [window-content (-> open/c element?)]
  [window-menu-strip (-> open/c (or/c #f element?))]
  [window-close! (-> native-window? any)]
  [window-request-close! (-> native-window? void?)]
  [window-resize! (-> open/c (or/c #f size/c) (or/c #f size/c) void?)]
  [set-window-title! (-> open/c string? void?)]
  [root-window-title (-> root? (or/c #f string?))]
  [window-closed? (-> native-window? boolean?)]
  [window-run-frame! (-> open/c any)]
  [set-menu-bar! (-> menu-bar*? any)]
  [set-application-actions! (-> (or/c #f action?) (or/c #f action?) any)]
  [front-window (-> (or/c #f native-window?))]
  [all-windows (-> (listof native-window?))]
  [wait-for-windows (-> any)]
  [current-host-loop (parameter/c (or/c #f 'own 'stepped))]
  [call-now (-> (-> any) any)]
  [run-host-step! (->* () (#:timeout (or/c #f (>=/c 0))) any)]
  [call-soon (-> (-> any) void?)]
  [call-after (-> (>=/c 0) (-> any) (-> void?))]
  [request-clipboard-text (-> (-> (or/c #f string?) any) void?)]
  [set-clipboard-text! (-> string? void?)]
  [choose-file (->* ((or/c #f open/c) (or/c 'open 'save 'folder) (-> paths/c any))
                    (#:title (or/c #f string?) #:directory (or/c #f path-string?)
                     #:name (or/c #f string?) #:filters filters/c #:multiple? boolean?
                     #:add-ending? (or/c boolean? (-> string? any/c)))
                    void?)]
  [system-appearance (-> system-look?)]
  [ask-choice (->* ((or/c #f open/c) string? (and/c (listof string?) pair? (lambda (l) (<= (length l) 3)))
                    (-> (or/c #f exact-nonnegative-integer?) any))
                   (#:title (or/c #f string?) #:detail (or/c #f string?)
                    #:default (or/c #f exact-nonnegative-integer?)
                    #:until (or/c #f signal? evt?))
                   void?)]
  [wait-for-answer (-> (-> (-> any/c void?) any) any/c)]
  [headless-control (-> procedure?)]
  [headless-close-box! (-> open/c void?)]
  [headless-activate! (-> open/c boolean? void?)]
  [current-event-wrapper (parameter/c (-> (-> any) any))]
  [headless-window-key! (->* (open/c key/c)
                             (#:mods (listof (or/c 'shift 'control 'alt 'meta)) #:unshifted (or/c #f char?))
                             void?)]
  [headless-window-type! (-> open/c string? void?)]
  [set-app-name! (-> string? void?)]))

(define-gone set-event-wrapper! "current-event-wrapper is a parameter that does the same")

(define-runtime-module-path-index cocoa-backend-module "../host/cocoa/backend.rkt")
(define-runtime-module-path-index gtk-backend-module "../host/gtk/backend.rkt")
(define-runtime-module-path-index win32-backend-module "../host/win32/backend.rkt")
(define-runtime-module-path-index phone-backend-module "../host/phone/backend.rkt")
(define-runtime-module-path-index test-backend-module "../host/native/test-backend.rkt")   ; for tests: no program loads it
(define-runtime-module-path-index cocoa-app-module "../host/cocoa/app.rkt")
;; So that `raco make` of a program compiles these too (#506). A submodule, since it is not loaded with the module: what is required for-label is.
(module compiled-too racket/base
  (require (for-label (only-in "../host/cocoa/backend.rkt") (only-in "../host/gtk/backend.rkt") (only-in "../host/win32/backend.rkt") (only-in "../host/phone/backend.rkt") (only-in "../host/cocoa/app.rkt"))))

(define (default-host)
  (case (machine-host-os)
    [(macos) 'cocoa]
    [(linux) 'gtk]
    [(windows) 'win32]
    [else 'phone]))
(define (choose)
  (define h (getenv "RALLY_HOST"))
  (define (needs os name)
    (unless (eq? (system-type 'os) os)
      (error 'rally "RALLY_HOST=~a needs ~a" name (case os [(macosx) "macOS"] [(windows) "Windows"] [else "Linux or another Unix"]))))
  (cond
    [(member h '(#f "")) (default-host)]
    [(equal? h "cocoa") (needs 'macosx "cocoa") 'cocoa]
    [(equal? h "gtk") (needs 'unix "gtk") 'gtk]
    [(equal? h "win32") (needs 'windows "win32") 'win32]
    [(equal? h "phone") 'phone]          ; elsewhere than on a phone: with a library at RALLY_PHONE_LIB
    [(equal? h "headless") 'headless]
    [else (error 'rally "unknown RALLY_HOST ~s: cocoa, gtk, win32, phone or headless" h)]))
;; Chosen when first needed, not when this module loads: a program (a test's first require, say) sets RALLY_HOST
;; while its requires are instantiated, and a module that reaches this one can be instantiated before that one.
(define chosen #f)
(define (the-host)
  (unless chosen (set! chosen (choose)))
  chosen)
(define-syntax (host stx)
  (syntax-case stx ()
    [id (identifier? #'id) #'(the-host)]))
(define (current-host) host)

;; Rally never loads racket/gui, but a program that uses Rally may have (DrRacket runs programs in a process
;; that has): say so, rather than fail later in a way that does not. Asking resolves the module's name, which
;; raises where the collection is not installed, as in a packaged program: then nothing loaded it (rally #170).
(define (refuse-racket/gui host-name)
  (when (with-handlers ([exn:fail:filesystem:missing-module? (lambda (_) #f)])
          (module-declared? 'racket/gui/base #f))
    (error 'rally "the ~a host cannot run in a process that has loaded racket/gui; run one of the two as a program of its own" host-name)))

(define current-host-loop (make-parameter #f #f 'current-host-loop))

(define the-backend #f)
(define the-control #f)
;; #f, or who is starting the host and a semaphore for when it is done. Two threads can come first at once: a program's own, and one that
;; serves a door or a prompt (rally #441). The one that lost waits, but not for a thread that was killed.
(define starting (box #f))
(define (backend)
  (or the-backend
      (let ([now (unbox starting)] [me (current-thread)])
        (cond
          [(and now (eq? (car now) me)) (start-backend!)]      ; what it loads asks for it
          [(and now (not (thread-dead? (car now))))
           (sync (thread-dead-evt (car now)) (semaphore-peek-evt (cdr now)))
           (backend)]
          [else
           (define mine (cons me (make-semaphore 0)))
           (when (box-cas! starting now mine)
             (dynamic-wind void
                           (lambda () (unless the-backend (start-backend!)))
                           (lambda () (set-box! starting #f) (semaphore-post (cdr mine)))))
           (backend)]))))
(define (start-backend!)
  (define loop (or (current-host-loop) (if (eq? host 'headless) 'stepped 'own)))
  (define made
    (case host
      [(gtk)
       ;; racket/gui loads GTK 3, and one process cannot have both: ask before GTK 4 is loaded
       (refuse-racket/gui "GTK")
       (load-late gtk-backend-module 'gtk-backend)]
      [(win32)
       ;; one window procedure per process: racket/gui's windows and Rally's would contend
       ;; for the same message loop
       (refuse-racket/gui "Win32")
       (load-late win32-backend-module 'win32-backend)]
      [(phone) (load-late phone-backend-module 'phone-backend)]
      [(cocoa)
       ;; AppKit has one application per process, and racket/gui's would already be it
       (refuse-racket/gui "Cocoa")
       (load-late cocoa-backend-module 'cocoa-backend)]
      [else (let-values ([(b control) ((load-late test-backend-module 'new-test-backend))])
              (set! the-control control)
              b)]))
  (when (eq? loop 'own) (native-host-own-loop! made))
  (define caps (backend-capabilities made))
  (current-host-os (host-capabilities-os caps))
  (current-key-os (host-capabilities-key-os caps))
  (set! the-backend made)
  made)

;; What a service's module asks (service.rkt): the host's services, and a procedure made into an event of the program's.
;; Asking starts no host and chooses none, unless told to.
(set-host-service-source!
 (lambda (start?)
   (cond [start? (check-interface-thread 'host-service) (native-host-services (backend) #t)]
         [the-backend (native-host-services the-backend #f)]
         [else '()]))
 native-host-callback)

;; The headless host's close box: the person closes w, as a click on it would
(define (headless-close-box! w) ((headless-control) 'close! (native-window-handle w)) (void))
;; The headless host's window comes to the front (#t) or goes behind another (#f), as a click would
(define (headless-activate! w on?) ((headless-control) 'post! (host-focus (native-window-handle w) on?)) (void))

;; The headless host: the person presses key in w with mods held, as the keyboard sends it (down, then up). unshifted
;; is what that key types without Shift, as a US keyboard's #\7 key types #\& with it.
(define (headless-window-key! w key #:mods [mods '()] #:unshifted [unshifted #f])
  (define h (native-window-handle w))
  ((headless-control) 'post! (host-key h 'key-down key mods unshifted))
  ((headless-control) 'post! (host-key h 'key-up key mods unshifted))
  (void))
;; The headless host: the person types text in w, as the system's text input commits it
(define (headless-window-type! w text)
  ((headless-control) 'post! (host-text (native-window-handle w) 'commit text 0 0))
  (void))

;; The application's name, before the first window: on Cocoa the process's name (menu bar, Dock), on
;; GTK the name recent documents are filed under; on Windows the window titles carry it
(define (set-app-name! s)
  (check-program 'set-app-name!)
  (case host
    [(cocoa) ((load-late cocoa-app-module 'set-app-name!) s)]
    [(gtk) ((load-late gtk-backend-module 'gtk-set-app-name!) s)])
  (void))

;; The headless host's control (test-backend.rkt): post host events, read its windows' presents.
(define (headless-control)
  (unless (eq? host 'headless) (raise-arguments-error 'headless-control "the host is not headless" "host" host))
  (backend)
  the-control)


(define current-bar #f)      ; the application's menu bar, of commands, or #f
;; the bar's actions as commands, kept current: a change of an action's enabled? signal shows in every
;; window's bar. The signal is held here for as long as the bar is set.
(define live-bar (signal #f))
;; window -> a box of the menu bar that is its own (open-window's #:menu-bar), as current-bar has it
(define own-bars (make-weak-hasheq))
(define owners (make-weak-hasheq))      ; window -> the one that owns it
;; The bar of a window: its own, or that of the window that owns it, or the application's
(define (bar-of w)
  (define own (hash-ref own-bars w #f))
  (cond [own (unbox own)]
        [(hash-ref owners w #f) => bar-of]
        [else current-bar]))
;; the application's Settings and About (windows/application.rkt), a pair of actions or #f
(define application-actions (signal '(#f . #f)))
(define (set-application-actions! settings about) (signal-set! application-actions (cons settings about)))
(define stop-following void)

;; Whether Rally draws the menu bar: on every host that has no native one it keeps
(define (draws-menu-bar?) (not (host-capabilities-native-menu-bar? (backend-capabilities (backend)))))

;; window -> its menu-bar frame, on the hosts that draw the bar
(define frames (make-weak-hasheq))

;; The two kinds of function here that act on a window (the thread rule above): one that raises on any thread but the interface
;; thread, in its own name, and one that gives its work to that thread and answers with what came of it.
(define-syntax-rule (define/interface-thread (name . formals) body ...)
  (define (name . formals) (check-interface-thread 'name) body ...))
(define-syntax-rule (define/any-thread (name . formals) body ...)
  (define (name . formals) (call-now (lambda () body ...))))

(define/any-thread (open-window tree #:title [title ""] #:edited? [edited? #f] #:file [file #f] #:width [width 480] #:height [height 320] #:theme [theme #f]
                     #:follow-appearance [follow #f] #:can-close? [can-close? (lambda () #t)]
                     #:on-close [on-close void] #:on-activate [on-activate void]
                     #:menu-bar? [bar? #t] #:menu-bar [own-bar #f]
                     #:x [x #f] #:y [y #f] #:screen [screen #f] #:placement [placement #f]
                     #:min-width [min-width 0] #:min-height [min-height 0] #:resizable? [resizable? #t]
                     #:owner [owner #f] #:modal? [modal? #f] #:icon [icon #f])
  (define own-live (and own-bar (live-menu-bar own-bar)))
  (define stop-own void)
  (define frame
    (and bar? (draws-menu-bar?) (menu-bar-frame tree #:bar (cond [own-live (signal-peek own-live)] [owner (bar-of owner)] [else current-bar]))))
  (define w (open-native-window (backend) (or frame tree) #:title title #:edited? edited? #:file file #:width width #:height height
                                #:theme theme #:follow-appearance (or follow (and (not theme) (not (has-theme-source?)) system-theme))
                                #:can-close? can-close? #:on-close (lambda () (stop-own) (on-close))
                                #:x x #:y y #:screen screen #:placement placement #:min-width min-width #:min-height min-height
                                #:resizable? resizable? #:owner owner #:modal? modal? #:icon icon
                                #:on-activate (lambda (in?) (when in? (set! front w) (note-edits! w) (show-native-bar!)) (on-activate in?))))
  (root-set-menus! (native-window-root w) menus)
  (when owner (hash-set! owners w owner))
  (when own-live
    (define shown (box (signal-peek own-live)))
    (hash-set! own-bars w shown)
    (set! stop-own
      (signal-observe! own-live (lambda (mb) (set-box! shown mb) (for ([x (in-list (open-windows (backend)))] #:when (hash-ref frames x #f)) (set-bar! x (bar-of x))) (show-native-bar!)))))
  (unless (draws-menu-bar?)
    (define r (native-window-root w))
    (root-add-frame-hook! r (lambda (r) (note-edits! w)))
    ;; a key that the system's bar left, since its command is off (runtime/root/off.rkt)
    (hash-set! (element-data (root-element r)) 'off-key (lambda (key mods) (let ([bar (bar-of w)]) (and bar (menu-bar-off-because-for bar key mods)))))
    (root-add-key-hook! r (lambda (type key mods) (and (memq type '(key-down key-sequence)) (run-hidden-shortcut! w r key mods)))))
  (define behind (host-service backdrop-service?))
  (when behind
    (root-set-backdrops! (native-window-root w) (backdrop-service-names behind)
                         (lambda (backdrops) ((backdrop-service-show! behind) (native-window-handle w) backdrops))))
  (cond [frame (hash-set! frames w frame)]
        [else (show-native-bar!)])
  w)

(define (window-root w) (native-window-root w))
(define/interface-thread (focus! el [w #f])
  (unless (element-within-reach? el) (check-program 'focus!))
  (define r (if w (window-root w) (element-root-of el)))
  (unless r
    (raise-arguments-error 'focus! "the element is in no window yet; name the window that is about to show it" "element" el))
  ;; for what takes no focus, as a row with a field in it, the first in it that does
  (root-focus! r (or (findf element-focusable? (cons el (element-descendants el))) el)))
(define (window-content w)
  (define f (hash-ref frames w #f))
  (if f (menu-bar-frame-content f) (root-element (native-window-root w))))
(define (window-menu-strip w)
  (define f (hash-ref frames w #f))
  (and f (menu-bar-frame-strip f)))
(define/any-thread (window-close! w) (native-window-close! w))
(define/any-thread (window-request-close! w) (native-window-request-close! w))
(define/interface-thread (window-resize! w width height)
  (native-window-resize! w width height))
;; The title of the window whose root is r, for the inspector; #f when no window has it.
(define (root-window-title r)
  (for/first ([w (in-list (open-windows (backend)))] #:when (eq? (native-window-root w) r)) (native-window-title w)))
(define/interface-thread (set-window-title! w s)
  (native-window-set-title! w s))
(define (window-closed? w) (native-window-closed? w))
(define/interface-thread (window-run-frame! w)
  (native-window-render! w))
(define (window-placement w) (native-window-placement w))
(define (window-width w) (let-values ([(width _h) (native-window-size w)]) width))
(define (window-height w) (let-values ([(_w height) (native-window-size w)]) height))
(define (window-active? w) (native-window-active? w))
(define/interface-thread (window-to-front! w)
  (set! front w)                   ; the system says later that it is the active one
  (native-window-to-front! w)
  (show-native-bar!))

;; The system's own menu bar hears the one key a command shows. Its others come to the window as any key does, and are heard
;; before the focused element, as the shown one is (#296).
(define (run-hidden-shortcut! w r key mods)
  (define bar (bar-of w))
  (define c (and bar (menu-bar-command-for bar key mods #:hidden? #t)))
  (cond [(not c) #f]
        [(more-keys? c) (await-more-keys!) #t]
        [else (root-perform! r (menu-command*-action c)) #t]))

;; A bar that is the application's shows what the editing commands can do in the window at the front (root-edits).
;; Looked at after each of its frames, which every change of focus or selection asks for, and shown at the loop's
;; next turn, not in the middle of a frame. A drawn bar asks its own window when a menu opens.
(define front #f)
(define edits (signal (hasheq)))
(define (note-edits! w)
  (when (or (eq? w front) (not front) (window-closed? front))
    (define now (root-edits (native-window-root w)))
    (unless (equal? now (signal-peek edits)) (call-soon (lambda () (signal-set! edits now))))))

;; The window the person used last or the program put in front since, or the oldest that is open.
(define (all-windows) (open-windows (backend)))
(define (front-window)
  (define open (open-windows (backend)))
  (cond [(memq front open) front] [(pair? open) (car open)] [else #f]))

(define (set-bar! w mb) (menu-bar-frame-set-bar! (hash-ref frames w) mb))
;; The system's menu bar is one for all windows, so it shows the bar of the window in front, or while that has none, the last one shown.
(define (show-native-bar!)
  (unless (draws-menu-bar?)
    (define w (front-window))
    (define mb (and w (bar-of w)))
    (when mb ((backend-window-set-menu-bar! (backend)) (native-window-handle w) mb))))
;; A signal of mb with its actions as commands, and with the application's Settings and About
(define (live-menu-bar mb)
  (computed (lambda ()
              (define ours (signal-ref application-actions))
              (define commands
                (menu-bar-commands (menu-bar-with-application mb (car ours) (cdr ours) (not (draws-menu-bar?)))))
              (if (draws-menu-bar?) commands (menu-bar-ready commands (signal-ref edits))))))
(define/interface-thread (set-menu-bar! mb)
  (check-program 'set-menu-bar!)
  (stop-following)
  (set! live-bar (live-menu-bar mb))
  (set! stop-following (signal-observe! live-bar show-bar!))
  (show-bar! (signal-ref live-bar)))
(define (show-bar! mb)
  (set! current-bar mb)
  (for ([w (in-list (open-windows (backend)))] #:when (hash-ref frames w #f)) (set-bar! w (bar-of w)))
  (show-native-bar!))

(define (wait-for-windows) (native-host-run! (backend)))
(define (run-host-step! #:timeout [timeout 0]) (native-host-step! (backend) #:timeout timeout))

;; ---- services -----------------------------------------------------------------------------------

(define (call-now thunk) (native-host-call (backend) thunk))
(define (call-soon thunk) (native-host-queue! (backend) thunk) (void))
(define (call-after ms thunk)
  (define cancel (native-host-after! (backend) ms thunk))
  (lambda () (cancel) (void)))
(define/interface-thread (request-clipboard-text on-text)
  (backend)   ; a program with no window yet has its system's clipboard too
  (request-clipboard '(text) (lambda (form s) (on-text s)))
  (void))
(define/interface-thread (set-clipboard-text! s)
  (backend)
  (set-clipboard! (clip (as-text s)))
  (void))
(define/any-thread (choose-file w mode on-done #:title [title #f] #:directory [dir #f] #:name [name #f]
                     #:filters [filters '()] #:multiple? [multiple? #f] #:add-ending? [add-ending? #t])
  (define d (and dir (if (path? dir) (path->string dir) dir)))
  ;; a host answers with strings (native/backend.rkt)
  (define (answered chosen)
    (define paths (and chosen (map string->path chosen)))
    (define named (and paths (eq? mode 'save)
                       (if (procedure? add-ending?) (add-ending? (path->string (let-values ([(_folder file _directory?) (split-path (car paths))]) file))) add-ending?)
                       (with-ending (car paths) name filters)))
    (cond [(not named) (on-done paths)]
          [(or (file-exists? named) (directory-exists? named)) (ask-to-replace named)]
          [else (on-done (list named))]))
  ;; the dialog asked about the name as it was typed, so Rally asks about the one with the ending
  (define (ask-to-replace p)
    (define-values (folder file _directory?) (split-path p))
    (ask-choice w (word 'replace-file (path->string file)) (list (word 'replace) (word 'cancel)) #:detail (word 'replacing-loses) #:default 1
                (lambda (answer)
                  (if (eqv? answer 0)
                      (on-done (list p))
                      (choose-file w mode on-done #:title title #:directory folder #:name (path->string file) #:filters filters #:add-ending? add-ending?)))))
  (native-window-choose-file! (dialog-owner w) mode answered #:title title #:directory d #:name name #:filters filters #:multiple? multiple?
                              #:add-ending? (eq? add-ending? #t)))
;; What a dialog is over: w, or for #f the oldest open window; with no window open it stands alone.
(define (dialog-owner w)
  (define open (open-windows (backend)))
  (cond [w w] [(pair? open) (car open)] [else (backend)]))
(define (system-appearance) (native-system-look (backend)))
(define (screens) (native-screens (backend)))
(define/interface-thread (window-set-fullscreen! w on? #:screen [i 0])
  (define n (length (screens)))
  (when (and on? (>= i n))
    (raise-arguments-error 'window-set-fullscreen! "no display has this index" "screen" i "displays" n))
  ((backend-window-set-fullscreen! (backend)) (native-window-handle w) (and on? i))
  (void))

;; until: what ends the question without the person: a signal, once it is true, or an event, once it is ready (rally #669)
(define/any-thread (ask-choice w message buttons on-done #:title [title #f] #:detail [detail #f] #:default [default #f] #:until [until #f])
  (define stop! void)      ; listening to until
  (define withdraw!
    (native-window-ask-choice! (dialog-owner w) message buttons (lambda (i) (stop!) (on-done i)) #:title (or title (program-name)) #:detail detail #:default default))
  (cond
    [(signal? until)
     (set! stop! (signal-observe! until (lambda (over?) (when over? (withdraw!)))))
     (when (signal-peek until) (withdraw!))]
    [until
     (define listener (thread (lambda () (sync until) (call-soon withdraw!))))
     (set! stop! (lambda () (kill-thread listener)))])
  (void))
(define (wait-for-answer start) (native-host-wait (backend) start))
