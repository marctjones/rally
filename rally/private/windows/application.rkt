#lang racket/base
;; The application (layer 8; rally #344): what a desktop asks of a program and not of one of its windows. Files to open,
;; from the desktop or from a second start; one running copy; the list of recent files; and the Settings and About commands.
;;
;;   (run-application #:id "org.example.notes" #:name "Notes" #:files files
;;                    (lambda (files) (if (null? files) (open-notes #f) (for-each open-notes files))))
;;
;; With #:stay? #t the program goes on when its last window closes, for one that a global key (global-keys.rkt) calls back,
;; until the person quits it or it calls (quit-application!).
;;
;; macOS itself tells an application of files, links and a click on its Dock icon (host/cocoa/app.rkt queues them), and keeps one
;; copy of a packaged one. Elsewhere, and for a program started by racket, a second start hands its files over
;; (base/one-copy.rkt). Both come to one handler, on the interface thread, after the program's start.
(require "../base/contract.rkt" racket/runtime-path racket/list racket/string (for-syntax racket/base)
         "window.rkt" "../tree/action.rkt" "../tree/signal.rkt" "../tree/settings.rkt" "../mechanisms/menu-bar.rkt" "../base/words.rkt" "../base/late.rkt" "../base/one-copy.rkt" "../base/links.rkt"
         (only-in "../tree/service.rkt" set-program!) (only-in "../base/platform-lib.rkt" app-name?)
         (only-in "../tree/owner.rkt" check-program))
(provide
 (contract-out
  [run-application (->* ((-> (listof path?) any) #:id app-name? #:name string?)
                        (#:files (listof path-string?) #:links (listof string?) #:on-link (-> string? any) #:link-schemes (listof link-scheme?) #:one-copy? boolean? #:stay? boolean?
                         #:settings (or/c #f action?) #:about (or/c #f action?))
                        boolean?)]
  [quit-application! (-> void?)]
  [current-application (-> (or/c #f application?))]
  [application? (-> any/c boolean?)]
  [application-id (-> application? string?)]
  [application-name (-> application? string?)]
  [recent-files signal?]
  [note-recent-file! (-> path-string? void?)]
  [forget-recent-files! (-> void?)]
  [recent-files-menu (-> (-> path? any) signal?)]
  [headless-open-files! (->* ((listof path-string?)) (#:links (listof string?)) void?)]))

(define-runtime-module-path-index cocoa-app "../host/cocoa/app.rkt")
(define-runtime-module-path-index cocoa-menu "../host/cocoa/menu.rkt")
(define-runtime-module-path-index gtk-shell "../host/gtk/shell.rkt")
(define-runtime-module-path-index gtk-backend "../host/gtk/backend.rkt")
(define-runtime-module-path-index win32-shell "../host/win32/shell.rkt")
;; So that `raco make` of a program compiles these too (#506). A submodule, since it is not loaded with the module: what is required for-label is.
(module compiled-too racket/base
  (require (for-label (only-in "../host/cocoa/app.rkt") (only-in "../host/cocoa/menu.rkt") (only-in "../host/gtk/shell.rkt") (only-in "../host/gtk/backend.rkt") (only-in "../host/win32/shell.rkt"))))

(struct application (id name) #:transparent)
(define running #f)                ; the application, while run-application runs
(define deliver! void)             ; what takes an event of the desktop's, while it runs
(define (current-application) running)
(define quitting? #f)              ; asked to end: it does once its windows are closed
(define end-stay! void)            ; ends the wait of a program with no window

;; Each window is asked, as its close box would ask. One that stays keeps the program until it is closed.
(define (quit-application!)
  (check-program 'quit-application!)
  (call-soon (lambda ()
               (when running
                 (set! quitting? #t)
                 (for-each window-request-close! (all-windows))
                 (end-stay!)))))
(define (stay-until-quit!)
  (wait-for-windows)
  (unless quitting?
    (wait-for-answer (lambda (done)
                       (set! end-stay! (lambda () (set! end-stay! void) (done #t)))
                       (when quitting? (end-stay!))))
    (stay-until-quit!)))

(define launch-wait 300)           ; ms for macOS to say with which files it started the program; a packaged one hears at once

;; What lets the running copy come to the front on Linux, or #f. The second start never shows a window, so it has no use for it.
(define (activation-token)
  (and (eq? (current-host) 'gtk) (or (getenv "XDG_ACTIVATION_TOKEN") (getenv "DESKTOP_STARTUP_ID"))))

;; The files and links that macOS starts this copy with, which it hands over once the window system runs (#580).
(define (launched-with)
  (define-values (events-evt take!) (values ((load-late cocoa-app 'application-events-evt)) (load-late cocoa-app 'take-application-events!)))
  (call-now (lambda () (screens)))      ; asking for the displays starts the window system
  (define come '())
  (wait-for-answer
   (lambda (done)
     (define listener (thread (lambda () (let loop () (sync events-evt) (set! come (append come (take!))) (loop)))))
     (call-after launch-wait (lambda () (kill-thread listener) (done #t)))))
  (define opened (filter (lambda (e) (and (pair? e) (eq? (car e) 'open))) come))
  (values (append-map cadr opened) (append-map caddr opened)))

(define (full p) (path->complete-path (if (string? p) (string->path p) p)))

(define (run-application open #:id id #:name name #:files [files '()] #:links [links '()] #:on-link [take-link void] #:link-schemes [schemes '()] #:one-copy? [one-copy? #t] #:stay? [stay? #f]
                         #:settings [settings #f] #:about [about #f])
  (when running (raise-arguments-error 'run-application "an application runs already" "application" (application-name running)))
  (define-values (given-links given-files) (partition (lambda (f) (and (string? f) (starts-as-link? f schemes))) files))
  (define given (for/list ([f (in-list given-files)]) (full (or (and (string? f) (file-url->path f)) f))))
  ;; a link comes from whoever wrote the page that it was on
  (define (on-link link)
    (if (or (null? schemes) (own-link? link schemes))
        (unless (link-taken? link) (take-link link))
        (log-warning "rally: a link that is not the application's was left out: ~.80s" link)))
  (when (and one-copy? (eq? (current-host) 'win32)) ((load-late win32-shell 'let-another-copy-forward!)))
  (define claim (and one-copy? (claim-copy! id (lambda ()
                                                    (define-values (more-files more-links) (if (eq? (current-host) 'cocoa) (launched-with) (values '() '())))
                                                    (list (map path->bytes (append given more-files)) (append links given-links more-links) (activation-token))))))
  (cond
    [(and one-copy? (not claim)) #f]
    [else
     (define helpers (make-custodian))
     (dynamic-wind
      (lambda ()
        (set! running (application id name))
        (set! quitting? #f)
        (set-program! id name))
      (lambda ()
        (set-app-name! name)
        (call-now (lambda () (screens) (set-application-actions! settings about)))   ; asking for the displays starts the window system
        (start! open on-link given (append links given-links) settings about claim helpers)
        (if stay? (stay-until-quit!) (wait-for-windows))
        #t)
      (lambda ()
        (set! running #f)
        (set! deliver! void)
        (set! end-stay! void)
        (set-program! #f #f)
        (when claim (release-copy! claim))
        (custodian-shutdown-all helpers)))]))

;; Opens what the program was started with, and from then on what comes.
(define (start! open on-link files links settings about claim helpers)
  (define started? #f)
  (define early '())               ; events that came before, newest first
  (define ready void)              ; ends the wait for macOS
  (define (hand-over! files links)
    (when (pair? files) (set! quitting? #f) (open files))
    (for-each on-link links))
  (define (event! e)
    (cond
      [(and (pair? e) (eq? (car e) 'command)) ((menu-command*-action (cadr e)))]
      [(not started?) (set! early (cons e early)) (ready)]
      [(eq? e 'quit) (set! quitting? #t) (end-stay!)]   ; the host has asked the windows to close
      [(eq? e 'reopen) (unless (front-window) (open '()))]
      [(and (pair? e) (eq? (car e) 'open)) (hand-over! (cadr e) (caddr e))]
      ;; a second start; without files it is for the program itself
      [(and (pair? e) (eq? (car e) 'copy))
       (define-values (files links token) (values (cadr e) (caddr e) (cadddr e)))
       (when token ((load-late gtk-backend 'gtk-set-activation-token!) token))
       (define before (all-windows))
       (if (and (null? files) (null? links)) (unless (front-window) (open '())) (hand-over! files links))
       ;; the last window that this opened, which the system does not call active yet, or the one that is used
       (define opened (filter (lambda (w) (not (memq w before))) (all-windows)))
       (define w (if (pair? opened) (last opened) (front-window)))
       (when w (window-to-front! w))]))
  (set! deliver! (lambda (e) (call-soon (lambda () (event! e)))))
  (parameterize ([current-custodian helpers])
    (when claim
      (receive-messages! claim (lambda (message) (deliver! (list 'copy (map bytes->path (car message)) (cadr message) (caddr message))))))
    (when (eq? (current-host) 'cocoa)
      (define events-evt ((load-late cocoa-app 'application-events-evt)))
      (define take! (load-late cocoa-app 'take-application-events!))
      (thread (lambda () (let loop () (sync events-evt) (for-each deliver! (take!)) (loop))))
      (call-now (lambda () (show-in-application-menu! settings about)))
      (wait-for-answer
       (lambda (done)
         (set! ready (lambda () (set! ready void) (done #t)))
         (call-after launch-wait (lambda () (ready)))))))
  (call-now
   (lambda ()
     (define first-ones (filter (lambda (e) (and (pair? e) (eq? (car e) 'open))) (reverse early)))
     (set! started? #t)
     (open (append files (append-map cadr first-ones)))
     (for-each on-link (append links (append-map caddr first-ones)))
     (for ([e (in-list (reverse early))] #:when (and (pair? e) (eq? (car e) 'copy))) (event! e)))))

;; macOS's application menu, which follows whether they can run now.
(define (show-in-application-menu! settings about)
  (define show! (load-late cocoa-menu 'set-application-commands!))
  (define post! (load-late cocoa-app 'post-application-event!))
  (define commands (computed (lambda () (list (and settings (action->command settings)) (and about (action->command about))))))
  (define (update! both) (show! (car both) (cadr both) (lambda (c) (post! (list 'command c)))))
  (signal-observe! commands update!)
  (update! (signal-ref commands)))

;; The headless host: the desktop hands the application files and links.
(define (headless-open-files! files #:links [links '()])
  (deliver! (list 'open (map full files) links)))

;; ---- recent files ---------------------------------------------------------------------------------------

(define most-recent 10)
;; bytes: a path need not be text
(define kept (setting 'recent-files '() #:contract (listof bytes?)))
(define recent-files (signal-map (lambda (all) (map bytes->path all)) kept))

(define (note-recent-file! given)
  (define p (simplify-path (full given)))
  (define b (path->bytes p))
  (define all (cons b (remove b (signal-peek kept))))
  (signal-set! kept (take all (min most-recent (length all))))
  ;; a program that is no application to the desktop has no list there
  (when running
    (define shell (case (current-host) [(cocoa) cocoa-app] [(gtk) gtk-shell] [(win32) win32-shell] [else #f]))
    (when shell ((load-late shell 'note-recent-document!) p)))
  (void))
(define (forget-recent-files!) (void (signal-set! kept '())))

;; A signal, for a menu: Open Recent with the files that are still there, or nothing while there are none.
(define (recent-files-menu open)
  (signal-map (lambda (paths)
                (define entries
                  (for/list ([p (in-list paths)] #:when (file-exists? p))
                    (define-values (_dir name _dir?) (split-path p))
                    (action 'open-recent (string-replace (path->string name) "&" "&&") #:run (lambda () (open p)))))
                (if (null? entries) '() (list (submenu (word 'open-recent) entries))))
              recent-files))
