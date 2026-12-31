#lang racket/base
;; A backend with no OS (layer 3): windows are records, presents are counted, and a test queues
;; host events as a window system would. It proves the driver on every OS and in CI, and is what
;; the driver's tests run against; the GTK and Cocoa backends must behave the same way.
;;
;;   (make-test-backend #:scale s #:appearance look #:services stand-ins) -> (values backend control)
;;   control: (control 'post! event)  queue a host event (a window handle is what open-window gave)
;;            (control 'windows)      the open handles, oldest first
;;            (control 'presents h)   (list frame damage) of the last 64 presents to h, newest first
;;            (control 'resize! h w height [scale])  change a window's size and queue host-resize
;;            (control 'close! h)     the person closes h (its close box): queue host-close
;;            (control 'title h)      (control 'accessibility h) the updates the bridge was handed
;;            (control 'fullscreen h) the index of the screen h fills, or #f
;;            (control 'edited? h)  (control 'file h)     what it says of its document
;;            (control 'dark? h)                          whether its title bar is dark
;;            (control 'cursor h)     the pointer's shape over h
;;            (control 'dragged-out)  (list h data actions picture), the last drag handed out, or #f
;;            (control 'drag-answer h)   what a drop over h would do, as the driver last answered
;;            (control 'appearance! look)  the desktop's look (system-look.rkt) becomes this one
;;            (control 'options h)    the window-options it was opened with
;;            (control 'move! h x y [screen])  the person moves it, and host-move is queued: its corner in a display, the
;;                                                one it is in by default
;;            (control 'maximize! h on?)       the person maximizes it, or puts it back
;;            (control 'input h)      whether the input method was to be on: each change of it, oldest first
;;            (control 'front)        the window that was opened, or brought to the front, last and is open still
;;   (test-backend-control backend) -> its control, for who has only the backend
;;   A window has no frame, and one with no place opens in the middle of the first display. 'resize! keeps to the
;;   smallest size, as a person's resizing does.
;;            (control 'metrics! h m)   what the system covers of h becomes m, a host-metrics: a phone turned, its keyboard shown
;;   #:metrics: a host-metrics that every window opens with, as on a phone; #f (the default): windows have none
;;   #:edited-mark?: whether it has a mark of its own for unsaved changes (default #f, so the title has it)
;;            (control 'popups h)     its open popups, oldest first; 'presents takes one of them too
;;            (control 'popup-place p) (list x y w h), in the window's points, without its margins
;;            (control 'popup-margins p) (list left top right bottom)
;;   #:popups?: whether it has popups of its own, placed in the work area of the window's display; default #f, so that a
;;   program's tests see menus in the window
;;   #:secure-input!: what the window-set-secure-input! of the backend is, or #f (the default)
;;   #:screens: the displays (screens answers them); default one 1440 x 900 display
;;   #:os: the system this host stands in for, 'macos 'windows or 'linux; default this machine's
;;   #:native-menu-bar?: whether it has a native menu bar; default #f, so a drawn bar is used as on the headless host
;;   Both of these are asked by the loop, at the turn after the dialog opened, as the person answers one while the loop runs. So
;;   the parameters are the test's own around its turns, and not those of the window that asked.
;;   current-file-choice: what a file dialog answers, a procedure
;;       (mode title directory name filters multiple? -> (listof path-string) or #f); default: cancelled
;;   current-choice-answer: what an alert answers, (message buttons -> index or #f); default: dismissed
(require racket/contract/base racket/list "event-queue.rkt" (only-in "../../tree/service.rkt" host-service?) "../../tree/print-service.rkt" (only-in "../../tree/clipboard.rkt" memory-clipboard) (only-in "../../tree/global-keys.rkt" memory-global-keys) (only-in "../../mechanisms/notifications.rkt" memory-notifications) (only-in "../../mechanisms/tray.rkt" memory-tray) (only-in "../../tree/app-progress.rkt" memory-app-progress) (only-in "../../tree/keep-awake.rkt" memory-keeper) "backend.rkt" "placement.rkt" "test-answers.rkt" (only-in "../../tree/backdrop.rkt" memory-backdrops) "../../base/geom.rkt" "../../drawing/system-look.rkt" (only-in "../../base/host-os.rkt" host-os/c machine-host-os))
(provide current-file-choice current-choice-answer new-test-backend
         (contract-out
          [make-test-backend (->* () (#:scale (and/c real? positive?) #:appearance system-look?
                                  #:accessibility? boolean? #:screens (listof host-screen?) #:popups? boolean? #:edited-mark? boolean?
                                  #:secure-input! (or/c #f (-> any/c boolean? any))
                                  #:os host-os/c #:native-menu-bar? boolean?
                                  #:metrics (or/c #f host-metrics?)
                                  #:services (listof host-service?))
                                  (values backend? procedure?))]
          [test-backend? (-> any/c boolean?)]
          [test-backend-control (-> backend? procedure?)]))

(struct twin (id [title #:mutable] [w #:mutable] [h #:mutable] [scale #:mutable] [presents #:mutable]
              [updates #:mutable] [closed? #:mutable] [fullscreen #:mutable] [restore #:mutable] [cursor #:mutable]
              options [x #:mutable] [y #:mutable] [screen #:mutable] [maximized? #:mutable] [drag-answer #:mutable]
              [edited? #:auto #:mutable] [file #:auto #:mutable] [input #:auto #:mutable] [dark? #:auto #:mutable] [metrics #:auto #:mutable]) #:transparent)

;; An open popup: its window, and the arguments that placed it.
(struct pop (window [asked #:mutable] [presents #:mutable]))

;; The newest records only, so a long test holds no growing history.
(define (keep-recent l) (if (> (length l) 64) (take l 64) l))

;; backend -> its control
(define controls (make-ephemeron-hasheq))
(define (test-backend? v) (hash-has-key? controls v))
(define (test-backend-control b)
  (hash-ref controls b (lambda () (raise-argument-error 'test-backend-control "a backend of make-test-backend's" b))))

;; For windows/window.rkt, which loads this file when it needs it. By dynamic-require a function with keywords is syntax, and
;; what expands it comes along: 9 MB that stay.
(define (new-test-backend) (make-test-backend))
(define (make-test-backend #:scale [scale0 1] #:appearance [look (make-system-look)] #:accessibility? [a11y? #t]
                           #:screens [screens (list (host-screen 0 0 1440 900 scale0 (rect 0 0 1440 900)))]
                           #:popups? [popups? #f] #:edited-mark? [mark? #f] #:secure-input! [secure-input! #f]
                           #:os [os (machine-host-os)] #:native-menu-bar? [native-menu-bar? #f] #:metrics [metrics #f]
                           #:services [services (list (memory-clipboard) (stand-in-print-service) (memory-global-keys) (memory-notifications) (memory-tray) (memory-app-progress) (memory-keeper)
                                                      (let-values ([(service shown) (memory-backdrops)]) service))])
  (define pops '())   ; the open popups, oldest first
  (define queue (make-event-queue))
  (define wins '())
  (define dragged #f)
  (define order '())   ; the windows, the one in front first
  (define (fitted o)
    (define-values (w h) (values (window-options-width o) (window-options-height o)))
    (define work (host-screen-work (list-ref screens (or (window-options-screen o) 0))))
    (define-values (x y w1 h1) (fit-window (window-options-x o) (window-options-y o) w h work
                                           #:min-width (window-options-min-width o) #:min-height (window-options-min-height o)))
    (if (window-options-place? o) (values x y w1 h1) (values x y w h)))
  ;; the window's size from now on; what it was is what it goes back to
  (define (fill! t w h)
    (unless (twin-restore t) (set-twin-restore! t (cons (twin-w t) (twin-h t))))
    (set-twin-w! t w) (set-twin-h! t h)
    (post! (host-resize t w h (twin-scale t))))
  (define (go-back! t)
    (define size (twin-restore t))
    (set-twin-restore! t #f)
    (set-twin-w! t (car size)) (set-twin-h! t (cdr size))
    (post! (host-resize t (car size) (cdr size) (twin-scale t))))
  (define (maximize! t on?)
    (define work (host-screen-work (list-ref screens (twin-screen t))))
    (unless (eq? on? (twin-maximized? t))
      (set-twin-maximized?! t on?)
      (if on? (fill! t (rect-w work) (rect-h work)) (go-back! t))))
  ;; what is free of t's display, in t's own points
  (define (room-around t)
    (define work (host-screen-work (list-ref screens (twin-screen t))))
    (rect-translate work (- (or (twin-x t) 0)) (- (or (twin-y t) 0))))
  (define (pop-place p)
    (define-values (anchor w h placement direction margins) (apply values (pop-asked p)))
    (define-values (x y) (popup-position anchor w h (room-around (pop-window p)) #:placement placement #:direction direction))
    (list x y w h))
  (define surfaces
    (popup-surfaces (lambda (t) (define r (room-around t)) (values (rect-w r) (rect-h r)))
                    (lambda (t . asked) (define p (pop t asked '())) (set! pops (append pops (list p))) p)
                    (lambda (p . asked) (set-pop-asked! p asked))
                    (lambda (p) (define at (pop-place p)) (values (car at) (cadr at)))
                    #f
                    (lambda (p bm damage) (set-pop-presents! p (keep-recent (cons (list bm damage) (pop-presents p)))))
                    (lambda (p) (set! pops (remq p pops)))))
  ;; an event, or a thunk that makes one when the loop takes it
  (define (post! e) (event-post! queue e))
  (define b
    (make-backend
     #:name 'test #:frame-kinds '() #:start! void
     #:event-evt (lambda () (event-queue-evt queue))
     #:pump! (lambda () (for/list ([e (in-list (event-take! queue))]) (if (procedure? e) (e) e)))
     #:open-window (lambda (o)
                     (define-values (x y w h) (fitted o))
                     (define t (twin (length wins) (window-options-title o) w h scale0 '() '() #f #f #f 'default
                                     o x y (or (window-options-screen o) 0) #f #f))
                     (set! wins (append wins (list t)))
                     (set! order (cons t order))
                     (when (window-options-maximized? o) (maximize! t #t))
                     t)
     #:window-present! (lambda (t bm damage) (set-twin-presents! t (keep-recent (cons (list bm damage) (twin-presents t)))))
     #:window-metrics (and metrics (lambda (t) (or (twin-metrics t) metrics)))
     #:window-size (lambda (t) (values (twin-w t) (twin-h t)))
     #:window-scale twin-scale
     #:window-set-title! set-twin-title!
     #:window-close! (lambda (t) (set-twin-closed?! t #t) (set! pops (filter (lambda (p) (not (eq? (pop-window p) t))) pops)))
     #:window-request-frame! (lambda (t) (post! (host-frame t)))
     #:window-set-input-rect! void
     #:window-set-input-enabled! (lambda (t on?) (unless (and (twin-input t) (eq? on? (car (twin-input t)))) (set-twin-input! t (keep-recent (cons on? (or (twin-input t) '()))))))
     #:window-set-menu-bar! void
     #:window-attach-accessibility! (lambda (t start!)
                                      (start!)
                                      (and a11y? (lambda (u) (set-twin-updates! t (keep-recent (cons u (twin-updates t)))))))
     #:appearance (lambda () look)
     #:choose-file! (lambda (t mode title dir name filters multiple? _add-ending? token)
                      (post! (lambda ()
                               (define paths ((current-file-choice) mode title dir name filters multiple?))
                               (host-file-chosen t token (and paths (map (lambda (p) (if (path? p) (path->string p) p)) paths))))))
     #:ask-choice! (lambda (t message detail buttons default title token)
                     (post! (lambda ()
                              (define answer ((current-choice-answer) message buttons))
                              ;; one that nobody answers stays until it is taken away
                              (if (eq? answer 'waiting) (host-call void) (host-choice-made t token answer))))
                     void)
     #:screens (lambda () screens)
     ;; full screen: the window takes the screen's size, and leaving gives the old size back
     #:window-set-fullscreen! (lambda (t i)
                                (define sc (and i (list-ref screens i)))
                                (unless (equal? i (twin-fullscreen t))
                                  (set-twin-fullscreen! t i)
                                  (cond [sc (fill! t (host-screen-w sc) (host-screen-h sc))]
                                        [else (set-twin-maximized?! t #f) (go-back! t)])))
     #:window-set-cursor! set-twin-cursor!
     #:window-placement (lambda (t)
                          (define s (list-ref screens (twin-screen t)))
                          (define size (or (twin-restore t) (cons (twin-w t) (twin-h t))))
                          (placement (rect (host-screen-x s) (host-screen-y s) (host-screen-w s) (host-screen-h s))
                                     (twin-x t) (twin-y t) (car size) (cdr size)
                                     (cond [(twin-fullscreen t) 'fullscreen] [(twin-maximized? t) 'maximized] [else 'normal])))
     #:window-to-front! (lambda (t) (set! order (cons t (remq t order))) (post! (host-focus t #t)))
     #:window-begin-drag! (lambda (t data actions picture) (set! dragged (list t data actions picture)) #t)
     #:window-answer-drag! set-twin-drag-answer!
     #:popups (and popups? surfaces)
     #:window-set-edited! (and mark? set-twin-edited?!)
     #:window-set-file! set-twin-file! #:window-set-dark! set-twin-dark?!
     ;; the corner stays where the window has room
     #:window-resize! (lambda (t w h)
                        (define o (twin-options t))
                        (define-values (x y w1 h1)
                          (fit-window (twin-x t) (twin-y t) w h (host-screen-work (list-ref screens (twin-screen t)))
                                      #:min-width (window-options-min-width o) #:min-height (window-options-min-height o)))
                        (set-twin-x! t x) (set-twin-y! t y) (set-twin-w! t w1) (set-twin-h! t h1)
                        (post! (host-resize t w1 h1 (twin-scale t))))
     #:window-set-secure-input! secure-input!
     #:services services
     #:capabilities (make-host-capabilities #:os os #:native-menu-bar? native-menu-bar?)))

  (define (control msg . args)
    (case msg
      [(post!) (post! (car args))]
      [(close!) (post! (host-close (car args)))]
      [(windows) (filter (lambda (t) (not (twin-closed? t))) wins)]
      [(presents) (if (pop? (car args)) (pop-presents (car args)) (twin-presents (car args)))]
      [(popups) (filter (lambda (p) (eq? (pop-window p) (car args))) pops)]
      [(popup-place) (pop-place (car args))]
      [(popup-margins) (last (pop-asked (car args)))]
      [(title) (twin-title (car args))]
      [(edited?) (twin-edited? (car args))]
      [(file) (twin-file (car args))]
      [(dark?) (twin-dark? (car args))]
      [(input) (reverse (or (twin-input (car args)) '()))]
      [(fullscreen) (twin-fullscreen (car args))]
      [(cursor) (twin-cursor (car args))]
      [(dragged-out) dragged]
      [(drag-answer) (twin-drag-answer (car args))]
      [(options) (twin-options (car args))]
      [(front) (for/first ([t (in-list order)] #:unless (twin-closed? t)) t)]
      [(maximize!) (maximize! (car args) (cadr args))]
      [(move!)
       (define t (car args))
       (set-twin-x! t (cadr args)) (set-twin-y! t (caddr args))
       (when (pair? (cdddr args)) (set-twin-screen! t (cadddr args)))
       (post! (host-move t))]
      [(accessibility) (twin-updates (car args))]
      [(appearance!) (set! look (car args)) (post! (host-appearance look))]
      [(metrics!) (apply (lambda (t m) (set-twin-metrics! t m) (post! (host-metrics-changed t))) args)]
      [(resize!)
       (define t (car args))
       (set-twin-w! t (max (cadr args) (window-options-min-width (twin-options t))))
       (set-twin-h! t (max (caddr args) (window-options-min-height (twin-options t))))
       (when (pair? (cdddr args)) (set-twin-scale! t (cadddr args)))
       (post! (host-resize t (twin-w t) (twin-h t) (twin-scale t)))]))
  (hash-set! controls b control)
  (values b control))
