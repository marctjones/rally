#lang racket/base
;; The native host driver (layer 3; design §5): everything a window needs that is the same on every
;; OS, over a backend (backend.rkt) that has only the OS calls. Per window it owns the root, the
;; frame it is drawn on, at the window's scale, frame pacing and the accessibility session; for the process
;; it runs one loop that drains the backend's events and the roots' deadlines.
;;
;;   (open-native-window b tree #:title s #:width w #:height h #:theme t) -> native-window
;;       t: a theme or a thunk giving one, as make-root takes; with #:follow-appearance a procedure
;;       (system-look.rkt's look -> theme), the window follows what the desktop says of looks. #:can-close?
;;       is asked first when the person closes the window: a thunk, and on #f, or a raise, it stays; or a procedure of
;;       one argument, and it stays until that argument, a thunk, is called. #:on-close
;;       is a thunk run (on the host's thread) when the person closes the window, before it closes;
;;       native-window-close! does not run it. #:on-activate gets #t when the window becomes the one
;;       the keyboard goes to (the key window) and #f when it stops being it, on the host's thread.
;;       #:x #:y #:screen: its corner in that display; #:placement: where a window was (placement.rkt), which wins
;;       over them and the size; #:title, #:edited? (whether there are unsaved changes) and #:file (the path it shows,
;;       or #f): values, or signals that it follows while it is open; #:min-width #:min-height, of the content; #:resizable?; #:icon.
;;       #:owner: a window this one stays in front of and closes with (its on-close runs then; can-close? is not
;;       asked). #:modal?: until it closes, its owner takes no input, and a click there brings this one forward.
;;       That is a rule for the owner's events (blocker, below): the loop goes on as always
;;       #:menus: controls/menu.rkt's menus, for a tree that opens menus (runtime/menu-service.rkt)
;;   (native-window-placement w)      where w is; (native-window-to-front! w)
;;   (native-window-root w)  (native-window-close! w)  (native-window-render! w)
;;   (native-window-request-close! w)   closes it as the person does: asks can-close?, and runs on-close
;;   (native-window-set-title! w s)   the title bar's text
;;   (native-window-resize! w width height)   its content's size; #f for one is what the tree takes by itself (root.rkt's
;;       root-natural-size). One that is maximized or fills the display gets it when it goes back
;;   The loop. One thread turns it, the interface thread (base/interface-thread.rkt). By default that is whoever calls the
;;   next two; after native-host-own-loop! it is a thread of the driver's
;;   (native-host-run! b)    returns when b's last window has closed: runs the loop on this thread till then, or, where the
;;       loop has a thread of its own, waits
;;   (native-host-step! b #:timeout s)  one turn of it;  (open-windows b)
;;   (native-host-own-loop! b)   from now on b's loop runs on a thread of its own, which native-host-call starts when it is
;;       first needed. What a callback raises there is reported, and the loop goes on
;;   (native-host-call b thunk) -> what thunk returns   thunk runs on the interface thread: at once if this is that thread, or
;;       can be; else at the loop's next turn, with this thread's parameters, while this thread waits. What it raises is raised here
;;   (native-host-queue! b thunk)   run thunk on the host's thread at the loop's next turn, or a later one when
;;                                  what was queued before it takes that turn's share
;;   (native-host-after! b ms thunk) -> cancel   run thunk once, ms from now (cancel: a thunk)
;;   (native-clipboard b)               the system's clipboard (clipboard.rkt), whose later answers come on the host's thread
;;   (native-set-clipboard-text! b s)   sets the system clipboard, plain text
;;   (native-request-clipboard-text b on-text)   (on-text text-or-#f), once it has come
;;   (native-window-choose-file! w mode on-done #:title #:directory #:name #:filters #:multiple?)
;;       an open ('open) or save ('save) dialog over w; on-done gets a list of path strings, or #f
;;       when cancelled, on the host's thread. For w a backend, the dialog stands alone, over no window
;;   (native-window-ask-choice! w message buttons on-done #:title #:detail #:default)
;;       the OS's alert over w (1 to 3 buttons); on-done gets the chosen button's index, or #f when
;;       dismissed, on the host's thread. For w a backend, it stands alone, as a dialog does
;;   (native-host-wait b start) -> v   start: (done -> any); runs b's loop until (done v) is
;;       called, then returns v. The modal pattern (an alert's answer, before Quit goes on); it may
;;       be called from a handler the loop is running, and nests. On another thread it waits, and start runs in the loop
;;   (native-window-frame-times w)  milliseconds of the last frames (style, layout, paint, present),
;;                                  newest first, for the frame-time comparison
;;
;; Frames: a root asks for a frame (its #:request-frame), the driver asks the backend once
;; (window-request-frame!), and the backend's frame clock answers with a host-frame event, so a
;; burst of input costs one frame per vsync.
(require racket/contract/base racket/list racket/match racket/math ffi/unsafe/custodian (only-in "../../drawing/picture.rkt" picture?)
         "../../base/interface-thread.rkt" (only-in "../../base/memory.rkt" give-back-memory!)
         "../../tree/action.rkt" "../../tree/invoker.rkt" "../../tree/signal.rkt" "../../drawing/system-look.rkt" "../../base/geom.rkt" "../../drawing/theme.rkt" "../../tree/element.rkt" "../../runtime/root.rkt" (only-in "../../runtime/menu-service.rkt" menu-service?) "../../tree/drag.rkt"
         (only-in "../../tree/keys.rkt" current-key-os)
         "../../runtime/accessibility-bridge.rkt" (only-in "../../mechanisms/accessibility.rkt" element-semantics) (only-in "../../tree/semantics.rkt" semantics-states) (only-in "../../tree/clipboard.rkt" set-system-clipboard! clipboard clipboard? clipboard-read clipboard-write clipboard-forms memory-clipboard clip as-text) "../../drawing/current-backend.rkt" "../../drawing/drawing-backend.rkt" "backend.rkt" "placement.rkt" "watchdog.rkt"
         (only-in "../../tree/service.rkt" host-service?))

(struct native-window (backend handle root [frame #:mutable] [pending? #:mutable]
                       [closed? #:mutable] [times #:mutable] [session #:mutable] can-close? on-close on-activate
                       owner modal?            ; the native-window it belongs to, or #f; whether that one waits for it
                       [cursor #:mutable]      ; the pointer's shape the backend was last given
                       [popups #:mutable]      ; element -> shown, the overlays that have a popup of the backend's
                       [title #:mutable] [edited? #:mutable]
                       [following #:mutable]    ; what stops following its signals: thunks
                       least                    ; the smallest content it was opened with, a pair
                       [wanted #:mutable]      ; the size to get once it is neither maximized nor full screen, a pair, or #f
                       settings                ; the parameters it was opened with, which its callbacks run in
                       gone                    ; a semaphore, posted when it has closed
                       place extent active     ; signals: its placement, its content's size (a pair), whether it has the keyboard
                       [kept #:auto #:mutable]      ; what its custodian knows it by
                       [typed #:auto #:mutable]     ; the text input the input method was last on for, or #f
                       [secure #:auto #:mutable])   ; (cons focused secure?) as the backend was last told, or #f: not secure
  #:auto-value #f
  ;; what a program holds as its window (windows/window.rkt's window?): opaque, and it prints as one
  ;; as an event it is ready once it has closed, for any number of threads, and gives itself
  #:property prop:evt (lambda (nw) (wrap-evt (semaphore-peek-evt (native-window-gone nw)) (lambda (_) nw)))
  #:property prop:custom-write
  (lambda (nw out mode) (fprintf out "#<window: ~s~a>" (native-window-title nw) (if (native-window-closed? nw) " closed" ""))))
;; A popup of the backend's: its handle, what it was last placed by, its size and the frame it is drawn on.
(struct shown (handle [asked #:mutable] [frame #:mutable]))

(define extent/c (and/c rational? positive?))
(define can-close/c (or/c (-> any/c) (-> (-> any) any)))
(provide
 (contract-out
  [open-native-window (->* (backend? element?)
                           (#:title (or/c string? signal?) #:edited? (or/c boolean? signal?)
                            #:file (or/c #f path-string? signal?) #:width (or/c real? 'content) #:height (or/c real? 'content) #:theme (or/c #f theme/c)
                            #:follow-appearance (or/c #f (-> system-look? (or/c #f theme/c)))
                            #:can-close? can-close/c #:on-close (-> any) #:on-activate (-> boolean? any)
                            #:x (or/c #f rational?) #:y (or/c #f rational?) #:screen (or/c #f exact-nonnegative-integer?)
                            #:placement (or/c #f placement?) #:min-width (or/c (>=/c 0) 'content) #:min-height (or/c (>=/c 0) 'content)
                            #:resizable? boolean? #:owner (or/c #f native-window?) #:modal? boolean? #:icon (or/c #f picture?) #:menus (or/c #f menu-service?))
                           native-window?)]
  [native-window-placement (-> native-window? placement?)]
  [native-window-size (-> native-window? (values exact-positive-integer? exact-positive-integer?))]
  [native-window-active? (-> native-window? boolean?)]
  [native-window-to-front! (-> native-window? void?)]
  [native-window? (-> any/c boolean?)]
  [native-window-closed? (-> native-window? boolean?)]
  [current-event-wrapper (parameter/c (-> (-> any) any))]
  [native-window-root (-> native-window? root?)]
  [native-window-title (-> native-window? string?)]
  [native-window-handle (-> native-window? any/c)]
  [can-close/c contract?]
  [native-window-close! (-> native-window? void?)]
  [native-window-request-close! (-> native-window? void?)]
  [native-window-resize! (-> native-window? (or/c #f extent/c) (or/c #f extent/c) void?)]
  [native-window-set-title! (-> native-window? string? void?)]
  [native-window-render! (-> native-window? void?)]
  [native-window-frame-times (-> native-window? (listof real?))]
  [native-host-run! (->* (backend?) (#:until (-> boolean?)) void?)]
  [native-host-step! (->* (backend?) (#:timeout (or/c #f (>=/c 0))) void?)]
  [open-windows (-> backend? (listof native-window?))]
  [native-host-own-loop! (-> backend? void?)]
  [native-host-call (-> backend? (-> any) any)]
  [native-host-queue! (-> backend? (-> any) void?)]
  [native-host-after! (-> backend? (>=/c 0) (-> any) (-> void?))]
  [native-screens (-> backend? (listof host-screen?))]
  [native-host-services (-> backend? boolean? (listof host-service?))]
  [native-host-callback (-> procedure? procedure?)]
  [native-system-look (-> backend? system-look?)]
  [native-clipboard (-> backend? clipboard?)]
  [native-set-clipboard-text! (-> backend? string? void?)]
  [native-request-clipboard-text (-> backend? (-> (or/c #f string?) any) void?)]
  [native-window-ask-choice! (->* ((or/c native-window? backend?) string? (listof string?) (-> (or/c #f exact-nonnegative-integer?) any))
                                  (#:title (or/c #f string?) #:detail (or/c #f string?)
                                   #:default (or/c #f exact-nonnegative-integer?))
                                  void?)]
  [native-host-wait (-> backend? (-> (-> any/c void?) any) any/c)]
  [native-window-choose-file! (->* ((or/c native-window? backend?) (or/c 'open 'save 'folder)
                                    (-> (or/c #f (listof string?)) any))
                                   (#:title (or/c #f string?) #:directory (or/c #f path-string?)
                                    #:name (or/c #f string?) #:filters (listof (list/c string? (listof string?)))
                                    #:multiple? boolean?)
                                   void?)]))

;; A backend's size in points (AppKit gives flonums) as the root's: a whole number, at least 1, so
;; every element's bounds and the frames made from them are exact. Rounded up, so the frame covers
;; the whole view.
(define (points v) (max 1 (exact-ceiling v)))

;; handle -> native-window, for the windows open in this process. Replaced whole, by the interface thread; any may read it.
(define windows (hasheq))
(define started (hasheq))   ; backend, once started -> what has it set the signals that were posted. Replaced whole, as windows is

;; What the desktop says of looks: backend -> a signal of it, so what is computed from it follows its changes.
;; Asking starts no window system; what is known without one is the answer until the first window starts it.
(define looks (make-weak-hasheq))
(define (look-signal b) (hash-ref! looks b (lambda () (signal ((backend-appearance b)) #:name 'system-look))))
(define (native-system-look b) (signal-ref (look-signal b)))

(define (ensure-started! b)
  (unless (hash-ref started b #f)
    (void (current-drawing-backend))     ; raises, with the reason, where nothing can be drawn
    ((backend-start! b))
    ;; a signal written from another thread (signal-post!) is set here, on the host's thread. Of several hosts, as tests have
    ;; them, each is woken, since any may be the one whose loop is waited for
    (define wake (posted-signals-wake b))
    (set! started (hash-set started b wake))
    (signal-set! (look-signal b) ((backend-appearance b)))
    (set-signal-wake! (lambda () (for ([wake (in-hash-values started)]) (wake))))
    ;; and one posted before there was a loop to wake asks for its look now (rally #473)
    (when (sync/timeout 0 signals-posted-evt) (wake))
    ;; what elements copy and paste is the system's clipboard
    (set-system-clipboard! (native-clipboard b))))

;; The displays: the OS is asked once its window system has started (GTK knows none before).
(define (native-screens b) (ensure-started! b) ((backend-screens b)))

;; The services b has (tree/service.rkt): with start?, once its window system has started; otherwise only if it has
;; already, so that asking for one in a program with no window starts nothing.
(define (native-host-services b start?)
  (when start? (ensure-started! b))
  (if (hash-ref started b #f) (backend-services b) '()))
;; proc as a service calls it back: an event, in the settings of who gave it.
(define (native-host-callback proc)
  (define s (settings-now))
  (lambda args (in-settings s (lambda () (apply perform proc args)))))

(define (open-native-window b tree #:title [title "Rally"] #:edited? [edited? #f] #:file [file #f] #:width [w 640] #:height [h 480]
                            #:theme [theme #f] #:follow-appearance [given-follow #f] #:can-close? [can-close? (lambda () #t)]
                            #:on-close [on-close void]
                            #:on-activate [on-activate void]
                            #:x [x #f] #:y [y #f] #:screen [screen #f] #:placement [placement #f]
                            #:min-width [min-width 0] #:min-height [min-height 0] #:resizable? [resizable? #t]
                            #:owner [owner #f] #:modal? [modal? #f] #:icon [icon #f] #:menus [menus #f])
  (when (and owner (native-window-closed? owner))
    (raise-arguments-error 'open-window "the owner is closed" "owner" owner))
  (when (and modal? (not owner))
    (raise-arguments-error 'open-window "a modal window needs an owner" "modal?" modal?))
  (ensure-started! b)
  (define displays ((backend-screens b)))
  (when (and screen (not placement) (>= screen (length displays)))
    (raise-arguments-error 'open-window "no display has this index" "screen" screen "displays" (length displays)))
  ;; in the settings of now, whenever it runs, and still heard by the computed signal below
  (define follow
    (and given-follow (let ([opener (settings-now)]) (lambda (look) (in-settings opener (keep-reading (lambda () (given-follow look))))))))
  ;; The theme that follow gives, again when the desktop's look or a signal that follow reads changes; #f when it fails.
  (define followed
    (and follow
         (computed (lambda () (let ([look (signal-ref (look-signal b))]) (perform #:default #f follow look))) #:equal? eq?)))
  (define t (if followed (signal-peek followed) theme))
  (define nw-box (box #f))
  ;; the root is there before its window, which may open at the size of what the root holds
  (define r (make-root tree #:theme t #:scale (if (pair? displays) (host-screen-scale (list-ref displays (or screen 0))) 1)
                       #:menus menus #:request-frame (lambda () (request! (unbox nw-box)))))
  (when follow (set-root-theme-maker! r (lambda () (follow ((backend-appearance b))))))
  (define sized? (and (not placement) (or (eq? w 'content) (eq? h 'content))))
  (define-values (w0 h0 least-w least-h) (opening-size r w h min-width min-height (and (pair? displays) (list-ref displays (or screen 0)))))
  (define-values (w1 h1) (if placement (values (placement-width placement) (placement-height placement)) (values w0 h0)))
  (define-values (x1 y1 screen1)
    (cond [placement (values (placement-x placement) (placement-y placement) (screen-of placement displays))]
          [(or x y screen) (values x y screen)]
          ;; with no place of its own, over the middle of its owner
          [owner (define at (native-window-placement owner))
                 (define-values (ox oy) (centred-in at w1 h1))
                 (values ox oy (screen-of at displays))]
          ;; a window with a place is brought wholly into what is free of its display, which one as large as what it holds may need
          [(and sized? (pair? displays)) (values #f #f 0)]
          [else (values #f #f #f)]))
  (define state (if placement (placement-state placement) 'normal))
  (define handle
    ((backend-open-window b)
     (make-window-options (title-shown b (now title) (now edited?)) w1 h1 #:x x1 #:y y1 #:screen screen1 #:maximized? (eq? state 'maximized)
                          #:min-width least-w #:min-height least-h #:resizable? resizable?
                          #:owner (and owner (native-window-handle owner)) #:modal? modal? #:icon icon)))
  (define-values (cw ch) ((backend-window-size b) handle))
  (define scale ((backend-window-scale b) handle))
  (root-resize! r (points cw) (points ch) scale)
  (define nw (native-window b handle r #f #f #f '() #f can-close? on-close on-activate owner modal? 'default (hasheq) (now title) (now edited?) '() (cons least-w least-h) #f (settings-now) (make-semaphore 0)
                            (signal ((backend-window-placement b) handle) #:name 'window-placement)
                            (signal (cons (points cw) (points ch)) #:name 'window-size) (signal #f #:name 'window-active)))
  (set-box! nw-box nw)
  (when (backend-popups b) (root-set-popup-host! r (popup-host-of nw (backend-popups b))))
  (set! windows (hash-set windows handle nw))
  (root-set-drag-out! r (lambda (d) (hand-out! nw d)))
  (attach-bridge! nw)
  (when modal?
    (root-dismiss-overlays! (native-window-root owner))
    (let-go-of-pointer! (native-window-root owner)))
  (when (eq? state 'fullscreen) ((backend-window-set-fullscreen! b) handle (or screen1 0)))
  (follow! nw followed (lambda (t) (when t (root-set-theme! r t))))
  (follow! nw title (lambda (s) (native-window-set-title! nw s)))
  (follow! nw edited? (lambda (on?) (set-native-window-edited?! nw (and on? #t)) (show-edited! nw)))
  (follow! nw file (lambda (path) (show-file! nw path)))
  (when (native-window-edited? nw) (show-edited! nw))
  (when (now file) (show-file! nw (now file)))
  (request! nw)
  (keep-in-custodian! nw)
  (give-back-when-left-alone! b)
  nw)

;; A window is its opener's custodian's, whose shutdown closes it. That is told in atomic mode, on any thread, so it only
;; queues the close.
(define (keep-in-custodian! nw)
  (define (close-soon! nw) (queue! (native-window-backend nw) (job #f (lambda () (native-window-close! nw)))))
  (define kept (register-custodian-shutdown nw close-soon!))
  (unless kept
    (native-window-close! nw)
    (raise-arguments-error 'open-window "the custodian is shut down" "custodian" (current-custodian)))
  (set-native-window-kept! nw kept))

;; The size to open at and the smallest, where 'content is what r's tree takes by itself: at the width that is given, if one
;; is. No more than is free of the display; what has no end of its own, as a drawing that takes all there is, gets the usual size.
(define (opening-size r w h min-w min-h display)
  (define (given v) (and (not (eq? v 'content)) v))
  (define-values (free-w free-h)
    (if display (let ([work (host-screen-work display)]) (values (rect-w work) (rect-h work))) (values +inf.0 +inf.0)))
  (define (some v usual most) (if (and (rational? v) (positive? v)) (min (ceiling v) most) usual))
  (cond
    [(memq 'content (list w h min-w min-h))
     (define-values (natural-w natural-h) (root-natural-size r (given w)))
     (define content-w (if (given w) (let-values ([(own _h) (root-natural-size r)]) own) natural-w))
     (values (or (given w) (some natural-w 480 free-w)) (or (given h) (some natural-h 320 free-h))
             (or (given min-w) (some content-w 0 free-w)) (or (given min-h) (some natural-h 0 free-h)))]
    [else (values w h min-w min-h)]))

;; ---- what a window says of its document: values, or signals that it follows while it is open ----------------

(define (now v) (if (signal? v) (signal-peek v) v))
(define (follow! nw v show!)
  (when (signal? v) (set-native-window-following! nw (cons (signal-observe! v show!) (native-window-following nw)))))
;; Where the system has no mark for unsaved changes, the title has one, before the name as GNOME's programs have it, where
;; a title that is cut short still shows it.
(define (title-shown b title edited?)
  (if (and edited? (not (backend-window-set-edited! b))) (string-append "\u2022 " title) title))
(define (show-title! nw)
  (define b (native-window-backend nw))
  ((backend-window-set-title! b) (native-window-handle nw) (title-shown b (native-window-title nw) (native-window-edited? nw))))
(define (show-edited! nw)
  (define mark! (backend-window-set-edited! (native-window-backend nw)))
  (if mark! (mark! (native-window-handle nw) (native-window-edited? nw)) (show-title! nw)))
(define (show-file! nw path)
  (define set-file! (backend-window-set-file! (native-window-backend nw)))
  (when set-file! (set-file! (native-window-handle nw) (and path (path->string (path->complete-path path))))))

;; Ends what the pointer is doing in a window that is to hear no more of it: a release outside every element, which ends
;; a press or a drag and makes no click, and then the pointer is gone.
(define (let-go-of-pointer! r)
  (root-pointer! r 'pointer-up nowhere nowhere)
  (root-pointer! r 'pointer-leave nowhere nowhere))
(define nowhere -1e9)   ; not just outside the window, where a popup may be

;; The root's popups, on the backend's: one is asked to move only when what places it has changed.
(define (popup-host-of nw p)
  (define h (native-window-handle nw))
  (popup-host (lambda () ((popup-surfaces-room p) h))
              (lambda (el anchor w ht placement direction margins)
                (define asked (list anchor (points w) (points ht) placement direction margins))
                (define s (hash-ref (native-window-popups nw) el #f))
                (cond
                  [(not s) (set-native-window-popups! nw (hash-set (native-window-popups nw) el
                                                                   (shown (apply (popup-surfaces-open! p) h asked) asked #f)))]
                  [(not (equal? asked (shown-asked s)))
                   (apply (popup-surfaces-place! p) (shown-handle s) asked)
                   (set-shown-asked! s asked)])
                ((popup-surfaces-position p) (shown-handle (hash-ref (native-window-popups nw) el))))
              (lambda (el)
                (define s (hash-ref (native-window-popups nw) el #f))
                (set-native-window-popups! nw (hash-remove (native-window-popups nw) el))
                (when s ((popup-surfaces-close! p) (shown-handle s))))))

(define (screen-of p displays)
  (placement-screen-index p (for/list ([s (in-list displays)])
                              (rect (host-screen-x s) (host-screen-y s) (host-screen-w s) (host-screen-h s)))))

;; ---- where a window is, how large, and whether it has the keyboard ------------------------------------------

;; Its place and size are the system's: each is asked for when it is read, so it is right at once after a change that the
;; program made. The signal beside it is what a computed that reads it depends on, set when the system tells of a change.
(define (native-window-placement nw)
  (when (native-window-closed? nw) (raise-arguments-error 'window-placement "the window is closed" "window" nw))
  (void (signal-ref (native-window-place nw)))
  (place-now nw))
(define (native-window-size nw)
  (void (signal-ref (native-window-extent nw)))
  (define size (extent-now nw))
  (values (car size) (cdr size)))
(define (native-window-active? nw) (signal-ref (native-window-active nw)))
(define (note-place! nw)
  (with-transaction
    (signal-set! (native-window-place nw) (place-now nw))
    (signal-set! (native-window-extent nw) (extent-now nw))))
(define (extent-now nw)
  (define-values (w h) ((backend-window-size (native-window-backend nw)) (native-window-handle nw)))
  (cons (points w) (points h)))
(define (place-now nw)
  (define p ((backend-window-placement (native-window-backend nw)) (native-window-handle nw)))
  (define size (native-window-wanted nw))   ; what it goes back to is that by now
  (if size (struct-copy placement p [width (car size)] [height (cdr size)]) p))
(define (native-window-to-front! nw)
  (unless (native-window-closed? nw)
    ((backend-window-to-front! (native-window-backend nw)) (native-window-handle nw)))
  (void))

;; The open windows that belong to nw, and the one it waits for, or #f: a modal one of its own, or the one that waits for.
(define (owned-by nw)
  (for/list ([w (in-list (hash-values windows))] #:when (eq? (native-window-owner w) nw)) w))
(define (blocker nw)
  (define m (findf native-window-modal? (owned-by nw)))
  (and m (or (blocker m) m)))

(define (request! nw)
  (when (and nw (not (native-window-pending? nw)) (not (native-window-closed? nw)))
    (set-native-window-pending?! nw #t)
    ((backend-window-request-frame! (native-window-backend nw)) (native-window-handle nw))))

;; The accessibility bridge, when the backend has one: once the backend says that somebody listens, the session diffs
;; the tree after each frame and hands the changes to the backend's adapter.
(define (attach-bridge! nw)
  (define r (native-window-root nw))
  (define early? #f)   ; whether the backend asked before there was a session
  (define (start!)
    (define s (native-window-session nw))
    (if s
        (in-settings (native-window-settings nw) (lambda () (accessibility-session-start! s)))
        (set! early? #t)))
  (define adapter ((backend-window-attach-accessibility! (native-window-backend nw)) (native-window-handle nw) start!))
  (when adapter (set-native-window-session! nw (attach-accessibility! r adapter #:start? early?))))

;; w and h are the root's whole points.
(define (ensure-frame! nw w h s)
  (unless (frame-of? (native-window-frame nw) w h s)
    (set-native-window-frame! nw (new-frame w h s (backend-frame-kinds (native-window-backend nw)) #:old (native-window-frame nw)))))
;; A frame for w x h points, of a kind the backend shows. old: one whose memory it may take over; a host copies what it presents.
(define (new-frame w h s kinds #:transparent? [transparent? #f] #:old [old #f])
  ((drawing-backend-make-frame (current-drawing-backend)) (pixels w s) (pixels h s) s transparent? kinds old))
(define (pixels v s) (inexact->exact (ceiling (* s v))))
(define (frame-of? f w h s) (and f (= (frame-wide f) (pixels w s)) (= (frame-high f) (pixels h s)) (= (frame-scale f) s)))
;; Paints damage on f and presents that, by (paint f damage) and (present f damage), which answer #f when the texture f is
;; on is lost, as memory never is: then all is painted on a frame of pixels in memory, which stays. -> the frame that was presented
(define (paint-and-present f damage all paint present)
  (cond
    [(and (paint f damage) (or (present f damage) (frame-stride f))) f]
    [else
     (define in-memory (new-frame (rect-w all) (rect-h all) (frame-scale f) '() #:transparent? (frame-transparent? f)))
     (paint in-memory (list all))
     (present in-memory (list all))
     in-memory]))

;; What the frame changed in the popups that are the backend's.
(define (render-popups! nw s)
  (define r (native-window-root nw))
  (for ([d (in-list (root-popup-damage r))])
    (define el (car d)) (define b (element-bounds el))
    (define p (hash-ref (native-window-popups nw) el))
    (match-define (list _ own-w own-h _ _ (list left top right bottom)) (shown-asked p))
    (define-values (w h) (values (+ own-w left right) (+ own-h top bottom)))
    (define-values (x y) (values (- (rect-x b) left) (- (rect-y b) top)))   ; the corner of the popup, in the window's points
    (define backend (native-window-backend nw))
    (define old? (frame-of? (shown-frame p) w h s))
    (define all (rect 0 0 w h))
    (define damage (if old? (for/list ([c (in-list (cdr d))]) (rect-translate c (- x) (- y))) (list all)))
    (set-shown-frame! p
      (paint-and-present (if old? (shown-frame p) (new-frame w h s (backend-frame-kinds backend) #:transparent? #t)) damage all
                         (lambda (f rects) (root-paint-popup! r el f (for/list ([c (in-list rects)]) (rect-translate c x y))))
                         (lambda (f rects) ((popup-surfaces-present! (backend-popups backend)) (shown-handle p) f rects))))))

;; One frame: style, layout, paint the damage, present it.
(define (render! nw)
  (set-native-window-pending?! nw #f)
  (unless (native-window-closed? nw)
    (define b (native-window-backend nw)) (define h (native-window-handle nw))
    (define r (native-window-root nw))
    (define t0 (current-inexact-milliseconds))
    (define-values (w ht) ((backend-window-size b) h))
    (define s ((backend-window-scale b) h))
    (root-resize! r (points w) (points ht) s)
    (ensure-frame! nw (points w) (points ht) s)
    (define damage (root-frame! r))
    (unless (and (null? damage) (null? (root-popup-damage r)))
      (render-popups! nw s)
      (unless (null? damage)
        (set-native-window-frame! nw
          (paint-and-present (native-window-frame nw) damage (rect 0 0 (points w) (points ht))
                             (lambda (f rects) (root-paint! r f rects))
                             (lambda (f rects) ((backend-window-present! b) h f rects)))))
      (set-native-window-times! nw (take-up-to (cons (- (current-inexact-milliseconds) t0) (native-window-times nw)) 240)))
    (update-input-method! nw)
    (update-secure-input! nw #:look-again? #t)
    (update-cursor! nw)))

;; After the pointer's own events, and after a frame, which may have put something else under a pointer at rest.
(define (update-cursor! nw)
  (unless (native-window-closed? nw)
    (define shape (root-cursor (native-window-root nw)))
    (unless (eq? shape (native-window-cursor nw))
      (set-native-window-cursor! nw shape)
      ((backend-window-set-cursor! (native-window-backend nw)) (native-window-handle nw) shape))))

;; The input method is on while a text input has the focus, its candidate window beside the caret
;; (root-caret-rect), or beside the element when it keeps no caret rectangle.
(define (update-input-method! nw)
  (define b (native-window-backend nw)) (define h (native-window-handle nw))
  (define f (root-focused (native-window-root nw)))
  (define text? (and f (eq? (element-type-role (element-type f)) 'text-input)))
  ;; from one text input to another it is turned off and on, so that no composition goes along (rally #44)
  (when (and text? (native-window-typed nw) (not (eq? f (native-window-typed nw)))) ((backend-window-set-input-enabled! b) h #f))
  (set-native-window-typed! nw (and text? f))
  ((backend-window-set-input-enabled! b) h (and text? #t))
  (when text? ((backend-window-set-input-rect! b) h (or (root-caret-rect (native-window-root nw)) (element-absolute-bounds f)))))

;; While a password field has the focus, no other program is to see the keys. Told as soon as the focus has moved, before
;; the next key; a field may also become one, or stop being one, which a frame shows.
(define (update-secure-input! nw #:look-again? [again? #f])
  (define tell! (backend-window-set-secure-input! (native-window-backend nw)))
  (define was (native-window-secure nw))
  (define f (root-focused (native-window-root nw)))
  (when (and tell! (not (native-window-closed? nw)) (or again? (not was) (not (eq? f (car was)))))
    (define secure? (and f (memq 'protected (semantics-states (element-semantics f))) #t))
    (set-native-window-secure! nw (cons f secure?))
    (unless (eq? secure? (and was (cdr was))) (tell! (native-window-handle nw) secure?))))
(define (end-secure-input! nw)
  (define was (native-window-secure nw))
  (set-native-window-secure! nw #f)
  (when (and was (cdr was)) ((backend-window-set-secure-input! (native-window-backend nw)) (native-window-handle nw) #f)))

(define (take-up-to l n) (if (> (length l) n) (take l n) l))
(define (native-window-render! nw) (in-settings (native-window-settings nw) (lambda () (render! nw))))
(define (native-window-frame-times nw) (native-window-times nw))

(define (native-window-set-title! nw s)
  (unless (native-window-closed? nw)
    (set-native-window-title! nw s)
    (show-title! nw))
  (void))

(define (native-window-resize! nw w h)
  (unless (native-window-closed? nw)
    (define r (native-window-root nw))
    (define-values (natural-w natural-h) (if (and w h) (values w h) (root-natural-size r w)))
    ;; What has no end of its own, as a drawing that takes all there is, stays as it is. Up to a whole point, so that no
    ;; host rounds the width to less than a line of text needs.
    (define (some v now least) (max least (if (and (rational? v) (positive? v)) (ceiling v) now)))
    (set-native-window-wanted! nw (cons (some (or w natural-w) (root-width r) (car (native-window-least nw)))
                                        (some (or h natural-h) (root-height r) (cdr (native-window-least nw)))))
    (give-wanted-size! nw))
  (void))
(define (give-wanted-size! nw)
  (define size (native-window-wanted nw))
  (define b (native-window-backend nw))
  (define h (native-window-handle nw))
  (when (and size (eq? (placement-state ((backend-window-placement b) h)) 'normal))
    (set-native-window-wanted! nw #f)
    ((backend-window-resize! b) h (car size) (cdr size))))

(define (native-window-close! nw)
  (unless (native-window-closed? nw)
    (set-native-window-closed?! nw #t)
    (for ([stop! (in-list (native-window-following nw))]) (stop!))
    ;; what belongs to it goes first, while it is still there
    (for ([w (in-list (owned-by nw))] #:unless (native-window-closed? w))
      (perform-for w (native-window-on-close w))
      (native-window-close! w))
    (end-secure-input! nw)
    (define s (native-window-session nw))
    (when s (detach-accessibility! s))
    (root-close! (native-window-root nw))
    ((backend-window-close! (native-window-backend nw)) (native-window-handle nw))
    (set! windows (hash-remove windows (native-window-handle nw)))
    (when (native-window-kept nw) (unregister-custodian-shutdown nw (native-window-kept nw)))
    (semaphore-post (native-window-gone nw)))
  (void))

;; As the person closes it (close box, Command-W, Quit). It stays when the program says no, or fails to say; else the
;; program hears so, then it closes. Asking may run the loop, and close it meanwhile. A can-close? that takes an
;; argument answers by calling it, now or later.
(define (native-window-request-close! nw)
  (define (go!)
    (unless (native-window-closed? nw)
      (perform-for nw (native-window-on-close nw))
      (native-window-close! nw)))
  (define can-close? (native-window-can-close? nw))
  (define waits-for (blocker nw))
  (cond
    [(native-window-closed? nw) (void)]
    [waits-for (native-window-to-front! waits-for)]
    [(procedure-arity-includes? can-close? 0) (when (perform-for nw #:default #f can-close?) (go!))]
    [else (perform-for nw can-close? go!)])
  (void))

;; ---- events --------------------------------------------------------------------------------

(define (window-of handle) (hash-ref windows handle #f))

(define (dispatch! b e)
  (cond
    ;; even when the window closed meanwhile, the caller hears how its dialog ended
    [(host-file-chosen? e)
     (answer! (host-file-chosen-token e) (host-file-chosen-paths e))]
    [(host-choice-made? e)
     (answer! (host-choice-made-token e) (host-choice-made-index e))]
    ;; a menu-bar.rkt command's action (the backend passes it as the id). The bar may be the application's, so
    ;; the action runs even when its window has closed
    [(host-menu? e)
     (define a (host-menu-id e))
     (define nw (window-of (host-menu-window e)))
     (when (procedure? a) (if nw (root-perform! (native-window-root nw) a) (perform a)))]
    ;; the look the windows already have is no change, whoever says so
    [(host-appearance? e)
     (unless (equal? (host-appearance-look e) (signal-peek (look-signal b)))
       (signal-set! (look-signal b) (host-appearance-look e)))]
    [(host-drag-ended? e) (handed-back! (host-drag-ended-action e))]
    ;; a service's own news (tree/service.rkt): the driver knows nothing of it
    [(host-call? e) ((host-call-thunk e))]
    [else
     (define nw (window-of (event-window e)))
     (when nw
       (define r (native-window-root nw))
       (define waits-for (blocker nw))
       (cond
         [(and waits-for (or (asks-for-window? e) (input? e))) (when (asks-for-window? e) (native-window-to-front! waits-for))]
         [(host-frame? e) (render! nw)]
         [(host-resize? e) (give-wanted-size! nw) (note-place! nw) (request! nw)]
         [(host-move? e) (note-place! nw)]
         [(host-popup-moved? e) (request! nw)]
         [(host-popups-dismissed? e) (root-dismiss-overlays! r)]
         [(host-close? e) (native-window-request-close! nw)]
         [(host-pointer? e)
          (root-pointer! r (host-pointer-type e) (host-pointer-x e) (host-pointer-y e)
                         #:button (or (host-pointer-button e) 'left) #:clicks (max 1 (host-pointer-clicks e))
                         #:mods (host-pointer-mods e) #:device (host-pointer-device e) #:id (host-pointer-id e)
                         #:pressure (host-pointer-pressure e))
          (update-cursor! nw)]
         [(host-wheel? e)
          (root-pointer! r 'wheel (host-wheel-x e) (host-wheel-y e) #:dx (host-wheel-dx e) #:dy (host-wheel-dy e)
                         #:mods (host-wheel-mods e) #:phase (host-wheel-phase e))]
         [(host-gesture? e)
          (root-gesture! r (host-gesture-type e) (host-gesture-x e) (host-gesture-y e) #:phase (host-gesture-phase e)
                         #:scale (host-gesture-scale e) #:angle (host-gesture-angle e)
                         #:direction (host-gesture-direction e) #:mods (host-gesture-mods e))]
         [(host-key? e) (root-key! r (host-key-type e) (host-key-key e) #:mods (host-key-mods e) #:unshifted (host-key-unshifted e))]
         [(host-text? e) (text-input! r e)]
         ;; a window that waits for a modal one takes no drop
         [(host-drag-over? e)
          (define-values (data actions)
            (if waits-for (values #f '()) (told (host-drag-over-data e) (host-drag-over-actions e) (host-drag-over-mods e))))
          (unless data (root-drag-leave! r))
          ((backend-window-answer-drag! (native-window-backend nw)) (native-window-handle nw)
           (and data (root-drag-over! r (host-drag-over-x e) (host-drag-over-y e) data #:actions actions
                                      #:mods (host-drag-over-mods e))))]
         [(host-drag-leave? e) (root-drag-leave! r)]
         [(host-drop? e)
          (define-values (data actions)
            (if waits-for (values #f '()) (told (host-drop-data e) (host-drop-actions e) (host-drop-mods e))))
          (unless data (root-drag-leave! r))
          (define done
            (and data (root-drop! r (host-drop-x e) (host-drop-y e) data #:actions actions #:mods (host-drop-mods e))))
          (when (and out (eq? (host-drop-data e) 'own)) (set-outgoing-done! out done))
          ((backend-window-answer-drag! (native-window-backend nw)) (native-window-handle nw) done)]
         [(host-focus? e)
          (when (and waits-for (host-focus-in? e)) (native-window-to-front! waits-for))
          (unless (host-focus-in? e) (root-dismiss-overlays! r))   ; the person turned to another window
          (signal-set! (native-window-active nw) (host-focus-in? e))
          (perform (native-window-on-activate nw) (host-focus-in? e))]
         [(host-accessibility-action? e)
          (define s (native-window-session nw))
          ;; AccessKit's click is press, toggle or select, whichever the node has
          (define a (host-accessibility-action-action e))
          (when s
            (for/or ([act (in-list (if (memq a '(press click)) '(press toggle select) (list a)))])
              (accessibility-action! s (host-accessibility-action-id e) act (host-accessibility-action-arg e))))]))]))

;; What a window that waits for a modal one does not hear: input, and the person's wish to close it. A press, a key and a
;; wish to have the window at all are answered with the modal one.
(define (input? e) (or (host-pointer? e) (host-wheel? e) (host-gesture? e) (host-key? e) (host-text? e) (host-accessibility-action? e)))
(define (asks-for-window? e)
  (or (host-close? e) (and (host-pointer? e) (eq? (host-pointer-type e) 'pointer-down))
      (and (host-key? e) (eq? (host-key-type e) 'key-down))))

(define (event-window e)
  (cond [(host-pointer? e) (host-pointer-window e)] [(host-wheel? e) (host-wheel-window e)]
        [(host-gesture? e) (host-gesture-window e)]
        [(host-key? e) (host-key-window e)] [(host-text? e) (host-text-window e)]
        [(host-resize? e) (host-resize-window e)] [(host-move? e) (host-move-window e)] [(host-frame? e) (host-frame-window e)]
        [(host-close? e) (host-close-window e)] [(host-focus? e) (host-focus-window e)]
        [(host-accessibility-action? e) (host-accessibility-action-window e)]
        [(host-file-chosen? e) (host-file-chosen-window e)]
        [(host-choice-made? e) (host-choice-made-window e)]
        [(host-popup-moved? e) (host-popup-moved-window e)] [(host-popups-dismissed? e) (host-popups-dismissed-window e)]
        [(host-drag-over? e) (host-drag-over-window e)] [(host-drag-leave? e) (host-drag-leave-window e)]
        [(host-drop? e) (host-drop-window e)] [(host-drag-ended? e) (host-drag-ended-window e)]
        [(host-menu? e) (host-menu-window e)]
        [else #f]))

;; An input method's composition and committed text go to the focused element, which draws the
;; composition inline.
(define (text-input! r e)
  (root-text-input! r (host-text-type e) (host-text-text e) #:start (host-text-start e) #:length (host-text-length e)))

;; ---- drags the system has (rally #16) ------------------------------------------------------------------

;; The drag a window handed to the system, while the system has it: there is one pointer, so one at most. done: what
;; a window of this process did with it, or 'elsewhere, when only the system can say.
(struct outgoing (window drag [done #:mutable]))
(define out #f)

(define (hand-out! nw d)
  ;; the backend makes the forms of what is dragged, which may run the program's code
  (define took? (perform #:default #f (backend-window-begin-drag! (native-window-backend nw))
                         (native-window-handle nw) (drag-dragged d) (drag-actions d) (preview-picture nw)))
  (when took? (set! out (outgoing nw d 'elsewhere)))
  took?)
(define (handed-back! action)
  (define o out)
  (set! out #f)
  (when (and o (not (native-window-closed? (outgoing-window o))))
    (define done (outgoing-done o))
    (root-drag-ended! (native-window-root (outgoing-window o)) (if (eq? done 'elsewhere) action done))))

;; The drag's preview as a picture, or #f when it has none or was not laid out yet.
(define (preview-picture nw)
  (define r (native-window-root nw))
  (define el (root-drag-preview r))
  (define-values (w h) (if el (let ([b (element-bounds el)]) (values (exact-ceiling (rect-w b)) (exact-ceiling (rect-h b)))) (values 0 0)))
  (and (positive? w) (positive? h)
       (let ([f (new-frame w h ((backend-window-scale (native-window-backend nw)) (native-window-handle nw)) '() #:transparent? #t)])
         (root-paint-element! r el f)
         ((drawing-backend-read-frame (frame-backend f)) f))))

;; What a drag the system tells of carries, and what may be done with it; #f for this process's own when it is over.
;; What comes from another application is copied, and moved only when the person holds the key for that (as the
;; systems do between applications): a target that would take either must not make the other one lose it.
(define (told data actions mods)
  (define move-key (if (eq? (current-key-os) 'macosx) 'meta 'shift))
  (cond [(eq? data 'own) (values (and out (drag-dragged (outgoing-drag out))) actions)]
        [(and (memq 'copy actions) (memq 'move actions)) (values data (if (memq move-key mods) '(move) '(copy)))]
        [else (values data actions)]))

;; ---- work for the host's thread: queued thunks, timers, file dialogs ---------------------------

;; per backend: boxes of the thunks to run at the next turn, newest first, and of the timers
;; (due-ms . thunk), with a semaphore that wakes the loop when either is added from another thread.
;; Each box is swapped whole. A lock would be left held by a thread that is killed inside it, as a
;; view's threads are when it leaves its window (rally #140), and the loop would wait for it for ever.
;; ready: the thunks a turn took and had no time for, oldest first. Only the host's thread has to do with it.
;; watchdog: told when that thread works and when it waits. settings: while the loop turns, the parameters that it was
;; entered with; a loop inside a callback turns in them too. own?: whether the loop has a thread of its own.
;; A thunk is kept as a job, which also has the settings of who gave it, or #f for the loop's own work. A call is a job
;; whose giver waits for it, as if it ran there: no event, so not wrapped, and it catches what is raised itself.
(struct job (settings thunk))
(struct call job ())
(struct work (queue timers wake [ready #:mutable] watchdog [settings #:mutable] [own? #:mutable]))
(define works (box (hasheq)))
(define (work-of b)
  (or (hash-ref (unbox works) b #f)
      (begin (swap! works (lambda (h) (if (hash-ref h b #f) h (hash-set h b (work (box '()) (box '()) (make-semaphore 0) '() (make-watchdog) #f #f)))))
             (work-of b))))
;; Puts (f v) in place of v, and gives v.
(define (swap! bx f)
  (define old (unbox bx))
  (if (box-cas! bx old (f old)) old (swap! bx f)))

(define (native-host-queue! b thunk) (queue! b (job (settings-now) thunk)))
(define (queue! b j)
  (define w (work-of b))
  (swap! (work-queue w) (lambda (q) (cons j q)))
  (semaphore-post (work-wake w)))

(define (native-host-after! b ms thunk)
  (define w (work-of b))
  (define t (mcons (+ (current-inexact-milliseconds) ms) (job (settings-now) thunk)))
  (swap! (work-timers w) (lambda (ts) (cons t ts)))
  (semaphore-post (work-wake w))
  (lambda () (swap! (work-timers w) (lambda (ts) (remq t ts))) (void)))

;; What signal-post! does to have its signals set: it queues one look at what was posted, however many posts come
;; before that look.
(define (posted-signals-wake b)
  (define asked? (box #f))
  (define (look!) (set-box! asked? #f) (run-posted-signals!))   ; in this order: a post after the first asks again
  (lambda () (when (box-cas! asked? #f #t) (queue! b (job #f look!)))))

;; The oldest queued thunk, taken from the queue, or #f. It is taken before it runs, so that a loop inside it
;; (native-host-wait) goes on with the next.
(define (next-work! w)
  (when (null? (work-ready w)) (set-work-ready! w (reverse (swap! (work-queue w) (lambda (_) '())))))
  (define q (work-ready w))
  (and (pair? q) (begin (set-work-ready! w (cdr q)) (car q))))
(define (work-waits? w) (or (pair? (work-ready w)) (pair? (unbox (work-queue w)))))

;; Queued thunks run in the order they were queued, those queued meanwhile too, until their share of the turn is used
;; up. The rest wait for the next turn, which does not sleep: a window paints and hears input in between, however fast
;; other threads queue (rally #320). One thunk always runs.
(define work-share 8)                                                ; ms, half a frame at 60 a second
(define (run-work! b)
  (define w (work-of b))
  (let drain () (when (semaphore-try-wait? (work-wake w)) (drain)))
  (define until (+ (current-inexact-milliseconds) work-share))
  (let loop ()
    (define j (next-work! w))
    (when j
      (run-job w j)
      (when (< (current-inexact-milliseconds) until) (loop))))
  (define now (current-inexact-milliseconds))
  (define (due? t) (<= (mcar t) now))
  (define due (filter due? (swap! (work-timers w) (lambda (ts) (filter-not due? ts)))))
  (for ([t (in-list (sort due < #:key mcar))]) (run-job w (mcdr t))))
(define (run-job w j)
  (if (call? j)
      (in-settings (job-settings j) (job-thunk j))
      (run-event w (job-settings j) (lambda () (perform (job-thunk j))))))

(define (next-timer b)
  (for/fold ([d #f]) ([t (in-list (unbox (work-timers (work-of b))))])
    (if (or (not d) (< (mcar t) d)) (mcar t) d)))

;; The system's clipboard as b reaches it (its clipboard service; one in memory where a host has none). An answer given
;; at once runs within the event that asked; a later one on the host's thread, as a thunk that whoever asked had queued.
(define (native-clipboard b)
  (define c (or (backend-service b clipboard?) (hash-ref! memory-clipboards b memory-clipboard)))
  (define (asking ask on-answer)
    (define asking? #t)
    (define settings (settings-now))
    (ask (lambda vs (if asking? (apply on-answer vs) (queue! b (job settings (lambda () (apply on-answer vs)))))))
    (set! asking? #f))
  (clipboard (lambda (wanted on-answer) (asking (lambda (k) ((clipboard-read c) wanted k)) on-answer))
             (clipboard-write c)
             (lambda (on-forms) (asking (lambda (k) ((clipboard-forms c) k)) on-forms))))
(define memory-clipboards (make-weak-hasheq))
(define (native-set-clipboard-text! b s) ((clipboard-write (native-clipboard b)) (clip (as-text s))) (void))
(define (native-request-clipboard-text b on-text)
  ((clipboard-read (native-clipboard b)) '(text) (lambda (form s) (on-text s)))
  (void))

;; token -> on-done, for the dialogs that are open, each to run in the settings of who asked
(define choosers (make-hasheq))
(define (await-answer! token on-done)
  (define settings (settings-now))
  (hash-set! choosers token (lambda (v) (in-settings settings (lambda () (perform on-done v))))))
(define (answer! token v)
  (define k (hash-ref choosers token void))
  (hash-remove! choosers token)
  (k v))
(define (dialog-owner w)
  ;; it may have closed since the thread that asks looked
  (when (and (native-window? w) (native-window-closed? w)) (raise-arguments-error 'dialog "the window is closed" "window" w))
  (cond [(native-window? w) (values (native-window-backend w) (native-window-handle w))]
        [else (ensure-started! w) (values w #f)]))
(define (native-window-choose-file! w mode on-done #:title [title #f] #:directory [dir #f] #:name [name #f]
                                    #:filters [filters '()] #:multiple? [multiple? #f])
  (define token (gensym 'choose))
  (define-values (b handle) (dialog-owner w))
  (await-answer! token on-done)
  ((backend-choose-file! b) handle mode title (and dir (path->string (path->complete-path dir))) name filters
                            (and multiple? (eq? mode 'open)) token)
  (void))

(define (native-window-ask-choice! w message buttons on-done #:title [title #f] #:detail [detail #f]
                                   #:default [default #f])
  (unless (<= 1 (length buttons) 3)
    (raise-argument-error 'native-window-ask-choice! "a list of 1 to 3 button labels" buttons))
  (define token (gensym 'ask))
  (define-values (b handle) (dialog-owner w))
  (await-answer! token on-done)
  ((backend-ask-choice! b) handle message detail buttons (and default (< default (length buttons)) default) title token)
  (void))

;; On the interface thread a nested loop: each turn may run handlers that call native-host-wait again; each returns when
;; its own done has been called, innermost first.
(define (native-host-wait b start)
  (define answer #f)
  (define answered (make-semaphore 0))
  (define (done v) (set! answer v) (semaphore-post answered))
  (cond
    [(here? b)
     (start done)
     (let loop ()
       (unless (semaphore-try-wait? answered)
         (native-host-step! b #:timeout 0.05)
         (loop)))]
    [else
     (native-host-call b (lambda () (start done)))
     (semaphore-wait answered)])
  answer)

;; ---- the loop -------------------------------------------------------------------------------

;; Whether this thread is the interface thread, or becomes it by asking: where a program turns the loop itself, the first
;; thread to use the host is.
(define (here? b)
  (if (work-own? (work-of b))
      (eq? (interface-thread) (current-thread))
      (claim-interface-thread!)))

(define (native-host-own-loop! b) (set-work-own?! (work-of b) #t))

;; Of several that are started at once one gets to be the interface thread, and the others end. It has the parameters of
;; whoever needed it first, and no program's custodian.
(define (start-loop! b)
  (parameterize ([current-custodian host-custodian])
    (thread (lambda ()
              (when (claim-interface-thread!)
                (let loop ()
                  (reporting (lambda () (native-host-step! b)))
                  (loop))))))
  (void))
;; What thunk raises is reported as an error in a thread is, and goes no further.
(define (reporting thunk) (call-with-continuation-prompt thunk))

(define (native-host-call b thunk)
  (cond
    [(here? b) (thunk)]
    [else
     (unless (interface-thread) (start-loop! b))
     (define state (box 'waiting))      ; then 'taken, or 'given-up when the caller was broken off before that
     (define answered (make-semaphore 0))
     (define answer (lambda () (error 'call-now "the thunk was jumped out of")))
     (define (run!)
       (when (box-cas! state 'waiting 'taken)
         (dynamic-wind
          void
          (lambda ()
            (set! answer (with-handlers ([void (lambda (e) (lambda () (raise e #t)))])
                           (call-with-values thunk (lambda vs (lambda () (apply values vs)))))))
          (lambda () (semaphore-post answered)))))
     (queue! b (call (settings-now) run!))
     (dynamic-wind void
                   (lambda () (semaphore-wait answered))
                   (lambda () (box-cas! state 'waiting 'given-up)))
     (answer)]))

(define (next-deadline b)
  (for/fold ([d #f]) ([nw (in-list (open-windows b))])
    (define x (root-next-deadline (native-window-root nw)))
    (if (and x (or (not d) (< x d))) x d)))

;; One turn: wait for the backend or the earliest deadline (or timeout seconds), then run both.
(define (native-host-step! b #:timeout [timeout #f])
  (define w (work-of b))
  (unless (interface-thread) (set-work-settings! w #f))   ; the thread that turned it may have been killed at it
  (define outer (work-settings w))
  (unless (eq? (interface-thread) (current-thread))
    (when (or (work-own? w) outer)
      (raise-arguments-error 'run-host-step! (if (work-own? w) "the host's loop has a thread of its own" "another thread turns the loop")
                             "this thread" (current-thread)))
    (take-interface-thread!))
  (if outer
      (in-settings outer (lambda () (turn! b w timeout #:within? #t)))
      (dynamic-wind
       (lambda () (set-work-settings! w (settings-now)))
       (lambda () (turn! b w timeout #:within? #f))
       (lambda () (set-work-settings! w #f)))))
;; within?: whether this turn is inside another's work (native-host-wait)
(define (turn! b w timeout #:within? within?)
  (define d (let ([a (next-deadline b)] [t (next-timer b)]) (if (and a t) (min a t) (or a t))))
  (define dog (work-watchdog w))
  (watchdog-rest! dog)
  (sync/timeout (if (work-waits? w) 0 timeout)
                ((backend-event-evt b))
                (semaphore-peek-evt (work-wake w))
                (if d (alarm-evt d) never-evt))
  (dynamic-wind
   (lambda () (watchdog-work! dog))
   (lambda () (take-turn! b w))
   (lambda () (if within? (watchdog-work! dog) (watchdog-rest! dog)))))
(define (take-turn! b w)
  (for ([e (in-list ((backend-pump! b)))])
    (when (input? e) (set! last-input (current-inexact-milliseconds)))
    (define nw (window-of (event-window e)))
    (run-event w (and nw (native-window-settings nw)) (lambda () (dispatch! b e))))
  (run-work! b)
  (define now (current-inexact-milliseconds))
  (for ([nw (in-list (open-windows b))])
    (define x (root-next-deadline (native-window-root nw)))
    (when (and x (<= x now)) (run-event w (native-window-settings nw) (lambda () (root-tick! (native-window-root nw) now)))))
  (for ([nw (in-list (open-windows b))]) (update-secure-input! nw)))

;; What a start leaves behind is collected once, a second after the first window opened and after the last input: it takes some
;; 50 ms, which nobody should be waiting for (rally #450). Only a loop of the driver's own does: a program that turns the loop
;; says itself what it has time for.
(define last-input 0)
(define given-back? #f)
(define left-alone 1000)                                                ; ms
(define (give-back-when-left-alone! b)
  (define w (hash-ref (unbox works) b #f))   ; a loop of its own has one by now; none is made here, so not before the first turn
  (when (and w (work-own? w) (not given-back?))
    (set! given-back? #t)
    (define opened (current-inexact-milliseconds))
    (let look ([ms left-alone])
      (define t (mcons (+ (current-inexact-milliseconds) ms)
                       (job #f (lambda ()
                                 (define left (- (+ (max opened last-input) left-alone) (current-inexact-milliseconds)))
                                 (if (positive? left) (look left) (give-back-memory!))))))
      (swap! (work-timers w) (lambda (ts) (cons t ts))))))

;; ---- in whose settings a callback runs ------------------------------------------------------
;;
;; A callback sees the parameters of the code that gave it, not those of the thread that runs the loop: a window's are those
;; that open-window was called in; a queued thunk's, a timer's and a dialog's answer those of the call that gave them. The
;; loop's own work has the loop's.
;;
;; A parameterization says which cell each parameter is in, and what a cell holds is each thread's own. The giver may be
;; another thread than the loop's, so the settings have what its cells held as well. What a callback itself sets, without
;; parameterize, stays set for the callbacks that have the same settings.

(struct settings (parameters [cells #:mutable]))
(define (settings-now) (settings (current-parameterization) (current-preserved-thread-cell-values)))
(define (in-settings s thunk)
  (define here #f)
  (if s
      (dynamic-wind
       (lambda ()
         (set! here (current-preserved-thread-cell-values))
         (current-preserved-thread-cell-values (settings-cells s)))
       (lambda () (call-with-parameterization (settings-parameters s) thunk))
       (lambda ()
         (set-settings-cells! s (current-preserved-thread-cell-values))
         (current-preserved-thread-cell-values here)))
      (thunk)))
(define (perform-for nw #:default [default (void)] f . args)
  (in-settings (native-window-settings nw) (lambda () (apply perform #:default default f args))))

;; How each event, queued thunk, timer and animation tick runs: ((current-event-wrapper) thunk), with the parameter as it is
;; in those settings. An application sets it to run them outside whatever its own code was doing when it entered the loop: a
;; command that waits on a dialog runs the loop, and a click then is the person's, not that command's. What one raises ends a
;; loop that a program turns, and is that program's; a loop on a thread of its own reports it and goes on.
(define current-event-wrapper (make-parameter (lambda (thunk) (thunk)) #f 'current-event-wrapper))
(define (run-event w s thunk)
  (define (run) (in-settings s (lambda () ((current-event-wrapper) thunk))))
  (if (work-own? w) (reporting run) (run)))

(define (open-windows b)
  (for/list ([nw (in-hash-values windows)] #:when (eq? (native-window-backend nw) b)) nw))
(define (native-host-run! b #:until [done? (lambda () (null? (open-windows b)))])
  (if (or (here? b) (not (work-own? (work-of b))))
      (turn-until! b done?)
      (let loop ()
        (define open (open-windows b))
        (unless (or (null? open) (done?)) (apply sync open) (loop)))))
(define (turn-until! b done?)
  (dynamic-wind
   void
   (lambda () (let loop () (unless (done?) (native-host-step! b) (loop))))
   ;; also when an error or a break ends the loop: its windows may stay on the screen, with nobody to hear that a field
   ;; lost the focus
   (lambda () (for-each end-secure-input! (open-windows b)))))
