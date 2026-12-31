#lang racket/base
;; The driver's windows: the struct, which of them are open, a backend's start, and what a window says of itself.
(require racket/contract/base racket/math "../../../tree/action.rkt" "../../../tree/signal.rkt" (submod "../../../tree/signal.rkt" host) (only-in "../../../base/interface-thread.rkt" on-interface-thread?) "../../../base/geom.rkt"
         (only-in "../../../tree/clipboard.rkt" set-system-clipboard! clipboard clipboard? clipboard-read clipboard-write clipboard-forms current-clipboard clip as-text)
         "../../../drawing/current-backend.rkt" "../../../drawing/drawing-backend.rkt" "../backend.rkt" "../placement.rkt" "work.rkt")
(provide (struct-out native-window) (struct-out shown) extent/c points add-window! remove-window! look-signal native-system-look ensure-started!
  native-screens native-host-services native-host-callback screen-of native-window-placement native-window-size native-window-active? note-place!
  native-window-to-front! owned-by blocker request! window-of native-clipboard native-set-clipboard-text! native-request-clipboard-text perform-for
  open-windows)

(struct native-window (backend handle root [frame #:mutable] [pending? #:mutable]
                       [closed? #:mutable] [times #:mutable] [session #:mutable] can-close? on-close on-activate
                       owner modal?            ; the native-window it belongs to, or #f; whether that one waits for it
                       [cursor #:mutable]      ; the pointer's shape the backend was last given
                       [popups #:mutable]      ; element -> shown, the overlays that have a popup of the backend's
                       [title #:mutable] [edited? #:mutable]
                       [following #:mutable]    ; what stops following its signals: thunks
                       least                    ; the smallest content it was opened with, a pair
                       [wanted #:mutable]      ; the size to get once it is neither maximized nor full screen, a pair, or #f
                       settings                ; the parameters it was opened with, which its callbacks run in; #f: in those of now
                       gone                    ; a semaphore, posted when it has closed
                       by-hand?                ; whether a test tells its root the time, and not the loop
                       [frames #:mutable] [damage #:mutable]   ; how many frames it has had, and what the last one drew
                       place extent active     ; signals: its placement, its content's size (a pair), whether it has the keyboard
                       [kept #:auto #:mutable]      ; what its custodian knows it by
                       [toned #:auto #:mutable]     ; the theme that the title bar was last made light or dark for, or #f
                       [typed #:auto #:mutable]     ; the text input the input method was last on for, or #f
                       [secure #:auto #:mutable]    ; (cons focused secure?) as the backend was last told, or #f: not secure
                       [unseen? #:auto #:mutable])  ; whether the host said that nobody can see it: it is not painted then, and has no frame
  #:auto-value #f
  ;; what a program holds as its window (windows/window.rkt's window?): opaque, and it prints as one
  ;; as an event it is ready once it has closed, for any number of threads, and gives itself
  #:property prop:evt (lambda (nw) (wrap-evt (semaphore-peek-evt (native-window-gone nw)) (lambda (_) nw)))
  #:property prop:custom-write
  (lambda (nw out mode) (fprintf out "#<window: ~s~a>" (native-window-title nw) (if (native-window-closed? nw) " closed" ""))))
;; A popup of the backend's: its handle, what it was last placed by, its size and the frame it is drawn on.
(struct shown (handle [asked #:mutable] [frame #:mutable]))

(define extent/c (and/c rational? positive?))

;; A backend's size in points (AppKit gives flonums) as the root's: a whole number, at least 1, so
;; every element's bounds and the frames made from them are exact. Rounded up, so the frame covers
;; the whole view.
(define (points v) (max 1 (exact-ceiling v)))

(define (add-window! nw)
  (define w (work-of (native-window-backend nw)))
  (set-work-windows! w (hash-set (work-windows w) (native-window-handle nw) nw)))
(define (remove-window! nw)
  (define w (work-of (native-window-backend nw)))
  (set-work-windows! w (hash-remove (work-windows w) (native-window-handle nw))))

;; Asking starts no window system; what is known without one is the answer until the first window starts it.
(define (look-signal b)
  (define w (work-of b))
  (unless (work-look w) (set-work-look! w (signal ((backend-appearance b)) #:name 'system-look)))
  (work-look w))
;; What a window's or the desktop's signal holds, for a function that any thread may call: on the interface thread a computed signal that asks
;; follows it; another thread gets the value and reads no graph (rally #780).
(define (told s) (if (on-interface-thread?) (signal-ref s) (writable-signal-value s)))
(define (native-system-look b) (told (look-signal b)))

(define (ensure-started! b)
  (define w (work-of b))
  (unless (work-started w)
    (void (current-drawing-backend))     ; raises, with the reason, where nothing can be drawn
    ((backend-start! b))
    (set-work-started! w #t)
    (signal-set! (look-signal b) ((backend-appearance b)))
    ;; a signal written from another thread (signal-post!) is set by this loop, which one posted before now has to wake too (rally #473)
    (set-signal-wake! wake-for-posted!)
    (wake-for-posted!)
    ;; what elements copy and paste is the system's clipboard; without one it stays the program's own
    (when (backend-service b clipboard?) (set-system-clipboard! (native-clipboard b)))))

;; The displays: the OS is asked once its window system has started (GTK knows none before).
(define (native-screens b) (ensure-started! b) ((backend-screens b)))

;; The services b has (tree/service.rkt): with start?, once its window system has started; otherwise only if it has
;; already, so that asking for one in a program with no window starts nothing.
(define (native-host-services b start?)
  (when start? (ensure-started! b))
  (define w (work-made b))
  (if (and w (work-started w)) (backend-services b) '()))
;; proc as a service calls it back: an event, in the settings of who gave it.
(define (native-host-callback proc)
  (define s (settings-now))
  (lambda args (in-settings s (lambda () (apply perform proc args)))))

(define (screen-of p displays)
  (placement-screen-index p (for/list ([s (in-list displays)])
                              (rect (host-screen-x s) (host-screen-y s) (host-screen-w s) (host-screen-h s)))))

;; Its place and size are the system's: each is asked for when it is read, so it is right at once after a change that the
;; program made. The signal beside it is what a computed that reads it depends on, set when the system tells of a change.
(define (native-window-placement nw)
  (when (native-window-closed? nw) (raise-arguments-error 'window-placement "the window is closed" "window" nw))
  (void (told (native-window-place nw)))
  (place-now nw))
(define (native-window-size nw)
  (void (told (native-window-extent nw)))
  (define size (extent-now nw))
  (values (car size) (cdr size)))
(define (native-window-active? nw) (told (native-window-active nw)))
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
  (for/list ([w (in-list (open-windows (native-window-backend nw)))] #:when (eq? (native-window-owner w) nw)) w))
(define (blocker nw)
  (define m (findf native-window-modal? (owned-by nw)))
  (and m (or (blocker m) m)))

(define (request! nw)
  (when (and nw (not (native-window-pending? nw)) (not (native-window-closed? nw)))
    (set-native-window-pending?! nw #t)
    ((backend-window-request-frame! (native-window-backend nw)) (native-window-handle nw))))

(define (window-of b handle) (hash-ref (work-windows (work-of b)) handle #f))

;; The system's clipboard as b reaches it (its clipboard service; the program's own where a host has none). An answer given
;; at once runs within the event that asked; a later one on the host's thread, as a thunk that whoever asked had queued.
(define (native-clipboard b)
  (define c (or (backend-service b clipboard?) (current-clipboard)))
  (define (asking ask on-answer)
    (define asking? #t)
    (define settings (settings-now))
    (ask (lambda vs (if asking? (apply on-answer vs) (queue! b (job settings (lambda () (apply on-answer vs)))))))
    (set! asking? #f))
  (clipboard (lambda (wanted on-answer) (asking (lambda (k) ((clipboard-read c) wanted k)) on-answer))
             (clipboard-write c)
             (lambda (on-forms) (asking (lambda (k) ((clipboard-forms c) k)) on-forms))))
(define (native-set-clipboard-text! b s) ((clipboard-write (native-clipboard b)) (clip (as-text s))) (void))
(define (native-request-clipboard-text b on-text)
  ((clipboard-read (native-clipboard b)) '(text) (lambda (form s) (on-text s)))
  (void))
(define (perform-for nw #:default [default (void)] f . args)
  (in-settings (native-window-settings nw) (lambda () (apply perform #:default default f args))))

(define (open-windows b)
  (define w (work-made b))
  (if w (hash-values (work-windows w)) '()))
