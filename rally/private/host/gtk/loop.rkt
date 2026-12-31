#lang racket/base
;; GLib's main loop as Racket's events, and the signal handlers, which only translate and queue host events (rally #602; layer 3, Linux only).
(require ffi/unsafe ffi/unsafe/atomic ffi/unsafe/schedule "ffi.rkt" "../native/callback.rkt" "../native/event-queue.rkt")
(provide queue post! current-keep cb retire! connect! the-glib-evt pump-glib! resize-type close-type void-type tick-type
         closed-type layout-type click-type key-type key-up-type commit-type drag-over-type drag-leave-type drop-type cancel-type
         notify-type async-type)

;; ---- the queue the signal handlers fill -------------------------------------------------------
(define queue (make-event-queue))
(define (post! e) (event-post! queue e))

;; Callbacks must outlive the C objects that hold them: a window's live in its own box, retired when the
;; window is destroyed and dropped once GLib has run what was already due; the process's in `kept`.
(define kept '())
(define current-keep (make-parameter #f))
(define (keep! v)
  (define b (current-keep))
  (if b (set-box! b (cons v (unbox b))) (set! kept (cons v kept)))
  v)
(define (cb proc type) (keep! (foreign-callback proc type)))
(define retired '())   ; the boxes of windows closed since the last pump, and procedures that let go of what else they had
(define (retire! it) (set! retired (cons it retired)))
(define (connect! obj signal type proc) (g_signal_connect_data obj signal (cb proc type) #f #f 0))

;; ---- GLib's loop as a Racket evt ----------------------------------------------------------------
(define poll-n 8)
(define poll-fds (malloc _GPollFD poll-n 'raw))
(define timeout-ms (malloc _int 'raw))
(define POLLIN 1) (define POLLOUT 4) (define POLLERR 8) (define POLLHUP 16)

(define (install-wakeups! ctx)
  (define n (g_main_context_query (g_main_context_default) #x7FFFFFFF timeout-ms poll-fds poll-n))
  (cond
    [(> n poll-n) (free poll-fds) (set! poll-n n) (set! poll-fds (malloc _GPollFD n 'raw)) (install-wakeups! ctx)]
    [else
     (define to (ptr-ref timeout-ms _int))
     (when (>= to 0) (unsafe-poll-ctx-milliseconds-wakeup ctx (+ (current-inexact-monotonic-milliseconds) to)))
     (for ([i (in-range n)])
       (define p (ptr-ref poll-fds _GPollFD i))
       (define ev (GPollFD-events p))
       (when (positive? (bitwise-and ev POLLIN)) (unsafe-poll-ctx-fd-wakeup ctx (GPollFD-fd p) 'read))
       (when (positive? (bitwise-and ev POLLOUT)) (unsafe-poll-ctx-fd-wakeup ctx (GPollFD-fd p) 'write))
       (when (positive? (bitwise-and ev (bitwise-ior POLLERR POLLHUP))) (unsafe-poll-ctx-fd-wakeup ctx (GPollFD-fd p) 'error)))]))

(struct glib-evt ()
  #:property prop:evt
  (unsafe-poller (lambda (self ctx)
                   (cond [(g_main_context_pending (g_main_context_default)) (values (list self) #f)]
                         [ctx (install-wakeups! ctx) (values #f self)]
                         [else (values #f self)]))))
(define the-glib-evt (glib-evt))

(define (run-ready!)
  (start-atomic)
  (let loop ([n 0])
    (when (and (< n 1000) (g_main_context_iteration (g_main_context_default) #f)) (loop (add1 n))))
  (end-atomic))
;; Runs what is due, and lets go of what windows closed before it had.
(define (pump-glib!)
  (define closed retired)
  (run-ready!)
  (set! retired (remq* closed retired))
  (for ([it (in-list closed)] #:when (procedure? it)) (it)))

;; Signal types, each with what a handler answers when it raises: not handled, or stop.
(define resize-type (callback-type (_fun _pointer _int _int _pointer -> _void) (void)))
(define close-type (callback-type (_fun _pointer _pointer -> _gboolean) #t))   ; #t: GTK leaves the window open
(define void-type (callback-type (_fun _pointer _pointer -> _void) (void)))
(define tick-type (callback-type (c-type "GtkTickCallback" (_fun _pointer _pointer _pointer -> _gboolean)) #f))
(define closed-type (callback-type (_fun _pointer _pointer -> _void) (void)))
(define layout-type (callback-type (_fun _pointer _int _int _pointer -> _void) (void)))
(define click-type (callback-type (_fun _pointer _int _double _double _pointer -> _void) (void)))
(define key-type (callback-type (_fun _pointer _uint _uint _uint _pointer -> _gboolean) #f))
(define key-up-type (callback-type (_fun _pointer _uint _uint _uint _pointer -> _void) (void)))
(define commit-type (callback-type (_fun _pointer _string/utf-8 _pointer -> _void) (void)))
(define drag-over-type (callback-type (_fun _pointer _pointer _double _double _pointer -> _uint) 0))
(define drag-leave-type (callback-type (_fun _pointer _pointer _pointer -> _void) (void)))
(define drop-type (callback-type (_fun _pointer _pointer _double _double _pointer -> _gboolean) #f))
(define cancel-type (callback-type (_fun _pointer _int _pointer -> _void) (void)))
(define notify-type (callback-type (_fun _pointer _pointer _pointer -> _void) (void)))

;; the type of every GAsyncReadyCallback here; its user data is a number
(define async-type (callback-type (c-type "GAsyncReadyCallback" (_fun _pointer _pointer _intptr -> _void)) (void)))
