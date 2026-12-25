#lang racket/base
;; Pacing frames to a display (layer 3; docs/DESIGN.md §9, rally #101): when a window that asked for a
;; frame gets it. The OS part is one procedure that asks for a single tick, at the display's next refresh.
;;
;;   (make-frame-clock ask-tick! answer! #:at-latest ms)   ask-tick!: (-> any), answered later by one
;;       clock-tick!; answer!: (window -> any), gives window its frame (queues its host-frame event). A
;;       display that is asleep, or whose window is hidden, does not tick: a window that has waited ms
;;       (default 100) gets its frame all the same
;;   (clock-request! c w)   w wants a frame: at once when it has had none since the last tick, so a key
;;       pressed in a still window waits for nothing, else at the next tick. Asking twice is asking once
;;   (clock-tick! c)        the display refreshed. With nobody waiting the clock stops, so an idle
;;       program does not wake
;;   (call-with-frames-at-once c w thunk)   while thunk runs, w's frames wait for no tick: the OS's
;;       own loop has the thread, and the tick could not arrive (a window being resized)
;;   (clock-forget! c w)    w is closed; the clock goes on for the others
;;   (clock-close! c)       the clock is done with: nobody gets a frame from it any more, and a request or
;;       a tick that comes late does nothing. A backend with a clock for each window closes it with the window
;;
;; Called on the host's OS thread only, by its Racket threads and by callbacks. Each operation is atomic, so
;; ask-tick! and answer! must not block.
(require racket/contract/base ffi/unsafe/atomic "../../base/interface-thread.rkt")
(provide (contract-out
          [frame-clock? (-> any/c boolean?)]
          [make-frame-clock (->* ((-> any) (-> any/c any)) (#:at-latest (>=/c 0)) frame-clock?)]
          [clock-request! (-> frame-clock? any/c void?)]
          [clock-tick! (-> frame-clock? void?)]
          [call-with-frames-at-once (-> frame-clock? any/c (-> any) any)]
          [clock-forget! (-> frame-clock? any/c void?)]
          [clock-close! (-> frame-clock? void?)]))

;; waiting: windows, newest first; had: those given a frame since the last tick; at-once: a window or #f;
;; ticks: how many came; someone: posted when a first window begins to wait; watch: the thread below
(struct frame-clock (ask-tick! answer! [ticking? #:mutable] [waiting #:mutable] [had #:mutable] [at-once #:mutable]
                     [ticks #:mutable] someone [watch #:mutable] [closed? #:mutable])
  #:authentic)

(define (make-frame-clock ask-tick! answer! #:at-latest [ms 100])
  (define c (frame-clock ask-tick! answer! #f '() '() #f 0 (make-semaphore 0) #f #f))
  (set-frame-clock-watch! c (parameterize ([current-custodian host-custodian]) (thread (lambda () (watch c (/ ms 1000.0))))))
  c)

;; Ticks for a display that does not. Blocked, so costing nothing, while no window waits. It ends by itself
;; when the clock is closed: the thread that closes it may have no right to kill it.
(define (watch c seconds)
  (define before (frame-clock-ticks c))
  (cond
    [(null? (frame-clock-waiting c)) (semaphore-wait (frame-clock-someone c))]
    [else (sleep seconds)
          (when (and (= before (frame-clock-ticks c)) (pair? (frame-clock-waiting c))) (clock-tick! c))])
  (unless (frame-clock-closed? c) (watch c seconds)))

(define-syntax-rule (atomically body ...)
  (dynamic-wind start-atomic (lambda () body ... (void)) end-atomic))

(define (give! c w)
  (set-frame-clock-waiting! c (remq w (frame-clock-waiting c)))
  (unless (memq w (frame-clock-had c)) (set-frame-clock-had! c (cons w (frame-clock-had c))))
  (unless (frame-clock-ticking? c)
    (set-frame-clock-ticking?! c #t)
    ((frame-clock-ask-tick! c)))
  ((frame-clock-answer! c) w))

(define (clock-request! c w)
  (atomically
   (cond
     [(frame-clock-closed? c) (void)]
     [(or (eq? w (frame-clock-at-once c)) (not (memq w (frame-clock-had c)))) (give! c w)]
     [(not (memq w (frame-clock-waiting c)))
      (when (null? (frame-clock-waiting c)) (semaphore-post (frame-clock-someone c)))
      (set-frame-clock-waiting! c (cons w (frame-clock-waiting c)))])))

(define (clock-tick! c)
  (atomically
   (define ws (reverse (frame-clock-waiting c)))
   (set-frame-clock-ticks! c (add1 (frame-clock-ticks c)))
   (set-frame-clock-ticking?! c #f)
   (set-frame-clock-had! c '())
   (for ([w (in-list ws)]) (give! c w))))

(define (call-with-frames-at-once c w thunk)
  (define before (frame-clock-at-once c))
  (dynamic-wind
   (lambda ()
     (atomically
      (set-frame-clock-at-once! c w)
      (when (memq w (frame-clock-waiting c)) (give! c w))))
   thunk
   (lambda () (set-frame-clock-at-once! c before))))

(define (clock-forget! c w)
  (atomically
   (set-frame-clock-waiting! c (remq w (frame-clock-waiting c)))
   (set-frame-clock-had! c (remq w (frame-clock-had c)))))

(define (clock-close! c)
  (atomically
   (set-frame-clock-closed?! c #t)
   (set-frame-clock-waiting! c '()))
  (semaphore-post (frame-clock-someone c)))

(module+ test
  (require rackunit)
  (define (fresh)
    (define asked 0) (define frames '())
    (define c (make-frame-clock (lambda () (set! asked (add1 asked))) (lambda (w) (set! frames (cons w frames)))))
    (values c (lambda () asked) (lambda () (begin0 (reverse frames) (set! frames '())))))

  (test-case "the first frame comes at once, the next at the tick, however often it is asked for"
    (define-values (c asked frames) (fresh))
    (clock-request! c 'a)
    (check-equal? (list (frames) (asked)) '((a) 1))
    (clock-request! c 'a) (clock-request! c 'a)
    (check-equal? (list (frames) (asked)) '(() 1))
    (clock-tick! c)
    (check-equal? (list (frames) (asked)) '((a) 2) "one frame, and the clock goes on"))
  (test-case "a tick nobody waits for stops the clock; the next request starts it"
    (define-values (c asked frames) (fresh))
    (clock-request! c 'a) (clock-tick! c)
    (check-equal? (asked) 1)
    (frames)
    (clock-request! c 'a)
    (check-equal? (list (frames) (asked)) '((a) 2)))
  (test-case "each window has a frame of its own at each refresh, over one clock"
    (define-values (c asked frames) (fresh))
    (clock-request! c 'a) (clock-request! c 'b)
    (check-equal? (list (frames) (asked)) '((a b) 1))
    (clock-request! c 'b) (clock-request! c 'a) (clock-tick! c)
    (check-equal? (list (frames) (asked)) '((b a) 2)))
  (test-case "while the OS has the thread, a window's frames wait for no tick, the one it waits for included"
    (define-values (c asked frames) (fresh))
    (clock-request! c 'a) (clock-request! c 'a) (frames)
    (call-with-frames-at-once c 'a (lambda ()
                                     (check-equal? (frames) '(a))
                                     (clock-request! c 'a) (clock-request! c 'a)
                                     (check-equal? (frames) '(a a))))
    (clock-request! c 'a)
    (check-equal? (list (frames) (asked)) '(() 1)))
  (test-case "a closed window gets none"
    (define-values (c asked frames) (fresh))
    (clock-request! c 'a) (clock-request! c 'a) (frames)
    (clock-forget! c 'a) (clock-tick! c)
    (check-equal? (list (frames) (asked)) '(() 1)))
  (test-case "a display that does not tick holds a frame back only so long, again and again"
    (define frames 0)
    (define c (make-frame-clock void (lambda (w) (set! frames (add1 frames))) #:at-latest 30))
    (define (wait-for n) (for ([_ 3000] #:break (= frames n)) (sleep 0.01)))
    (clock-request! c 'a)
    (for ([n (in-range 2 5)])
      (define t0 (current-inexact-monotonic-milliseconds))
      ;; what it had at the request, before the clock's thread can run, however long this one is held up
      (define then #f)
      (atomically (clock-request! c 'a) (set! then frames))
      (check-equal? then (sub1 n))
      (wait-for n)
      (check-equal? frames n)
      (check-true (>= (- (current-inexact-monotonic-milliseconds) t0) 25)))
    (sleep 0.1)
    (check-equal? frames 4 "and gives none that was not asked for")
    (clock-close! c))
  (test-case "a display that does tick is not hurried"
    (define frames 0)
    (define c (make-frame-clock void (lambda (w) (set! frames (add1 frames))) #:at-latest 50))
    (clock-request! c 'a)
    (for ([_ 20]) (clock-request! c 'a) (sleep 0.01) (clock-tick! c))
    (check-equal? frames 21)
    (clock-close! c))
  (test-case "a closed clock answers nobody, not a window that waited, nor a late request or tick"
    (define-values (c asked frames) (fresh))
    (clock-request! c 'a) (clock-request! c 'a) (frames)
    (clock-close! c) (clock-close! c)
    (clock-tick! c) (clock-request! c 'a) (clock-request! c 'b)
    (sleep 0.15)
    (check-equal? (list (frames) (asked)) '(() 1))
    (check-not-false (sync/timeout 30 (frame-clock-watch c)) "its thread is over")))
