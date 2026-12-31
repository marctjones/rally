#lang racket/base
;; The loop: its turns, whose thread turns it, and work given to it from another.
(require "../../../base/interface-thread.rkt" "../../../runtime/root.rkt" (only-in "../../../runtime/accessibility-bridge.rkt" accessibility-session-owes? accessibility-session-tell!) "../backend.rkt" "../watchdog.rkt" (only-in "../../../tree/invoker.rkt" call-in-turn) (only-in "../../../tree/paste-check.rkt" call-as-no-input) "work.rkt" "window.rkt" "frames.rkt"
         "dispatch.rkt")
(provide native-window-hear! native-host-wait native-host-own-loop! native-host-call native-host-step! native-host-run!)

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
         (native-host-step! b #:also (semaphore-peek-evt answered))
         (loop)))]
    [else
     (native-host-call b (lambda () (start done)))
     (semaphore-wait answered)])
  answer)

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

(define (native-host-call b thunk)
  (cond
    [(here? b) (thunk)]
    [else
     (unless (interface-thread) (start-loop! b))
     (define state (box 'waiting))      ; then 'taken, or 'given-up when the caller was broken off before that
     (define answered (make-semaphore 0))
     (define answer (lambda () (error 'call-now "the thunk was jumped out of")))
     (define (run!)
       (when (box-change! state 'waiting 'taken)
         (dynamic-wind
          void
          (lambda ()
            (set! answer (with-handlers ([void (lambda (e) (lambda () (raise e #t)))])
                           (call-with-values thunk (lambda vs (lambda () (apply values vs)))))))
          (lambda () (semaphore-post answered)))))
     (queue! b (call (settings-now) run!))
     (dynamic-wind void
                   (lambda () (semaphore-wait answered))
                   (lambda () (box-change! state 'waiting 'given-up)))
     (answer)]))

(define (next-deadline b)
  (for/fold ([d #f]) ([nw (in-list (open-windows b))] #:unless (native-window-by-hand? nw))
    (define x (root-next-deadline (native-window-root nw)))
    (if (and x (or (not d) (< x d))) x d)))

;; Whether a test turns b itself for the one window it has (host/headless.rkt). Such a host makes no thread the interface thread,
;; so a test may set a signal from any thread, and none watches its turns.
(define (by-hand? b) (ormap native-window-by-hand? (open-windows b)))
;; One turn: wait for the backend, the earliest deadline or also, an event (or timeout seconds), then run what there is.
(define (native-host-step! b #:timeout [timeout #f] #:also [also never-evt])
  (define w (work-of b))
  (unless (interface-thread) (set-work-settings! w #f))   ; the thread that turned it may have been killed at it
  (define outer (work-settings w))
  (unless (or (by-hand? b) (eq? (interface-thread) (current-thread)))
    (when (or (work-own? w) outer)
      (raise-arguments-error 'run-host-step! (if (work-own? w) "the host's loop has a thread of its own" "another thread turns the loop")
                             "this thread" (current-thread)))
    (take-interface-thread!))
  (if outer
      (in-settings outer (lambda () (turn! b w timeout also #:within? #t)))
      (dynamic-wind
       (lambda () (set-work-settings! w (settings-now)))
       (lambda () (turn! b w timeout also #:within? #f))
       (lambda () (set-work-settings! w #f)))))
;; within?: whether this turn is inside another's work (native-host-wait)
(define (turn! b w timeout also #:within? within?)
  (define d (let ([a (next-deadline b)] [t (next-timer b)]) (if (and a t) (min a t) (or a t))))
  (define dog (and (not (by-hand? b)) (watchdog-of w)))
  (define (work!) (when dog (watchdog-work! dog)))
  (define (rest!) (when dog (watchdog-rest! dog)))
  (rest!)
  (sync/timeout (if (or (work-waits? w) (ormap owes-tree? (open-windows b))) 0 timeout)
                ((backend-event-evt b))
                (semaphore-peek-evt (work-wake w))
                also
                (if d (alarm-evt d) never-evt))
  (dynamic-wind
   work!
   ;; on a loop of its own only Rally ends what runs, and then only the program's part of it (tree/invoker.rkt)
   (lambda () (call-in-turn (work-own? w) (lambda () (call-as-no-input (lambda () (take-turn! b w))))))
   (if within? work! rest!)))
;; What assistive technology is told of a frame waits until the frame is on the screen: with a long text it takes 5 ms (rally #735). On GTK that is after the pump, in which
;; GTK draws what it was given. Events come after it, and so does all else that changes a window; but a window that asked for another frame meanwhile has changed
;; already, and is told of in that one, so that nothing is read which is not laid out.
(define (owes-tree? nw)
  (define s (native-window-session nw))
  (and s (accessibility-session-owes? s) (not (native-window-pending? nw))))
(define (tell-tree! w nw)
  (run-event w (native-window-settings nw) (lambda () (accessibility-session-tell! (native-window-session nw)))))
;; -> what the event did: for a key, whether something took it
(define (hear! b e)
  (define nw (window-of b (event-window e)))
  (run-event (work-of b) (and nw (native-window-settings nw)) (lambda () (dispatch! b e))))
(define (native-window-hear! nw e) (hear! (native-window-backend nw) e))
(define (take-turn! b w)
  (define events ((backend-pump! b)))
  (for ([nw (in-list (open-windows b))] #:when (owes-tree? nw)) (tell-tree! w nw))
  (for ([e (in-list events)])
    (when (input? e) (note-last-input! w (host-text? e)))
    (hear! b e))
  (run-work! b)
  (define now (current-inexact-milliseconds))
  (for ([nw (in-list (open-windows b))] #:unless (native-window-by-hand? nw))
    (define x (root-next-deadline (native-window-root nw)))
    (when (and x (<= x now)) (run-event w (native-window-settings nw) (lambda () (root-tick! (native-window-root nw) now)))))
  (for ([nw (in-list (open-windows b))]) (update-secure-input! nw)))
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
