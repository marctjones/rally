#lang racket/base
;; What waits for the interface thread: queued thunks and timers, per backend, and the settings that each callback runs in.
(require racket/list (only-in "../../../base/put-off.rkt" put-off-until! full-collection-is much-came?) (only-in "../../../base/memory.rkt" give-back-memory! worth-giving-back? allocated full-collection-takes) (only-in "../../../base/c-memory.rkt" give-back-c-memory!) "../../../tree/action.rkt" "../../../tree/signal.rkt" "../watchdog.rkt")
(provide (struct-out job) (struct-out call) (struct-out work) all-works work-made work-of watchdog-of native-host-queue! queue! native-host-after! wake-for-posted! box-change! work-waits?
  run-work! next-timer reporting note-last-input! give-back-when-left-alone! (struct-out settings) settings-now in-settings current-event-wrapper
  run-event)

;; What the driver keeps for a backend, for as long as somebody has the backend: a test makes one for each of its hosts.
;; queue, timers, wake: boxes of the thunks to run at the next turn, newest first, and of the timers
;; (due-ms . thunk), with a semaphore that wakes the loop when either is added from another thread.
;; Each box is swapped whole. A lock would be left held by a thread that is killed inside it, as a
;; view's threads are when it leaves its window (rally #140), and the loop would wait for it for ever.
;; ready: the thunks a turn took and had no time for, oldest first. Only the host's thread has to do with it.
;; watchdog: told when that thread works and when it waits. settings: while the loop turns, the parameters that it was
;; entered with; a loop inside a callback turns in them too. own?: whether the loop has a thread of its own.
;; A thunk is kept as a job, which also has the settings of who gave it, or #f for the loop's own work. A call is a job
;; whose giver waits for it, as if it ran there: no event, so not wrapped, and it catches what is raised itself.
(struct job (settings thunk))
;; A timer is one that waited for its time.
(struct call job ())
(struct timer job ())
;; started: whether the backend is. Its loop then sets the signals that were posted.
;; windows: handle -> native-window, those that are open; replaced whole, by the interface thread, and any may read it.
;; watchdog: made at the first turn that has one (watchdog-of), with the clock there is then.
;; look: a signal of what the desktop says of looks, so what is computed from it follows its changes, or #f until it is asked for
(struct work (backend queue timers wake [ready #:mutable] [watchdog #:mutable] [settings #:mutable] [own? #:mutable]
                      [started #:mutable] [windows #:mutable] [look #:mutable]))
(define works (box '()))   ; ephemerons: backend -> work
(define (all-works) (filter values (map ephemeron-value (unbox works))))
(define (work-made b) (findf (lambda (w) (eq? (work-backend w) b)) (all-works)))   ; or #f
(define (watchdog-of w)
  (unless (work-watchdog w) (set-work-watchdog! w (make-watchdog)))
  (work-watchdog w))
(define (work-of b)
  (or (work-made b)
      (let ([new (make-ephemeron b (work b (box '()) (box '()) (make-semaphore 0) '() #f #f #f #f (hasheq) #f))])
        (swap! works (lambda (es) (if (work-made b) es (cons new (filter ephemeron-value es)))))
        (work-of b))))
;; Puts (f v) in place of v, and gives v.
(define (swap! bx f)
  (define old (unbox bx))
  (if (box-cas! bx old (f old)) old (swap! bx f)))
;; Puts `to` in place of `from`, and says whether it did: #f only when something else was there. On ARM box-cas! alone may
;; fail with nobody else at the box (rally #511).
(define (box-change! bx from to)
  (or (box-cas! bx from to)
      (and (eq? (unbox bx) from) (box-change! bx from to))))

(define (native-host-queue! b thunk) (queue! b (job (settings-now) thunk)))
(define (queue! b j)
  (define w (work-of b))
  (swap! (work-queue w) (lambda (q) (cons j q)))
  (semaphore-post (work-wake w)))

(define (native-host-after! b ms thunk)
  (define w (work-of b))
  (define t (mcons (+ (current-inexact-milliseconds) ms) (timer (settings-now) thunk)))
  (swap! (work-timers w) (lambda (ts) (cons t ts)))
  (semaphore-post (work-wake w))
  (lambda () (swap! (work-timers w) (lambda (ts) (remq t ts))) (void)))

;; What signal-post! does to have its signals set: it only wakes the loops. Each looks for itself whether something was posted
;; (run-work!), so nothing has to keep in step whether a look was asked for, which could go wrong between two processors (rally #511).
;; Of several hosts, as tests have them, each is woken, since any may be the one whose loop is waited for.
(define (wake-for-posted!)
  (for ([w (in-list (all-works))] #:when (work-started w)) (semaphore-post (work-wake w))))
(define (set-posted! w)
  (when (and (work-started w) (sync/timeout 0 signals-posted-evt)) (run-job w (job #f run-posted-signals!))))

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
;; Before each, what was posted is set. Whether a thunk waits is read before that, so it finds set what was posted before it was queued.
(define work-share 8)                                                ; ms, half a frame at 60 a second
(define (run-work! b)
  (define w (work-of b))
  (let drain () (when (semaphore-try-wait? (work-wake w)) (drain)))
  (define until (+ (current-inexact-milliseconds) work-share))
  (let loop ()
    (define more? (work-waits? w))
    (set-posted! w)
    (define j (and more? (next-work! w)))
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
      (run-event w (job-settings j) (lambda () (perform #:kind (if (timer? j) 'timer 'callback) (job-thunk j))))))

(define (next-timer b)
  (for/fold ([d #f]) ([t (in-list (unbox (work-timers (work-of b))))])
    (if (or (not d) (< (mcar t) d)) (mcar t) d)))
;; What thunk raises is reported as an error in a thread is, and goes no further.
(define (reporting thunk) (call-with-continuation-prompt thunk))

;; What a start leaves behind is collected a second after the first window opened and after the last input: it takes some 50 ms, which
;; nobody should be waiting for (rally #450). What a large file leaves is collected later on, when enough has been allocated to be worth
;; it (rally #676), or when Racket is about to collect everything of its own accord, which would be while somebody types: that is put off
;; after each input, and taken in the next pause (rally #712). With a large document it takes half a second, and whoever goes on typing just then waits for it. So the
;; program has to have been left alone for longer, the longer it is going to take: a second for 50 ms, 2 for 100, 8 for 200, and 30 at most. Who has been away for
;; long seldom comes back in the very next moment, and until then the memory that typing leaves stays within bounds without it (put-off.rkt). Twenty times as long as it takes was tried,
;; 7 s for 350 ms, and met as many letters as a pause of 2 s, since people pause for some seconds all the time (rally #733). Only a loop of the driver's own does any of this: a program that turns the loop says itself what it has time for.
;; A program that has just started, or opened something large, is different: whoever waited for that looks at it first, and what the opening left is as much again as the document. So then a second
;; is enough, once the program rests, unless somebody has typed since.
;;
;; What the start leaves is collected twice, the second time in the next pause. Racket takes memory from the system in blocks and gives back only blocks that are
;; wholly empty. The first time leaves 15 to 20 MB more in blocks that are nearly empty than the second does (rally #702). They are two pauses, and not one of
;; twice the length, so that somebody who comes back in between waits for one at most.
;;
;; A look is a timer, and there is at most one. The first is made with the first window, the others by an input; while nobody is at the
;; program and it rests, there is none. One that finds the program at work, as when it reads a file or an animation runs, looks again later.
(define last-input 0)
(define typed-ever? #f)
(define (note-last-input! w [typed? #f])
  (when typed? (set! typed-ever? #t))
  (set! last-input (current-inexact-milliseconds))
  (when (work-own? w) (put-off-until! (+ last-input (* 1.5 (pause typed?))) typed?))   ; past the look that takes it
  (when (and (zero? of-the-start) (not looking?)) (look-later! w left-alone)))
(define looking? #f)
(define of-the-start 2)                                                 ; how often what the start left is still to be collected
(define left-alone 1000)                                                ; ms
(define longest-pause 30000)                                            ; ms
(define (pause [typed? #f])         ; typed?: text is being typed at this moment, so that what came before it doesn't count
  (define takes (full-collection-takes))
  (if (or (and (positive? of-the-start) (not typed-ever?)) (and (not typed?) (much-came?))) left-alone (min longest-pause (max left-alone (* 20 takes) (/ (* takes takes) 5)))))
(define at-rest (* 8 1024 1024))                                        ; a program at rest allocates less than this from one look to the next
(define (give-back-when-left-alone! b)
  (define w (work-made b))   ; a loop of its own has one by now; none is made here, so not before the first turn
  (when (and w (work-own? w) (positive? of-the-start) (not looking?))
    (set! last-input (current-inexact-milliseconds))
    (look-later! w left-alone)))
(define (look-later! w ms)
  (set! looking? #t)
  (define allocated-before (allocated))
  (define (look)
    (define left (- (+ last-input (pause)) (current-inexact-milliseconds)))
    (define rests? (< (- (allocated) allocated-before) at-rest))
    (cond
      [(positive? left) (look-later! w (min left left-alone))]
      [(or (positive? of-the-start) (not (eq? (full-collection-is) 'far)) (and rests? (worth-giving-back?)))
       (set! of-the-start (max 0 (sub1 of-the-start)))
       (set! looking? #f)
       (give-back-memory!)
       (give-back-c-memory!)
       (when (positive? of-the-start) (look-later! w (pause)))]
      [rests? (set! looking? #f)]
      [else (look-later! w (pause))]))
  (swap! (work-timers w) (lambda (ts) (cons (mcons (+ (current-inexact-milliseconds) ms) (job #f look)) ts))))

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

;; How each event, queued thunk, timer and animation tick runs: ((current-event-wrapper) thunk), with the parameter as it is
;; in those settings. An application sets it to run them outside whatever its own code was doing when it entered the loop: a
;; command that waits on a dialog runs the loop, and a click then is the person's, not that command's. What one raises ends a
;; loop that a program turns, and is that program's; a loop on a thread of its own reports it and goes on.
;; A queued thunk and a timer are calls through the invoker, and so a transaction each (tree/batch.rkt; rally #775). An input event is not one as
;; a whole: each callback that it runs is. A control that calls on-change and then goes on with its own state counts on the callback's signal
;; having reached the properties bound to it by then; a transaction round the whole event would lay that value over the control's later state.
(define current-event-wrapper (make-parameter (lambda (thunk) (thunk)) #f 'current-event-wrapper))
(define (run-event w s thunk)
  (define (run) (in-settings s (lambda () ((current-event-wrapper) thunk))))
  (if (work-own? w) (reporting run) (run)))
