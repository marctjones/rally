#lang racket/base
;; Work on a thread with a processor core of its own, which can be stopped at any time. For task-view and arriving
;; items.
;;
;;   (define stop! (start-parallel-work work))    runs (work) under a custodian of its own
;;   (stop!)                                      ends its threads, ports and processes; again does nothing
;;
;; The work is also stopped soon after the custodian that was current when it started is shut down.
;;
;; On Racket 9.3 (rally #396) custodian-shutdown-all keeps a lock that covers all custodians while it waits for a parallel
;; thread to stop. The thread cannot stop if it wants that lock, as it does to open a file or to make a large string, and
;; then all of Racket waits for good. kill-thread keeps no such lock. So stop! first kills the threads. And the work's
;; custodian is not below the caller's, whose shutdown would reach the threads with the lock kept: a watcher waits for that
;; shutdown to be over, and then stops the work.
;;
;; All of Racket waits in stop! until each thread is where it can stop: under 1 ms is usual for work that computes, 10 ms for
;; work that does nothing but open files, where 200 ms was seen.
(require (only-in ffi/unsafe/custodian make-custodian-at-root))
(provide start-parallel-work)

(define top (make-custodian-at-root))          ; above all work and its watchers; never shut down
;; the custodian of work that runs -> its caller's. Kept here, as Racket merges a custodian that nothing refers to into the one
;; above it, and the watcher would then wait for good.
(define callers (make-hasheq))

(define (start-parallel-work work)
  (define caller (current-custodian))
  (define caller-ends (make-custodian-box caller #t))         ; an event: ready once caller is shut down
  (define c (make-custodian top))
  (hash-set! callers c caller)
  (define (stop!)
    (kill-threads! c top)
    (custodian-shutdown-all c)
    (hash-remove! callers c)
    (unless (eq? watcher (current-thread))
      (parameterize ([current-custodian top]) (kill-thread watcher))))
  (define watcher
    (parameterize ([current-custodian top]) (thread (lambda () (sync caller-ends) (stop!)))))
  (parameterize ([current-custodian c] [current-subprocess-custodian-mode 'kill])
    (thread #:pool 'own work))
  stop!)

;; The threads under c, which is under parent, and under the custodians in it. One may start another meanwhile, so this
;; looks until none runs.
(define (kill-threads! c parent)
  (define managed (custodian-managed-list c parent))
  (define threads (for/list ([m (in-list managed)] #:when (and (thread? m) (thread-running? m))) m))
  (for ([m (in-list managed)] #:when (custodian? m)) (kill-threads! m c))
  (unless (null? threads)
    (parameterize ([current-custodian c]) (for-each kill-thread threads))
    (kill-threads! c parent)))
