#lang racket/base
;; Work on a thread with a processor core of its own, which can be stopped at any time. For task-view, arriving items and
;; a text's completions.
;;
;;   (define stop! (start-parallel-work work))    runs (work) under a custodian of its own
;;   (stop!)                                      ends its threads, ports and processes; again does nothing
;;
;; On Racket 9.3 (rally #396) custodian-shutdown-all keeps a lock that covers all custodians while it waits for a parallel
;; thread to stop. The thread cannot stop if it wants that lock, as it does to open a file or to make a large string, and
;; then all of Racket waits for good. kill-thread keeps no such lock. So stop! first kills the threads.
(provide start-parallel-work)

(define (start-parallel-work work)
  (define parent (current-custodian))
  (define c (make-custodian parent))
  (parameterize ([current-custodian c] [current-subprocess-custodian-mode 'kill])
    (thread #:pool 'own work))
  (lambda ()
    (kill-threads! c parent)
    (custodian-shutdown-all c)))

;; The threads under c, which is under parent, and under the custodians in it. One may start another meanwhile, so this
;; looks until none runs.
(define (kill-threads! c parent)
  (define managed (custodian-managed-list c parent))
  (define threads (for/list ([m (in-list managed)] #:when (and (thread? m) (thread-running? m))) m))
  (for ([m (in-list managed)] #:when (custodian? m)) (kill-threads! m c))
  (unless (null? threads)
    (parameterize ([current-custodian c]) (for-each kill-thread threads))
    (kill-threads! c parent)))
