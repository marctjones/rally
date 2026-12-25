#lang racket/base
;; A script that drives the tutorial's Tasks from another process, through its door (rally #366; the program is
;; rally-demo/apps/tasks-door.rkt). It names what it acts on as a person would, by role and name, and requires nothing
;; of Rally but the door's client. With --watch it prints the list each time the window changes, until the window closes.
(require racket/contract/base racket/list "../../rally/door-client.rkt")
(provide
 (contract-out
  [watch-tasks (-> door-connection? (-> string? any) any)]
  [drive-tasks! (-> door-connection? (non-empty-listof string?) (or/c #f string?))]))

;; Adds a task for each title, ticks the first, and gives the list's text as the window shows it then.
(define (drive-tasks! c titles)
  (define window (first (door-windows c)))
  (for ([title (in-list titles)])
    (door-act! c window (door-find c window #:role 'text-input #:name "New task") 'set-value title)
    (door-act! c window (door-find c window #:role 'button #:name "Add") 'press))
  (door-act! c window (door-find c window #:role 'checkbox #:name (first titles)) 'toggle)
  (tasks-text c window))
(define (tasks-text c window) (door-text c window (door-find c window #:role 'list #:name "Tasks")))
;; Calls heard with the list's text at each change that shows in it, until the window closes. Nothing is read while nothing changes.
(define (watch-tasks c heard)
  (define window (first (door-windows c)))
  (door-watch! c window)
  (let loop ([last #f])
    (define now (tasks-text c window))
    (unless (equal? now last) (heard (or now "")))
    (unless (equal? (hash-ref (door-wait c) 'event) "closed") (loop now))))

(module+ main
  (define watch? (equal? (current-command-line-arguments) #("--watch")))
  (define c (door-connect "Tasks"))
  (if watch?
      (watch-tasks c (lambda (s) (displayln s) (newline)))
      (displayln (drive-tasks! c '("Buy milk" "Call Ada"))))
  (door-disconnect! c))
