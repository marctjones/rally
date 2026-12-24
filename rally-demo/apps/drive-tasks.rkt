#lang racket/base
;; A script that drives the tutorial's Tasks from another process, through its door (rally #366; the program is
;; rally-demo/apps/tasks-door.rkt). It names what it acts on as a person would, by role and name, and requires nothing
;; of Rally but the door's client.
(require racket/contract/base racket/list "../../rally/door-client.rkt")
(provide
 (contract-out
  [drive-tasks! (-> door-connection? (non-empty-listof string?) (or/c #f string?))]))

;; Adds a task for each title, ticks the first, and gives the list's text as the window shows it then.
(define (drive-tasks! c titles)
  (define window (first (door-windows c)))
  (for ([title (in-list titles)])
    (door-act! c window (door-find c window #:role 'text-input #:name "New task") 'set-value title)
    (door-act! c window (door-find c window #:role 'button #:name "Add") 'press))
  (door-act! c window (door-find c window #:role 'checkbox #:name (first titles)) 'toggle)
  (door-text c window (door-find c window #:role 'list #:name "Tasks")))

(module+ main
  (define c (door-connect "Tasks"))
  (displayln (drive-tasks! c '("Buy milk" "Call Ada")))
  (door-disconnect! c))
