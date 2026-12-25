#lang racket/base
;; The tutorial's Tasks (rally-demo/tutorial/step-5.rkt) with a door open (rally #366), for a script in another process:
;;
;;   racket rally-demo/apps/tasks-door.rkt        and then, in another terminal,
;;   racket rally-demo/apps/drive-tasks.rkt           which adds two tasks, ticks the first and prints the list, or
;;   racket rally-demo/apps/drive-tasks.rkt --watch   which prints the list at each change
;;
;; Opening the door is the one line a program adds. Without it nothing listens.
(require "../../rally/main.rkt" "../../rally/door.rkt" (only-in "../tutorial/step-5.rkt" open-tasks))

(module+ main
  (set-app-name! "Tasks")
  (define window (call-now open-tasks))
  (define door (open-door (list window) #:name "Tasks"))
  (wait-for-windows)
  (door-close! door))
