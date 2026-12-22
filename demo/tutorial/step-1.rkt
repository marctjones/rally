#lang racket/base
;; Tasks, step 1: a window with a text in it.
(require "../../elements/text.rkt"
         "../../host/window.rkt"
         "../../layout.rkt")
(provide open-tasks)

(define (open-tasks)
  (open-window (column #:padding 12
                       (text "Nothing to do"))
               #:title "Tasks" #:width 360 #:height 420))

(module+ main
  (set-app-name! "Tasks")
  (void (open-tasks))
  (wait-for-windows))
