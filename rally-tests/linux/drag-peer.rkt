#lang racket/base
;; Another application, for the drag checks of gtk-host-checks.rkt: a window titled "Rally drag peer" with something to
;; drag above and a place to drop below. It writes what happens to it to its output, a datum a line:
;;   (ready)   (dropped action text files)   (ended action)
;; and ends when its input does.
(require "../../rally/private/host/native/driver.rkt" "../../rally/private/host/gtk/backend.rkt" "../../rally/private/tree/drag.rkt" "../../rally/private/elements/text.rkt" "../../rally/private/mechanisms/layout.rkt"
         "../../rally/private/theme/default.rkt")
(module+ main
  (define (say v) (writeln v) (flush-output))
  (define source
    (text "peer source" #:height 60
          #:drag (lambda (x y) (drag (drag-data #:text "from the peer ✓" #:files '("/tmp/a b.txt" "/tmp/dïr/#1.txt"))
                                     #:on-end (lambda (action) (say (list 'ended action)))))))
  (define target
    (text "peer target" #:height 60
          #:drop (drop-target #:over drop-event-action
                              #:on-drop (lambda (e action)
                                          (define d (drop-event-data e))
                                          (say (list 'dropped action (drag-data-text d) (drag-data-files d)))))))
  (void (open-native-window gtk-backend (column #:align 'stretch source target) #:title "Rally drag peer"
                            #:width 200 #:height 120 #:theme light-theme))
  (define stop (thread (lambda () (let loop () (unless (eof-object? (read-char)) (loop))))))
  (define start (current-inexact-milliseconds))
  (let loop ([said? #f])
    (native-host-step! gtk-backend #:timeout 0.05)
    (define ready? (or said? (> (- (current-inexact-milliseconds) start) 1000)))
    (when (and ready? (not said?)) (say '(ready)))
    (unless (thread-dead? stop) (loop ready?))))
