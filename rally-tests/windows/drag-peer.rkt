#lang racket/base
;; Another application, for the drag check of win32-host-checks.rkt: a window with something to drag above and a place to drop
;; below. It writes what happens to it to its output, a datum a line:
;;   (ready hwnd)   the window's handle, as a number   (dropped action text files)   (ended action)
;; and ends when its input does.
(require ffi/unsafe "../../rally/private/windows/window.rkt" "../../rally/private/tree/drag.rkt" "../../rally/private/elements/text.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/theme/default.rkt"
         (only-in "../../rally/private/host/native/driver.rkt" native-window-handle) (only-in "../../rally/private/host/win32/backend.rkt" win32-window-hwnd))
(module+ main
  (define (say v) (writeln v) (flush-output))
  (define source
    (text "peer source" #:height 60
          #:drag (lambda (x y) (drag (drag-data #:text "from the peer ✓" #:files '("C:\\a b.txt" "C:\\dïr\\#1.txt"))
                                     #:on-end (lambda (action) (say (list 'ended action)))))))
  (define target
    (text "peer target" #:height 60
          #:drop (drop-target #:over drop-event-action
                              #:on-drop (lambda (e action)
                                          (define d (drop-event-data e))
                                          (say (list 'dropped action (drag-data-text d) (drag-data-files d)))))))
  (define w (open-window (column #:align 'stretch source target) #:title "Rally drag peer" #:x 40 #:y 360 #:width 200 #:height 120
                         #:theme light-theme #:menu-bar? #f))
  ;; void: a module prints what an expression answers, among what the check reads
  (void (call-after 1000 (lambda () (say (list 'ready (cast (win32-window-hwnd (native-window-handle w)) _pointer _intptr))))))
  (let loop () (unless (eof-object? (read-char)) (loop)))
  (exit 0))
