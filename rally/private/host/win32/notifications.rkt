#lang racket/base
;; Notifications on Windows (layer 3; rally #361): what an icon of the notification area says, which Windows 10 and later show as
;; any notification. A toast of the newer kind has buttons, but only for a program whose installer has put a shortcut with its id in the Start menu.
;; This kind has none, so a click does what the first would when the program gave the click nothing to do. Windows shows one at a time.
;;
;;   (win32-notifications post!) -> the service the backend lists (mechanisms/notifications.rkt); post! queues a host event
(require "notify-icon.rkt" "../../mechanisms/notifications.rkt" (only-in "../native/backend.rkt" host-call))
(provide win32-notifications)

(define (win32-notifications post!)
  (define current #f)      ; (cons key answer!) of the one that shows
  (define (end! choice)
    (define ended current)
    (when ended
      (set! current #f)
      ((cdr ended) choice)))
  (define (heard choice)
    (lambda (x y)
      (post! (host-call (lambda ()
                          (notify-icon-hush!)
                          (end! choice))))))
  (on-notify-icon! 'said (heard 'only))
  (on-notify-icon! 'gone (heard 'gone))
  (make-notifications
   (lambda (key title body buttons answer!)
     (define said? (notify-icon-say! title body))
     (when said?
       (unless (and current (equal? key (car current))) (end! 'gone))
       (set! current (cons key answer!)))
     said?)
   (lambda (key)
     (when (and current (equal? key (car current)))
       (set! current #f)
       (notify-icon-hush!)))))
