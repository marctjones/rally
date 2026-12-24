#lang racket/base
;; Notifications (mechanisms/notifications.rkt, #361), on the headless host.
(require rackunit "../rally/private/windows/application.rkt" "../rally/private/windows/window.rkt" "../rally/private/tree/service.rkt" "../rally/private/mechanisms/notifications.rkt" "../rally/private/tree/action.rkt" "../rally/private/mechanisms/layout.rkt")

(void (putenv "RALLY_HOST" "headless"))

(define ran '())
(define (act id) (action id (symbol->string id) #:run (lambda () (set! ran (cons id ran)))))
(define-values (show open) (values (act 'show) (act 'open)))

(test-case "a button runs its action after the last window has closed"
  (run-application
   #:id "org.rally.test" #:name "Rally test" #:one-copy? #f #:stay? #t
   (lambda (files)
     (check-true (host-offers? 'notifications))
     (define n (notification "Done" #:body "a.pdf" #:action show #:actions (list open)))
     (define w (open-window (column) #:title "Test"))
     (check-true (notify! n))
     (call-soon
      (lambda ()
        (window-close! w)
        (call-after 50 (lambda ()
                         (check-equal? (headless-notifications) (list n))
                         (check-false (headless-click-notification! n (act 'other)))
                         (check-true (headless-click-notification! n open))
                         (check-equal? (headless-notifications) '())
                         (check-false (headless-click-notification! n))
                         (quit-application!)))))))
  (check-equal? ran '(open)))

(test-case "one with an id takes the place of the last, and one that is withdrawn is gone"
  (call-now
   (lambda ()
     (set! ran '())
     (define-values (first second other)
       (values (notification "1 of 2" #:id 'copying) (notification "2 of 2" #:id 'copying #:action show) (notification "Other")))
     (for-each notify! (list first other second))
     (check-equal? (headless-notifications) (list other second))
     (withdraw-notification! other)
     (check-equal? (headless-notifications) (list second))
     (check-true (headless-click-notification! second))
     (check-equal? ran '(show)))))
