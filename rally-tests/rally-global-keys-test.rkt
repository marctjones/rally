#lang racket/base
;; Global shortcuts (tree/global-keys.rkt, #361) and a program that stays with no window (windows/application.rkt), on the headless host.
(require rackunit "../rally/private/windows/application.rkt" "../rally/private/windows/window.rkt" "../rally/private/tree/service.rkt" "../rally/private/tree/global-keys.rkt" "../rally/private/tree/action.rkt" "../rally/private/mechanisms/layout.rkt")

(void (putenv "RALLY_HOST" "headless"))

(test-case "keys that type text are refused"
  (define act (action 'note "Note" #:run void))
  (for ([bad (in-list (list #\n '(shift #\n) #\!))])
    (check-exn exn:fail:contract? (lambda () (set-global-key! bad act)))))

(test-case "a key runs its action after the last window has closed, and the program ends when it says so"
  (define notes 0)
  (define ended? #f)
  (check-true
   (run-application
    #:id "org.rally.test" #:name "Rally test" #:one-copy? #f #:stay? #t
    (lambda (files)
      (check-true (host-offers? 'global-keys))
      (check-false (host-offers? 'no-such-service))
      (check-equal? (program-id) "org.rally.test")
      (check-true (set-global-key! '(meta shift #\n) (action 'note "Note" #:run (lambda () (set! notes (add1 notes))))))
      (define w (open-window (column) #:title "Test"))
      (call-soon
       (lambda ()
         (window-close! w)
         (call-after 50
                     (lambda ()
                       (check-true (headless-global-key! '(shift meta #\n)))
                       (remove-global-key! '(meta shift #\n))
                       (check-false (headless-global-key! '(meta shift #\n)))
                       (set! ended? #t)
                       (quit-application!))))))))
  (check-equal? notes 1)
  (check-true ended?)
  (check-false (program-id)))
