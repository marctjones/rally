#lang racket/base
;; The tray icon (mechanisms/tray.rkt, #361), on the headless host.
(require rackunit "../rally/private/windows/window.rkt" "../rally/private/tree/service.rkt" "../rally/private/mechanisms/tray.rkt" "../rally/private/tree/action.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/menu-bar.rkt")

(void (putenv "RALLY_HOST" "headless"))

(define ran '())
(define (act id #:enabled? [enabled? #t])
  (action id (symbol->string id) #:enabled? enabled? #:run (lambda () (set! ran (cons id ran)))))
(define (labels) (for/list ([c (in-list (headless-tray-menu))]) (if (menu-separator? c) '- (menu-command*-label c))))

(test-case "the menu follows its signals, and runs what is chosen"
  (call-now
   (lambda ()
     (define ready? (signal #f))
     (define recent (signal '()))
     (define-values (new sync quit) (values (act 'new) (act 'sync #:enabled? ready?) (act 'quit)))
     (check-true (host-offers? 'tray))
     (check-false (headless-tray-menu))
     (check-true (set-tray! (tray #:icon 'add #:title "Notes" #:menu (list new sync recent menu-separator quit))))
     (check-equal? (labels) '("new" "sync" - "quit"))
     (check-false (headless-click-tray! sync))
     (signal-set! ready? #t)
     (signal-set! recent (list (act 'last)))
     (check-equal? (labels) '("new" "sync" "last" - "quit"))
     (check-true (headless-click-tray! sync))
     (check-equal? ran '(sync)))))

(test-case "a click runs the tray's own action, and a tray that is taken away is gone"
  (call-now
   (lambda ()
     (set! ran '())
     (set-tray! (tray #:icon 'add #:title "Notes" #:action (act 'show)))
     (check-true (headless-click-tray!))
     (check-equal? ran '(show))
     (check-true (set-tray! #f))
     (check-false (headless-tray-menu))
     (check-false (headless-click-tray!)))))
