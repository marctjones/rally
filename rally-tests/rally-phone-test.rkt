#lang racket/base
;; What a phone's host tells of its window and its program, on the host with no system: what is covered, and whether the program is in front.
(require rackunit "../rally/private/base/geom.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/element.rkt"
         "../rally/private/elements/button.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/host/native/backend.rkt" "../rally/private/host/native/driver.rkt" "../rally/private/host/native/test-backend.rkt"
         (only-in "../rally/private/host/native/driver/work.rkt" work-of work-life))

(define none (insets 0 0 0 0))
(define upright (host-metrics (insets 0 50 0 30) 0 none))
(define (phone tree [metrics upright])
  (define-values (b control) (make-test-backend #:os 'ios #:metrics metrics))
  (define w (open-native-window b tree #:width 390 #:height 844 #:theme light-theme))
  (define (turn!) (native-host-step! b #:timeout 0))
  (turn!) (turn!)
  (values w b control (car (control 'windows)) (lambda () (turn!) (turn!))))
(define (box el) (define b (element-absolute-bounds el)) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))

(test-case "a window's tree keeps clear of the camera and the bars, also once the phone is turned"
  (define b (button "Fills"))
  (define-values (w _b control h turn!) (phone b))
  (check-equal? (box b) '(0 50 390 764))
  (control 'metrics! h (host-metrics (insets 47 0 47 21) 0 none))
  (control 'resize! h 844 390)
  (turn!)
  (check-equal? (box b) '(47 0 750 369))
  (native-window-close! w))

(test-case "the keyboard makes room for itself, over the system's bar, and gives it back"
  (define b (button "Fills"))
  (define-values (w _b control h turn!) (phone b))
  (control 'metrics! h (host-metrics (insets 0 50 0 30) 336 none)) (turn!)
  (check-equal? (box b) '(0 50 390 458))
  (control 'metrics! h upright) (turn!)
  (check-equal? (box b) '(0 50 390 764))
  (native-window-close! w))

(test-case "a window that covers nothing has its tree as it was given"
  (define b (button "Fills"))
  (define-values (w _b control h turn!) (phone b #f))
  (check-equal? (box b) '(0 0 390 844))
  (native-window-close! w))

(test-case "the program knows whether it is in front, and has no frame while its window has no surface"
  (define text (signal "one"))
  (define b (button text))
  (define-values (w backend control h turn!) (phone b))
  (define life (work-life (work-of backend)))
  (check-equal? (signal-peek life) 'active)
  (control 'post! (host-life 'background)) (control 'post! (host-seen h #f)) (turn!)
  (check-equal? (signal-peek life) 'background)
  (define shown (length (control 'presents h)))
  (signal-set! text "two") (turn!)
  (check-equal? (length (control 'presents h)) shown "nothing is drawn")
  (control 'post! (host-memory-low))
  (control 'post! (host-seen h #t)) (control 'post! (host-life 'active)) (turn!)
  (check-equal? (signal-peek life) 'active)
  (check-true (> (length (control 'presents h)) shown) "and all of it when it is back")
  (native-window-close! w))
