#lang racket/base
;; Input events can get more fields (rally #360): a program matches and makes them by name, and one that goes by
;; position is told so when it is compiled.
(require rackunit racket/match (except-in "../rally/private/mechanisms/input.rkt" make-pointer-event) (only-in (submod "../rally/private/mechanisms/input.rkt" checked) make-pointer-event) "../rally/private/base/geom.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/host/native/backend.rkt" "../rally/private/host/native/test-backend.rkt"
         "../rally/private/host/native/driver.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/theme/default.rkt")

(define-namespace-anchor here)
(define (compiling e) (parameterize ([current-namespace (namespace-anchor->namespace here)]) (expand e)))

(test-case "an event is matched by field, and a copy keeps the fields it does not name"
  (define e (make-pointer-event 'pointer-down #:x 3 #:y 4 #:device 'pen #:id 2 #:pressure 0.5))
  (check-equal? (match e [(struct* pointer-event ([device 'pen] [pressure p])) p]) 0.5)
  (define moved (event-at e 10 20))
  (check-equal? (list (event-x moved) (pointer-event-device moved) (pointer-event-id moved) (pointer-event-pressure moved))
                '(10 pen 2 0.5))
  (check-equal? (wheel-event-phase (event-at (make-wheel-event #:dy 1 #:phase 'momentum) 1 1)) 'momentum))

(test-case "what a mouse says when nothing else is said"
  (check-match (make-pointer-event 'click) (struct* pointer-event ([device 'mouse] [id 0] [pressure #f])))
  (check-match (make-wheel-event) (struct* wheel-event ([dx 0] [dy 0] [phase #f]))))

(test-case "a device, a pressure or a phase there is not is refused"
  (check-exn exn:fail:contract? (lambda () (make-pointer-event 'click #:device 'foot)))
  (check-exn exn:fail:contract? (lambda () (make-pointer-event 'click #:pressure 2)))
  (check-exn exn:fail:contract? (lambda () (make-host-wheel 'w 0 0 #:phase 'over))))

(test-case "a match or a call by position does not compile, and says what to write"
  (check-exn #rx"matched by field: \\(struct\\* pointer-event .*with the fields \\(type x y button"
             (lambda () (compiling '(match 1 [(pointer-event 'click x y _ _ _ _) x]))))
  (check-exn #rx"made with make-key-event" (lambda () (compiling '(key-event 'key-down #\a '() 0))))
  (check-exn #rx"made with make-host-wheel" (lambda () (compiling '(map host-wheel '())))))

(test-case "what a host says of the device, the pressure and the phase reaches the element"
  (define heard '())
  (define-element listener #:semantics (lambda (el) (semantics #:role 'group #:name "listener")) #:intrinsic (lambda (el) (size 100 100))
    #:on-event (lambda (el e) (set! heard (cons e heard)) #t))
  (define-values (b control) (make-test-backend))
  (define w (open-native-window b (listener) #:width 100 #:height 100 #:theme light-theme))
  (define h (car (control 'windows)))
  (define (settle!) (for ([i (in-range 3)]) (native-host-step! b #:timeout 0)))
  (settle!)
  (control 'post! (make-host-pointer h 'pointer-down 5 5 #:button 'right #:device 'pen #:id 3 #:pressure 0.25))
  (control 'post! (make-host-wheel h 5 5 #:dy 1 #:phase 'began))
  (settle!)
  (define (pen? type)
    (for/or ([e (in-list heard)])
      (match e [(struct* pointer-event ([type (== type)] [device 'pen] [id 3] [pressure 0.25])) #t] [_ #f])))
  (check-true (pen? 'pointer-down))
  (check-true (pen? 'context-menu))
  (check-true (for/or ([e (in-list heard)]) (match e [(struct* wheel-event ([phase 'began])) #t] [_ #f]))))
