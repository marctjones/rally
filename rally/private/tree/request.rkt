#lang racket/base
;; Where and by whom what runs now was asked for (layer 1; rally #706, #700). Both hold for all that comes of the request on its thread, so
;; also for a program's own #:on-change when a client of the door sets a field, and not for what a timer or another thread does later.
;;
;;   (current-place)     an element, a window, a root, or a value of a framework's: where a command is run from. #f: nowhere that is known.
;;                       Several documents may be open, so a command that is declared once finds the one it is to change by it
;;   (current-author)    'person, or an author: (author kind name), kind 'script, 'client or 'extension. A client's name is its own word and proves
;;                       nothing, so it is there to be shown
;;   (call-at place thunk)   (call-as-author author thunk)
;;   (current-runs)      a list of the runs of commands (command-run.rkt) that what changes now is the doing of, or #f outside of any
;;   (current-gathering) the box in which the runs of a script are gathered, or #f
(require racket/contract/base (only-in "owner.rkt" check-program))
(provide
 author/c
 (contract-out
  [struct author ([kind (or/c 'script 'client 'extension)] [name string?])]
  [current-place (-> any/c)]
  [current-author (-> author/c)]
  [call-at (-> any/c (-> any) any)]
  [current-runs (-> (or/c #f list?))]
  [current-gathering (-> (or/c #f box?))]
  [call-as-runs (-> (or/c list? box?) (-> any) any)]
  [call-as-author (-> author/c (-> any) any)]))

(struct author (kind name) #:transparent)
(define author/c (or/c 'person author?))
;; A parameter alone would hold for what runs later too, since a timer, a thread and a window's events have the parameters of the code that
;; asked for them. So it holds a request, which is on only while its call runs; one that is over leaves it to the one around it (#751).
(struct request ([on? #:mutable] value outer))
(define place (make-parameter #f))
(define asker (make-parameter #f))
(define runs (make-parameter #f))       ; the runs, or the box of a gathering, in which no run is on yet
(define (value-of-now where otherwise)
  (let up ([r (where)])
    (cond [(not r) otherwise]
          [(request-on? r) (request-value r)]
          [else (up (request-outer r))])))
(define (call-during where v thunk)
  (define r (request #f v (where)))
  (dynamic-wind (lambda () (set-request-on?! r #t))
                (lambda () (parameterize ([where r]) (thunk)))
                (lambda () (set-request-on?! r #f))))
(define (current-place) (value-of-now place #f))
(define (current-author) (value-of-now asker 'person))
(define (call-at p thunk) (call-during place p thunk))
(define (current-runs) (let ([r (value-of-now runs #f)]) (and (list? r) r)))
(define (current-gathering) (let ([r (value-of-now runs #f)]) (and (box? r) r)))
(define (call-as-runs r thunk) (call-during runs r thunk))
(define (call-as-author a thunk)
  (check-program 'call-as-author)      ; an owner's code would say that another did it
  (call-during asker a thunk))

(module+ test
  (require rackunit)
  (define helper (author 'client "Helper"))
  (define (now) (list (current-author) (current-place)))
  (define (later) (let ([settings (current-parameterization)]) (lambda () (call-with-parameterization settings now))))
  (test-case "a request holds for all that it calls, also on a thread that it waits for, and is over when it returns, raises or jumps out (#751)"
    (check-equal? (now) '(person #f))
    (define asked #f)
    (define heard (call-as-author helper (lambda ()
                                           (set! asked (later))
                                           (define there #f)
                                           (thread-wait (thread (lambda () (set! there (now)))))
                                           (list there (call-at 'here now) (asked)))))
    (check-equal? heard (list (list helper #f) (list helper 'here) (list helper #f)))
    (check-equal? (asked) '(person #f))
    (check-equal? ((let/ec leave (call-at 'here (lambda () (leave (later)))))) '(person #f)))
  (test-case "one inside another that is over leaves it to the outer one"
    (call-as-author helper
      (lambda ()
        (define inner (call-as-author 'person (lambda () (call-at 'here later))))
        (check-equal? (inner) (list helper #f))))))
