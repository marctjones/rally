#lang racket/base
;; How far the program's work is, on its Dock or taskbar icon (layer 1; rally #361), for a person who is in another program meanwhile.
;;
;;   (set-app-progress! 0.4)      -> #t, or #f when the desktop shows none
;;   (set-app-progress! 'busy)    it goes on, and there is no telling how far
;;   (set-app-progress! #f)       nothing goes on
;;   (host-offers? 'app-progress)
;;
;; A host service (tree/service.rkt): an app-progress, made of (show! value), value as above, and (offered?).
;; It is told of whole hundredths only, so a program may say it as often as it likes.
(require racket/contract/base "service.rkt")
(define value/c (or/c #f 'busy (real-in 0 1)))
(provide
 (contract-out
  [set-app-progress! (-> value/c boolean?)]
  [make-app-progress (->* ((-> value/c any)) ((-> boolean?)) app-progress?)]
  [app-progress-again! (-> app-progress? void?)]   ; for a host: a window has come that does not show it yet
  [memory-app-progress (-> app-progress?)]
  [app-progress? (-> any/c boolean?)]
  [headless-app-progress (-> value/c)]))

(struct app-progress (show! offered? [shown #:mutable])
  #:property prop:host-service (lambda (p) (and ((app-progress-offered? p)) 'app-progress)))
(define (make-app-progress show! [offered? (lambda () #t)]) (app-progress show! offered? #f))
(define (app-progress-again! p) (when (app-progress-shown p) ((app-progress-show! p) (app-progress-shown p))) (void))
(define (memory-app-progress) (make-app-progress void))

(define (set-app-progress! value)
  (define p (host-service app-progress? #:start? (and value #t)))
  (define now (if (real? value) (/ (round (* 100 (inexact->exact value))) 100) value))
  (cond
    [(not p) #f]
    [(equal? now (app-progress-shown p)) #t]
    [(or (not now) ((app-progress-offered? p)))
     ((app-progress-show! p) now)
     (set-app-progress-shown! p now)
     #t]
    [else #f]))

;; The headless host: what the icon shows
(define (headless-app-progress)
  (define p (host-service app-progress?))
  (and p (app-progress-shown p)))
