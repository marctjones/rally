#lang racket/base
;; Work that takes a while, for a window that stays usable meanwhile (docs/LANGUAGE.md, rally #597)
;;
;;   (in-background work #:done answer! #:failed failed!) -> stop
;;
;; work runs in a thread of its own. What it returns goes to answer!, and what it raises to failed!, where state may be set: between two events of
;; the program's windows. (stop) ends the work with all that it opened, and nothing is heard of it afterwards. Without failed! an exception is
;; the program's as any other in a callback is.
(require (only-in "../../main.rkt" call-soon))
(provide in-background)

(define (in-background work #:done [answer! void] #:failed [failed! raise])
  (define mine (make-custodian))
  (define around (current-parameterization))      ; the program's own, with its custodian: that of the work ends with it
  (define wanted? #t)
  (define (stop) (set! wanted? #f) (custodian-shutdown-all mine))
  (define (tell! f v) (call-soon (lambda () (when wanted? (stop) (call-with-parameterization around (lambda () (f v)))))))
  (parameterize ([current-custodian mine])
    (thread (lambda ()
              (define-values (hear what)
                (with-handlers ([(lambda (e) (not (exn:break? e))) (lambda (e) (values failed! e))]) (values answer! (work))))
              (tell! hear what))))
  stop)
