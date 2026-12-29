#lang racket/base
;; What an exception says about whose code was at fault (layer 1; rally #667). invoker.rkt's fault-owner decides from it.
;;
;;   (raise-refused site who message field value ...)    as raise-arguments-error, for a value that a control was given and refuses: the fault of
;;                                                  who set it (exn:fail:contract:refused), not of the control's code
;;   (blamed-party v)    the party that a contract's error blames, or #f
;;   the-program         the party that stands for the program, where the other is an owner (owned-value.rkt)
(require racket/contract/combinator "../base/site.rkt")
(provide raise-refused exn:fail:contract:refused? blamed-party the-program)

(struct exn:fail:contract:refused exn:fail:contract ())
(define (raise-refused site who message . fields)
  (define e (with-handlers ([exn:fail:contract? values]) (apply raise-arguments-error who message fields)))
  (raise (exn:fail:contract:refused (string-append (exn-message e) (if site (string-append "\n  made at: " (site->string site)) "")) (exn-continuation-marks e))))

(define the-program 'program)
(define (blamed-party v)
  (and (exn:fail:contract:blame? v)
       (blame-positive (exn:fail:contract:blame-object v))))
