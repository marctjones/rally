#lang racket/base
;; (load-at-root load)   runs load, which loads modules of Racket's that ask for a library by its bare name, and returns once it has.
;;
;; Racket's openssl is one: where Racket has no copy of its own, the name would be looked for in the folder that the program was started in.
;; The process and Racket are at the root meanwhile (root-folder.rkt). load does nothing else, since the whole process is taken there.
(require racket/contract/base "root-folder.rkt" (only-in "spawn.rkt" thread-apart))
(provide (contract-out [load-at-root (-> (-> any) void?)]))

(define one-at-a-time (make-semaphore 1))
(define (load-at-root load)
  (define problem #f)
  ;; apart, so that whoever ends the caller doesn't leave the process at the root
  (thread-wait
   (thread-apart
    (lambda ()
      (call-with-semaphore one-at-a-time
        (lambda ()
          (dynamic-wind to-root!
                        (lambda () (with-handlers ([void (lambda (e) (set! problem e))]) (load)))
                        back!))))))
  (when problem (raise problem)))
