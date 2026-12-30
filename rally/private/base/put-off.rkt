#lang racket/base
;; A trial for rally #712: Racket's own full collection is put off while a person types, up to a bound, and taken in the next short pause.
(require ffi/unsafe/vm)
(provide full-collected! put-off-until! full-near? put-off-times)
(define on? (and (eq? (system-type 'vm) 'chez-scheme) (not (getenv "RALLY_NO_PUT_OFF"))))
(define bytes-allocated (and on? (vm-primitive 'bytes-allocated)))
(define current-memory-bytes (and on? (vm-primitive 'current-memory-bytes)))
(define collect (and on? (vm-primitive 'collect)))
(define collect-request-handler (and on? (vm-primitive 'collect-request-handler)))
;; Racket's rule (rumble/memory.ss, the same in 9.0 to 9.4): all is collected once what is in use, or what is held, has grown by 8192 times its square root
(define (room n) (inexact->exact (floor (* 8192 (sqrt n)))))
(define used 0) (define held 0)        ; after the last full collection
(define until 0.0) (define times 0)
(define usual #f)
(define (put-off-until! ms) (set! until ms))
(define (put-off-times) times)
(define (note!) (set! used (bytes-allocated)) (set! held (current-memory-bytes)))
(define (past? part) (or (>= (bytes-allocated) (+ used (* part (room used)))) (>= (current-memory-bytes) (+ held (* part (room held))))))
(define (full-near?) (and usual (past? 3/4)))
(define (full-collected!)
  (when on?
    (note!)
    (unless usual (set! usual (collect-request-handler)) (collect-request-handler collect!))))
(define (collect!)
  (cond [(not (past? 9/10)) (usual)]   ; a little early: what Racket counts from is a little less, without what waits for finalizers
        [(and (< (current-inexact-milliseconds) until) (not (past? 2)))
         (set! times (add1 times))
;; Racket's own handler would now take everything each time, and collect-garbage can only be asked for what is new or for everything. New things alone
         ;; pile up, some 1 MB a letter in a large program. So what is a little older is collected by Chez Scheme directly, as often as Racket does: every 4th
         ;; and 16th time. Racket's own accounts are kept by the collection of what is new after it
         (define g (cond [(zero? (modulo times 16)) 2] [(zero? (modulo times 4)) 1] [else 0]))
         (when (positive? g) (collect g 1 (add1 g)))
         (collect-request-handler usual) (collect-garbage 'minor) (collect-request-handler collect!)]
        [else (usual) (note!)]))
