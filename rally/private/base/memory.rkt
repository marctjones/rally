#lang racket/base
;; How Rally has Racket's collector work in a program with windows (layer 0; rally #431, #450). Racket CS only, by Chez Scheme's
;; own parameters; elsewhere both do nothing.
;;
;; Instantiating this module puts off the next collection until 256 MB have been allocated. While a program starts, nearly
;; all that it allocates stays in use, so each of the thirty-odd collections until its first window copies it again for little.
;; That first collection, or give-back-memory!, whichever comes first, puts things back as they were. main.rkt requires
;; this module before all others, since the modules' bodies are what allocates.
;;
;;   (give-back-memory!)   collects everything, and gives the system the memory that is then empty. From then on Racket keeps a
;;       quarter of what is in use as empty memory for later, where it keeps as much again: over 100 MB in a small program. It takes
;;       some 50 ms, so the driver calls it once its first window has been left alone for a moment
;;
;; What is loaded could be put where no later collection looks at it (Chez Scheme's static generation): some 15 MB less at rest, and a full collection of 1 ms in
;; place of 80. It is not done, since what is dead there goes on holding all that it points to. A queue in use at that moment, a program's own or
;; an async-channel, would then keep everything that ever passes through it.
(require "contract.rkt" ffi/unsafe/vm)
(provide (contract-out [give-back-memory! (-> void?)]))

(define chez? (eq? (system-type 'vm) 'chez-scheme))
(define (parameter-of name) (and chez? (vm-primitive name)))
(define collect-trip-bytes (parameter-of 'collect-trip-bytes))         ; what is allocated between two collections
(define collect-request-handler (parameter-of 'collect-request-handler))
(define heap-reserve-ratio (parameter-of 'heap-reserve-ratio))         ; the empty memory kept, to that in use

(define first-collection-after (* 256 1024 1024))
(define kept-empty 0.25)

(define put-back! void)
(when (and chez? (< (collect-trip-bytes) first-collection-after))
  (let ([usual (collect-trip-bytes)] [collect! (collect-request-handler)])
    (set! put-back! (lambda ()
                      (set! put-back! void)
                      (collect-trip-bytes usual)
                      (collect-request-handler collect!)))
    (collect-trip-bytes first-collection-after)
    (collect-request-handler (lambda () (put-back!) (collect!)))))

(define (give-back-memory!)
  (put-back!)
  (when chez?
    (heap-reserve-ratio kept-empty)
    (collect-garbage)))
