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
(require "contract.rkt" ffi/unsafe/vm)
(provide (contract-out [give-back-memory! (-> void?)]))

(define chez? (eq? (system-type 'vm) 'chez-scheme))
(define (parameter-of name) (and chez? (vm-primitive name)))
(define collect-trip-bytes (parameter-of 'collect-trip-bytes))         ; what is allocated between two collections
(define collect-request-handler (parameter-of 'collect-request-handler))
(define heap-reserve-ratio (parameter-of 'heap-reserve-ratio))         ; the empty memory kept, to that in use

(define in-place-minimum-generation (parameter-of 'in-place-minimum-generation))
(define first-collection-after (* 256 1024 1024))
(define kept-empty 0.25)

(define put-back! void)
(when chez? (in-place-minimum-generation 5))      ; a full collection moves all that is left together, and leaves no holes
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
    (collect-garbage)
    ;; What is loaded stays: nearly all of what is in use now. From here on no collection looks at it again, which took 75 to 110 ms each time
    (unless frozen? (set! frozen? #t) ((vm-eval '(lambda () (with-interrupts-disabled (collect 4 'static))))))))
(define frozen? #f)
