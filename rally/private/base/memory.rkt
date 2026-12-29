#lang racket/base
;; How Rally has Racket's collector work in a program with windows (layer 0; rally #431, #450). Racket CS only, by Chez Scheme's
;; own parameters; elsewhere it does nothing.
;;
;; Instantiating this module has the collector work as is best while a program starts, until give-back-memory!: start-collector.rkt says how. main.rkt requires
;; this module before all others, since the modules' bodies allocate too.
;;
;;   (give-back-memory!)   collects everything, and gives the system the memory that is then empty. From then on Racket keeps a
;;       quarter of what is in use as empty memory for later, where it keeps as much again: over 100 MB in a small program. It takes
;;       some 50 ms, so the driver calls it once its first window has been left alone for a moment
;;
;; What is loaded could be put where no later collection looks at it (Chez Scheme's static generation): some 15 MB less at rest, and a full collection of 1 ms in
;; place of 80. It is not done, since what is dead there goes on holding all that it points to. A queue in use at that moment, a program's own or
;; an async-channel, would then keep everything that ever passes through it.
(require "contract.rkt" "start-collector.rkt" ffi/unsafe/vm)
(provide (contract-out [give-back-memory! (-> void?)]))

(define chez? (eq? (system-type 'vm) 'chez-scheme))
(define heap-reserve-ratio (and chez? (vm-primitive 'heap-reserve-ratio)))         ; the empty memory kept, to that in use
(define kept-empty 0.25)

(define (give-back-memory!)
  (end-start!)
  (when chez?
    (heap-reserve-ratio kept-empty)
    (collect-garbage)))
