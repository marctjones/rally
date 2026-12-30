#lang racket/base
;; How Rally has Racket's collector work in a program with windows (layer 0; rally #431, #450). Racket CS only, by Chez Scheme's
;; own parameters; elsewhere it does nothing.
;;
;; Instantiating this module has the collector work as is best while a program starts, until give-back-memory!: start-collector.rkt says how. main.rkt requires
;; this module before all others, since the modules' bodies allocate too.
;;
;;   (give-back-memory!)   collects everything, and gives the system the memory that is then empty. From then on Racket keeps a
;;       quarter of what is in use as empty memory for later, where it keeps as much again: over 100 MB in a small program. It takes
;;       some 50 ms, and up to a second where a large document is open, so the driver calls it when nobody is at the program (host/native/driver/work.rkt).
;;       Racket's own full collections are from then on put off while somebody is (put-off.rkt)
;;   (worth-giving-back?)  whether half as much has been allocated since then as is in use, and 64 MB at least (rally #676). What a large file leaves
;;       behind is then collected, and a small program at rest stays so. The time that goes into collecting follows what is allocated, as Racket's own does
;;   (allocated)           what has been allocated since the program began, in bytes
;;   (full-collection-takes)   about how many ms the next time takes: as long as the last one for what is in use, or 1 ms for each MB before the first
;;
;; What is loaded could be put where no later collection looks at it (Chez Scheme's static generation): some 15 MB less at rest, and a full collection of 1 ms in
;; place of 80. It is not done, since what is dead there goes on holding all that it points to. A queue in use at that moment, a program's own or
;; an async-channel, would then keep everything that ever passes through it.
(require "contract.rkt" "start-collector.rkt" "put-off.rkt" ffi/unsafe/vm)
(provide (contract-out [give-back-memory! (-> void?)]
                       [worth-giving-back? (-> boolean?)]
                       [allocated (-> exact-nonnegative-integer?)]
                       [full-collection-takes (-> (>=/c 0))]))

(define chez? (eq? (system-type 'vm) 'chez-scheme))
(define heap-reserve-ratio (and chez? (vm-primitive 'heap-reserve-ratio)))         ; the empty memory kept, to that in use
(define kept-empty 0.25)

(define (give-back-memory!)
  (end-start!)
  (when chez?
    (heap-reserve-ratio kept-empty)
    (define from (current-inexact-monotonic-milliseconds))
    (collect-garbage)
    (set! took-each (/ (- (current-inexact-monotonic-milliseconds) from) (max 1 (current-memory-use))))
    (all-collected!)
    (set! allocated-then (allocated))))

(define took-each 1e-6)          ; ms for each byte in use
(define allocated-then 0)
(define least-worth (* 64 1024 1024))
(define (full-collection-takes) (if chez? (* took-each (current-memory-use)) 0))
(define (allocated) (current-memory-use 'cumulative))
(define (worth-giving-back?) (and chez? (>= (- (allocated) allocated-then) (max least-worth (quotient (current-memory-use) 2)))))
