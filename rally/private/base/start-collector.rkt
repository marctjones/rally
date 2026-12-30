#lang racket/base
;; How Racket's collector works while a program starts (layer 0; rally #681, #431). Racket CS only, by Chez Scheme's own parameters; elsewhere this
;; module does nothing.
;;
;; Instantiating this module changes the collector, until end-start! or a limit below. Nearly all that a program allocates for good while it starts
;; is its code, which stays. Racket as it is copies that again and again: every 8 MB it collects, each fourth time also what is a little older, and
;; everything whenever the memory in use has grown by half. In a program of 1,300 modules that was nearly half of its start. Here only what is new is
;; collected, every 32 MB, so nothing is copied twice, and what is copied is as much as the program is large and no more.
;;
;; The earlier this module runs, the more is saved: a program's modules are all read before the first of them runs. rally/startup says how a program has it
;; run before they are read. So it requires next to nothing. main.rkt requires it before all others (by memory.rkt), for a program that does nothing about it.
;;
;;   (end-start!)   the collector as it was. The driver calls it once the first window has been left alone (memory.rkt)
;;   (once-started! make)   from the end of the start on, or from now on when it is over, the collect request handler is (make racket's), with Racket's own (put-off.rkt)
;;
;; The collector is the process's, and a process starts once. But a place or another namespace has an instance of this module of its own, so the first one leaves
;; its procedures where the others find them, and they change nothing (#685). Each with a handler of its own would put another's back that is over.
;;
;; To collect nothing at all while a program starts is no faster in a small one, since memory that is new to the process costs as much as the copying, and
;; ruinous in a large one: the table behind eq-hash-code grows only when something is collected, by one step (Racket's rumble/hash-code.ss and memory.ss), and a start of
;; 4 s took 21.
(require ffi/unsafe/vm)
(provide end-start! once-started!)

(define between (* 32 1024 1024))        ; what is allocated between two collections
;; A program that opens no window, or is never left alone, has the usual collector again after this many, or once this much is in use: old garbage waits until then
(define most-collections 128)
(define most-in-use (* 512 1024 1024))

(define-values (end-start! once-started!)
  (cond
    [(not (eq? (system-type 'vm) 'chez-scheme)) (values void void)]
    [((vm-primitive 'getprop) 'rally-start-collector 'procedures #f) => (lambda (them) (apply values them))]
    [else
     (define collect-trip-bytes (vm-primitive 'collect-trip-bytes))
     (define collect-request-handler (vm-primitive 'collect-request-handler))
     (define bytes-allocated (vm-primitive 'bytes-allocated))
     (define usual-between (collect-trip-bytes))
     (define usual-collect! (collect-request-handler))
     (define after usual-collect!)            ; the handler from the end of the start on
     (define left most-collections)
     (define (end!)
       (when left
         (set! left #f)
         (when (= (collect-trip-bytes) between) (collect-trip-bytes usual-between))   ; Racket sets it when a place starts or ends
         (collect-request-handler after)))
     (define (once-started! make)
       (set! after (make usual-collect!))
       (unless left (collect-request-handler after)))
     ;; Chez Scheme calls this with every other thread stopped. Racket's own handler decides by itself how much to collect, unless collect-garbage has said
     ;; it, which then calls the handler: so that is what happens here, with Racket's own in its place meanwhile. An exception here ends the process
     ;; ("cannot return to the collect-request-handler"). A collection can come in the middle of end!, and then left is #f.
     (define (collect-new!)
       (cond [(not left) (after)]
             [(or (zero? left) (> (bytes-allocated) most-in-use)) (end!) (after)]
             [else (set! left (sub1 left))
                   (collect-request-handler usual-collect!)
                   (collect-garbage 'minor)
                   (collect-request-handler collect-new!)]))
     (collect-trip-bytes between)
     (collect-request-handler collect-new!)
     ((vm-primitive 'putprop) 'rally-start-collector 'procedures (list end! once-started!))
     (values end! once-started!)]))
