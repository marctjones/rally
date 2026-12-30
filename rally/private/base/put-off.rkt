#lang racket/base
;; Racket's full collection does not come in the middle of a word (layer 0; rally #712). Racket CS only, by Chez Scheme's own parameters; elsewhere, and
;; on a Racket without them, this module does nothing.
;;
;; Racket collects everything whenever memory has grown by a certain amount since it last did. With a large document open that takes half a second, and it comes
;; while somebody types, for that is when memory grows. So while somebody is at the program only what is newer is collected in its place, and the driver
;; takes the full collection in the next pause (host/native/driver/work.rkt).
;;
;;   (all-collected!)        the program has just collected everything: from here on is counted
;;   (put-off-until! ms)     somebody is at the program: until then, in current-inexact-milliseconds, a full collection is put off
;;                           The first call of either begins all this, once the start is over (start-collector.rkt). So it holds too for somebody who types at once, and
;;                           on without a pause
;;   kept-empty              how much empty memory Racket keeps from the first input or full collection on, to what is in use, where it keeps as much again
;;   (full-collection-is)    'far; 'near when three quarters of that growth is reached; 'due when it comes with the next collection, or is put off
;;
;; The bound: once what is in use has grown by three times what Racket lets it, or what is held by four times, Racket collects everything, whoever is typing. What is
;; held may grow by more, since work of a moment, as when a program saves a large file, takes room that it soon no longer needs. It is kept from growing for
;; good. A large thing takes a block of memory of just its size from the system, and Chez Scheme puts no other as large into that block, only smaller things, or can't once a small thing sits beside it (its segment.c, S_find_segments).
;; So nearly each large thing takes a new one, and a block goes back only when it is wholly empty, Chez Scheme is told to look, and more is empty than it is to keep. So from the first
;; input on it keeps less, what the older collections empty is given back at once, and with held past twice what Racket lets it each of them takes all but the oldest.
;;
;; The rule is Racket's own (rumble/memory.ss, the same in 9.0 to 9.4): what is in use, or what is held, with the empty memory in it, has grown by
;; 8192 times its square root. While somebody is at the program Racket's own handler, which knows only its own count, is not asked at all.
;;
;; What is collected while a full collection is put off. collect-garbage takes only what is new, or everything. What is new alone is not enough: what outlives
;; one collection and is garbage soon after piled up, by 1 MB a letter in a large program. So Chez Scheme's collect is asked for the next three generations, every 4th,
;; 16th and 64th time as Racket does it, with the arguments that Racket gives it. What Racket does beside collecting (its hash tables' sizes, finalizers, its
;; log) it does in the collection of what is new, right after. docs/DESIGN.md, section 10, says why this is sound.
;;
;; The collector is the process's, so the first instance of this module serves those of places and other namespaces, as in start-collector.rkt.
(require "start-collector.rkt" ffi/unsafe/vm)
(provide all-collected! put-off-until! full-collection-is kept-empty)

(define kept-empty 0.25)

(define-values (all-collected! put-off-until! full-collection-is)
  (let ([primitive (lambda (name) (with-handlers ([exn:fail? (lambda (_) #f)]) (vm-primitive name)))]
        [chez? (eq? (system-type 'vm) 'chez-scheme)])
    (define shared (and chez? ((vm-primitive 'getprop) 'rally-put-off 'procedures #f)))
    (define needed (and chez? (map primitive '(collect collect-request-handler bytes-allocated current-memory-bytes))))
    (cond
      [shared (apply values shared)]
      [(not (and needed (andmap values needed))) (values void void (lambda () 'far))]
      [else
       (define-values (collect collect-request-handler in-use held) (apply values needed))
       (define racket-collect! #f)                     ; Racket's handler, once this has begun
       (define (begin!)
         (unless racket-collect!
           (note!)
           (when reserve (reserve kept-empty))
           (once-started! (lambda (handler) (set! racket-collect! handler) collect!))))
       (define-values (in-use-then held-then) (values 0 0))
       (define release (primitive 'release-minimum-generation))
       (define reserve (primitive 'heap-reserve-ratio))
       (define usually (and release (release)))
       (define little (* 32 1024 1024))
       (define until 0.0)
       (define times 0)                                ; that the full collection was put off since the last one
       (define (note!) (set! in-use-then (in-use)) (set! held-then (held)) (set! times 0))
       (define (past? now then part) (>= (- now then) (* part 8192 (sqrt then))))
       (define (grown? part [part-held part])
         (or (past? (in-use) in-use-then part) (past? (held) held-then part-held)))
       ;; Racket leaves out what waits for a finalizer, so it gets there a little before this does
       (define due 0.9)
       ;; Chez Scheme calls this with every other thread stopped. An exception here would end the process, and a Racket thread cannot be switched to.
       (define (collect!)
         (cond
           [(and (< (current-inexact-milliseconds) until) (not (grown? 3.0 4.0)))
            (set! times (add1 times))
            (define older (cond [(not (zero? (modulo times 4))) #f] [(or (zero? (modulo times 64)) (past? (held) held-then 2.0)) 3] [(zero? (modulo times 16)) 2] [else 1]))
            (when older
              ;; a block that this empties goes back to the system, beyond the reserve that heap-reserve-ratio keeps
              (when release (release older))
              ;; What is moved among the oldest is not collected again before the full collection, and one small thing there holds its whole block, 16 MB beside a large one. So the
              ;; third generation stays the third while it is small. When it is large, as after a document was opened, it is moved, since it would be copied each time
              (collect older 1 (if (and (= older 3) (< (in-use 3) little)) older (add1 older)))
              (when release (release usually)))
            ;; collect-garbage calls the handler, so for this one it is Racket's. When the program has asked for everything meanwhile, that is what it does
            (collect-request-handler racket-collect!)
            (collect-garbage 'minor)
            (collect-request-handler collect!)]
           [else (let ([full? (grown? due)]) (racket-collect!) (when full? (note!)))]))
       (define procedures
         (list (lambda () (begin!) (note!))
               (lambda (ms) (begin!) (set! until ms))
               (lambda () (cond [(not racket-collect!) 'far] [(grown? due) 'due] [(grown? 0.75) 'near] [else 'far]))))
       ((vm-primitive 'putprop) 'rally-put-off 'procedures procedures)
       (apply values procedures)])))
