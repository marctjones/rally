#lang racket/base
;; Racket's full collection does not come in the middle of a word (layer 0; rally #712). Racket CS only, by Chez Scheme's own parameters; elsewhere, and
;; on a Racket without them, this module does nothing.
;;
;; Racket collects everything whenever memory has grown by a certain amount since it last did. With a large document open that takes half a second, and it comes
;; while somebody types, for that is when memory grows. So while somebody is at the program only what is newer is collected in its place, and the driver
;; takes the full collection in the next pause (host/native/driver/work.rkt).
;;
;;   (all-collected!)        the program has just collected everything: from here on is counted
;;   (put-off-until! ms [typed?])   somebody is at the program, and typed? says that text was typed: until then, in current-inexact-milliseconds, a full collection is put off
;;                           The first call of either begins all this, once the start is over (start-collector.rkt). So it holds too for somebody who types at once, and
;;                           on without a pause
;;   kept-empty              how much empty memory Racket keeps from the first input or full collection on, to what is in use, where it keeps as much again
;;   (full-collection-is)    'far; 'near when three quarters of that growth is reached; 'due when it comes with the next collection, or is put off
;;   (much-came?)            whether what is in use has grown by half, and by 64 MB, all at once and not while somebody typed: the program opened something large
;;
;; The bound: once what is in use has grown by three times what Racket lets it, or what is held by four times, Racket collects everything, whoever is typing.
;; After something large was opened that growth is counted from there on, once, or the first page typed would meet the bound. What is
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
;; 16th and 64th time as Racket does it, with the arguments that Racket gives it. Not one that has a lot in it, though: once a large document was opened, the third
;; holds all of it, and going over that took 0.4 s, as long as a full collection. A collection takes as long as what is in use there, not as what it frees. So while somebody
;; types, those are collected that together hold less than 32 MB, or that are probably garbage for the larger part: of what was there when typing began, or outlived the last such
;; collection, all is taken to be in use, and of what came since a quarter. Going by the size alone, a generation once past 32 MB was never collected again, and garbage piled up in it to
;; the bound (rally #745). While a program works on its own, as when it opens the document, they are all collected, so that it is moved out of the way. What Racket does beside collecting (its hash tables' sizes, finalizers, its
;; log) it does in the collection of what is new, right after. docs/DESIGN.md, section 10, says why this is sound.
;;
;; The collector is the process's, so the first instance of this module serves those of places and other namespaces, as in start-collector.rkt.
(require "start-collector.rkt" ffi/unsafe/vm)
(provide all-collected! put-off-until! full-collection-is much-came? kept-empty)

(define kept-empty 0.25)

(define-values (all-collected! put-off-until! full-collection-is much-came?)
  (let ([primitive (lambda (name) (with-handlers ([exn:fail? (lambda (_) #f)]) (vm-primitive name)))]
        [chez? (eq? (system-type 'vm) 'chez-scheme)])
    (define shared (and chez? ((vm-primitive 'getprop) 'rally-put-off 'procedures #f)))
    (define needed (and chez? (map primitive '(collect collect-request-handler bytes-allocated current-memory-bytes))))
    (cond
      [shared (apply values shared)]
      [(not (and needed (andmap values needed))) (values void void (lambda () 'far) (lambda () #f))]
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
       (define much (* 64 1024 1024))
       (define until 0.0)
       (define at-it 0.0)                              ; when somebody last was
       (define in-a-row 2000.0)                        ; ms: who was at it so lately types or scrolls, and doesn't wait for what the program does
       ;; What each of the three was when typing began or after its last collection, which is taken to be in use still
       (define there (make-vector 4 0))
       (define (there! g) (for ([k (in-range 1 (add1 g))]) (vector-set! there k (in-use k))))
       ;; The oldest generation, from g on down, that is worth collecting while somebody types: with those before it it holds little, or twice as much as is probably in use.
       ;; #f where not even the first is.
       (define (worth-it g)
         (for/fold ([found #f] [all 0] [live 0] #:result found) ([k (in-range 1 (add1 g))])
           (define size (in-use k))
           (define was (min size (vector-ref there k)))
           (define-values (all* live*) (values (+ all size) (+ live was (quotient (- size was) 4))))
           (values (if (or (< all* little) (> all* (* 2 live*))) k found) all* live*)))
       (define times 0)                                ; that the full collection was put off since the last one
       ;; What the bound is counted from: those two, or what there was when somebody was at it first after much came. in-use-last: at the last input
       (define-values (in-use-from held-from in-use-last came?) (values 0 0 0 #f))
       (define (note!)
         (set! in-use-then (in-use)) (set! held-then (held)) (set! times 0)
         (set! in-use-from in-use-then) (set! held-from held-then) (set! in-use-last in-use-then) (set! came? #f)
         (there! 3))
       (define (more-came?) (>= (- (in-use) in-use-last) (max much (quotient in-use-then 2))))
       (define (note-input! typed?)
         (define more? (more-came?))
         (when (and more? (= in-use-from in-use-then)) (set! in-use-from (in-use)) (set! held-from (held)))
         (when more? (there! 3))
         (set! came? (and (not typed?) (or came? more?)))
         (set! in-use-last (in-use)))
       (define (past? now then part) (>= (- now then) (* part 8192 (sqrt then))))
       (define (grown? part) (or (past? (in-use) in-use-then part) (past? (held) held-then part)))
       (define (at-bound?) (or (past? (in-use) in-use-from 3.0) (past? (held) held-from 4.0)))
       ;; Racket leaves out what waits for a finalizer, so it gets there a little before this does
       (define due 0.9)
       ;; Chez Scheme calls this with every other thread stopped. An exception here would end the process, and a Racket thread cannot be switched to.
       (define (collect!)
         (cond
           [(and (< (current-inexact-milliseconds) until) (not (at-bound?)))
            (set! times (add1 times))
            (define wanted (cond [(not (zero? (modulo times 4))) #f] [(or (zero? (modulo times 64)) (past? (held) held-from 2.0)) 3] [(zero? (modulo times 16)) 2] [else 1]))
            (define in-a-row? (and (< (- (current-inexact-milliseconds) at-it) in-a-row) (not (more-came?))))
            (define older (and wanted (if in-a-row? (worth-it wanted) wanted)))
            (when older
              ;; a block that this empties goes back to the system, beyond the reserve that heap-reserve-ratio keeps
              (when release (release older))
              ;; What is moved among the oldest is not collected again before the full collection, and one small thing there holds its whole block, 16 MB beside a large one. So the
              ;; third generation stays the third while it is small. When it is large, as after a document was opened, it is moved, since it would be copied each time
              ;; The same holds for a younger one below the large one that is left alone: what is moved in there and is garbage soon after would pile up
              (define stays?
                (if (= older 3) (< (in-use 3) little) (and in-a-row? (not (eqv? (worth-it (add1 older)) (add1 older))) (< (in-use older) (quotient little 4)))))
              (collect older 1 (if stays? older (add1 older)))
              (there! older)
              (when release (release usually)))
            ;; collect-garbage calls the handler, so for this one it is Racket's. When the program has asked for everything meanwhile, that is what it does
            (collect-request-handler racket-collect!)
            (collect-garbage 'minor)
            (collect-request-handler collect!)]
           [else (let ([full? (grown? due)]) (racket-collect!) (when full? (note!)))]))
       (define procedures
         (list (lambda () (begin!) (note!))
               (lambda (ms [typed? #f]) (begin!) (note-input! typed?) (set! at-it (current-inexact-milliseconds)) (set! until ms))
               (lambda () (cond [(not racket-collect!) 'far] [(grown? due) 'due] [(grown? 0.75) 'near] [else 'far]))
               (lambda () (and racket-collect! (or came? (more-came?))))))
       ((vm-primitive 'putprop) 'rally-put-off 'procedures procedures)
       (apply values procedures)])))
