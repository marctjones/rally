#lang racket/base
;; The lines that a flow takes over from the one before it (text-flow/carried.rkt, rally #735) are those that it would lay out itself: rich texts, their edits and
;; decorations drawn by lot, and every line compared with the same text laid out afresh.
(require rackunit racket/list "random-text.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/mechanisms/text-flow.rkt"
         "../rally/private/tree/text-decoration.rkt" (only-in "../rally/private/mechanisms/text-flow/flow.rkt" piece? piece-first? piece-layout piece-segs piece-paints piece-look piece-shift piece-prefix
                                                              piece-wrap-prefix piece-prefix-x piece-spots piece-prefix-style piece-tabs piece-box piece-neighbour? piece-reached
                                                              block-start block-end block-next block-joined? block-rows flow-row-piece text-flow-pieces text-row? frame-left frame-right
                                                              frame-lines frame-ground frame-above? frame-below? row-look-style row-look-gutter))
(module+ test
  (define (piece-said p)
    (define b (piece-box p))
    (list (block-start p) (block-end p) (block-next p) (and (block-joined? p) #t) (piece-first? p) (piece-layout p) (piece-segs p) (piece-paints p) (row-look-style (piece-look p)) (row-look-gutter (piece-look p))
          (piece-shift p) (piece-prefix p) (piece-wrap-prefix p) (piece-prefix-x p) (piece-spots p) (piece-prefix-style p) (piece-tabs p) (and (piece-neighbour? p) #t) (piece-reached p)
          (and b (list (frame-left b) (frame-right b) (frame-lines b) (frame-ground b) (frame-above? b) (frame-below? b)))))
  ;; a row without its piece, which holds it
  (define (row-said r) (if (text-row? r) (cons (piece-said (flow-row-piece r)) (cddr (vector->list (struct->vector r)))) (list (flow-row-start r) (flow-row-end r) (flow-row-height r))))
  (define (lines f) (map row-said (rows f)))
  (define (held f) (for/hasheq ([p (in-hash-values (text-flow-pieces f))] #:when (piece? p)) (values p #t)))
  (define (some-view f d) (for ([_ (random 4)]) (let loop ([r (flow-row-at f (random (add1 (rope-length (rich-text-rope d)))))] [n (random 12)]) (when (and r (> n 0)) (loop (flow-row-after f r) (sub1 n))))))
  (define seeds (string->number (or (getenv "SEEDS") "250")))
  (define first-seed (string->number (or (getenv "SEED") "0")))
  (test-case "lines taken over are as they would be laid out"
    (define kept 0)
    (for ([seed (in-range first-seed (+ first-seed seeds))])
      (random-seed seed)
      (define cache (make-flow-cache))       ; one, so that the same letters have the very same layout
      (define larger? (= 0 (random 2))) (define width (list-ref '(200 90 #f) (random 3)))
      (let loop ([step 0] [d (doc (some-text))] [sets (list (random-decorations 40))] [before #f] [c #f])
        (define sources (map (lambda (s) (decoration-set-filter s (lambda (x) (<= (decoration-to x) (rope-length (rich-text-rope d)))))) sets))
        (define numbered (if (even? seed) sources (append sources (list (line-number-source)))))
        (define (flow after) (flow-of d numbered #:width width #:larger-space? larger? #:cache cache #:after after))
        (define f (flow (and before (cons before (or c (changes-between (text-flow-text before) (rich-text-rope d)))))))
        (define old (if before (held before) (hasheq)))
        (when (= 0 (random 2)) (some-view f d))
        (define g (flow #f))
        (define-values (as bs) (values (lines f) (lines g)))
        (check-equal? (length as) (length bs) (format "seed ~a, step ~a" seed step))
        (define differs (for/first ([a (in-list as)] [b (in-list bs)] #:unless (equal? a b)) (list a b)))
        (check-false differs (format "seed ~a, step ~a" seed step))
        (set! kept (+ kept (for/sum ([p (in-hash-keys (held f))]) (if (hash-ref old p #f) 1 0))))
        ;; the next one comes after a flow of which only some lines were asked for
        (define seen (flow #f))
        (some-view seen d)
        (when (< step 12)
          (define-values (d* said) (if (= 0 (random 4)) (values d #f) (random-edit d)))
          (define way (or said (changes-between (rich-text-rope d) (rich-text-rope d*))))
          (define n (rope-length (rich-text-rope d*)))
          ;; an edit moves them, a program gives them anew, with as much in them or something else, and one more comes and goes
          (define moved (for/list ([s (in-list sources)]) (decoration-set-map s way)))
          (define sets* (case (random 5) [(0) (list (random-decorations n))] [(1) (map (lambda (s) (decoration-set (decoration-set->list s))) moved)]
                          [(2) (if (null? (cdr moved)) (append moved (list (random-decorations n))) (list (car moved)))] [else moved]))
          (loop (add1 step) d* sets* (if (= 0 (random 3)) seen f) (and (= 0 (random 2)) said)))))
    (check-true (> kept 1000) (format "~a lines were kept" kept)))
  (test-case "a letter leaves all lines but its own and those beside it, and new decorations that say the same leave all"
    (define d (doc (apply string-append (for/list ([i 40]) (format "Line ~a of the text\n" i)))))
    (define marks (decoration-set (for/list ([i 40]) (style-range (* i 19) (+ 4 (* i 19)) 'link))))
    (define f (flow-of d (list marks) #:cache (make-flow-cache)))
    (void (rows f))
    (define c (changes-single (rope-length (rich-text-rope d)) 200 200 "x"))
    (define d* (rich-text (changes-apply c (rich-text-rope d)) (property-set-map (rich-text-properties d) c)))
    (define marks* (decoration-set-map marks c))
    (define g (flow-of d* (list marks*) #:after (cons f c)))
    (void (rows g))
    (define (same a b) (define old (held a)) (for/sum ([p (in-hash-keys (held b))]) (if (hash-ref old p #f) 1 0)))
    ;; those above are the very ones, those below moved
    (check-true (<= 8 (same f g) 10))
    (define h (flow-of d* (list (decoration-set (decoration-set->list marks*))) #:after (cons g (changes-empty (rope-length (rich-text-rope d*))))))
    (void (rows h))
    (check-equal? (same g h) 41)
    ;; and one mark less is one line and its neighbours
    (define i (flow-of d* (list (decoration-set (cdr (decoration-set->list marks*)))) #:after (cons h (changes-empty (rope-length (rich-text-rope d*))))))
    (void (rows i))
    (check-equal? (same h i) 39)))
