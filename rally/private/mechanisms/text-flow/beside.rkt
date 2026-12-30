#lang racket/base
;; What stands beside a text and takes room from its rows (rally #537; docs/DESIGN.md section 11, C2b): which boxes reach into a piece of a line, and how wide the text is there.
;;
;; A box belongs to a paragraph, and is so far below its first line. What it takes is a `taken`: how far below the top of a piece it begins and ends, and from where to where across. The
;; pieces hand it on: each says what is left for the next one (piece-leaves). So what reaches a piece follows from the pieces from a paragraph on that nothing reaches from above, and those
;; are the first in the text whose box could go so far.
;;
;;   (make-floats all #:most #f #:starts-page? #f #:key #f)   all: floats (flow.rkt), in the order of the text. most: how high a box is at the most, a page's room, or #f.
;;                                    starts-page?: whether a page is started at the start of a line, whatever is above, so that no box goes on there. key: what these two go by, compared with equal?
;;   (floats-afresh fl)               the same with nothing worked out
;;   (taken-into f start piece-at walk-start)   what reaches from above into the piece that starts there
;;   (taken-by-own f start over)      what the boxes of the paragraph that starts there take, its first line being so far below the piece's top
;;   (taken-after l high)             what of l goes on below a piece so high, as from there
;;   (free-beside l y high from to)   the widest stretch of from..to that nothing takes between y and high below it, as (cons from to), or #f where that is too narrow
;;   (taken-end l y high)             the first place below y at which something ends that reaches between y and high below it
;;   (floats-room-at fl)              for comparing two texts: each that takes room, as (cons its paragraph's start, what of it changes the rows)
(require racket/list "../../tree/floating.rkt" "flow.rkt" "tables.rkt")
(provide make-floats floats-afresh floats-wide taken-into taken-by-own taken-after free-beside taken-end floats-room-at)

;; An inch: less is no room for words. A text that is narrower than that itself has none beside anything.
(define least-room 72)
;; How much further than it is high a box is taken to reach when it is asked whether it ends before the next one's paragraph: more than the space above a paragraph
(define over-reach 200)

(define (make-floats all #:most [most #f] #:starts-page? [starts-page? #f] #:key [key #f])
  (define wraps (for/vector ([fl (in-list all)] #:when (floating-takes-room? (float-what fl))) fl))
  (floats all wraps (for/fold ([m 0]) ([fl (in-vector wraps)]) (max m (reach fl))) most starts-page? key (make-hasheqv) (box #f)))
(define (floats-afresh fl) (and fl (struct-copy floats fl [memo (make-hasheqv)] [plain (box #f)])))
;; For rows that are as long as their lines nothing makes room.
(define (floats-wide fl) (and fl (struct-copy floats fl [wraps (vector)])))
(define (reach fl) (+ over-reach (max 0 (+ (float-y fl) (float-h fl) (floating-apart (float-what fl))))))
(define (floats-room-at fl)
  (if fl
      (for/list ([w (in-vector (floats-wraps fl))])
        (cons (float-from w) (list (floating-stands (float-what w)) (float-x w) (float-y w) (float-w w) (float-h w) (floating-apart (float-what w)))))
      '()))

;; ---- what is taken ---------------------------------------------------------------------------------

(define (exact-down v) (inexact->exact (floor v)))
(define (exact-up v) (inexact->exact (ceiling v)))
(define (taken-by-own f start over)
  (define fl (text-flow-floats f))
  (define wraps (floats-wraps fl))
  (define at (exact-up over))
  (let loop ([i (first-from wraps start)])
    (define w (and i (< i (vector-length wraps)) (vector-ref wraps i)))
    (cond
      [(not (and w (= (float-from w) start))) '()]
      [else
       (define apart (floating-apart (float-what w)))
       (define-values (top bottom) (values (exact-down (- (float-y w) apart)) (exact-up (+ (float-y w) (float-h w) apart))))
       (define most (floats-most fl))
       (define-values (left right) (values (exact-down (- (float-x w) apart)) (exact-up (+ (float-x w) (float-w w) apart))))
       (define width (flow-width-at f start))
       (define none? (or (eq? (floating-stands (float-what w)) 'between) (not (free-beside (list (taken 0 1 left right)) 0 1 0 width))))
       ;; on a page the row below one that has no rows beside it is to be there too
       (define end (if most (min bottom (exact-down (if none? (max (/ most 2) (- most (* 3 (text-flow-spacing f) (base-height f)))) most))) bottom))
       (define rest (loop (add1 i)))
       (if (<= end 0) rest
           (cons (if none? (taken (+ at top) (+ at end) -inf.0 +inf.0) (taken (+ at top) (+ at end) left right)) rest))])))
(define (taken-after l high)
  (for/list ([t (in-list l)] #:when (> (taken-bottom t) high)) (taken (- (taken-top t) high) (- (taken-bottom t) high) (taken-left t) (taken-right t))))
(define (reaching l y high) (filter (lambda (t) (and (< (taken-top t) (+ y high)) (> (taken-bottom t) y))) l))
(define (free-beside l y high from to)
  (define here (sort (filter (lambda (t) (and (< (taken-left t) to) (> (taken-right t) from))) (reaching l y high)) < #:key taken-left))
  (cond
    [(null? here) (cons from to)]
    [else
     (define-values (best at)
       (for/fold ([best #f] [at from]) ([t (in-list here)])
         (values (wider best at (taken-left t)) (max at (taken-right t)))))
     (define found (wider best at to))
     (and (>= (- (cdr found) (car found)) (min least-room (- to from))) found)]))
(define (wider best a b) (if (or (not best) (> (- b a) (- (cdr best) (car best)))) (cons a b) best))
(define (taken-end l y high) (for/fold ([end +inf.0]) ([t (in-list (reaching l y high))]) (min end (taken-bottom t))))

;; ---- from piece to piece ---------------------------------------------------------------------------

;; The first of the boxes whose paragraph starts at a place or after it, or how many there are
(define (first-from wraps start)
  (let find ([lo 0] [hi (vector-length wraps)])
    (cond [(= lo hi) lo]
          [else (define mid (quotient (+ lo hi) 2)) (if (< (float-from (vector-ref wraps mid)) start) (find (add1 mid) hi) (find lo mid))])))

(define (taken-into f start piece-at walk-start)
  (define fl (text-flow-floats f))
  (define wraps (floats-wraps fl))
  (define memo (floats-memo fl))
  (define (from i) (float-from (vector-ref wraps i)))
  ;; not in a table, where no box takes room, nor in a paragraph that a fold hides
  (define (counts? i) (and (= (walk-start f (from i)) (from i)) (not (table-over f (from i)))))
  (define (before i) (let ([j (sub1 i)]) (cond [(< j 0) #f] [(counts? j) j] [else (before j)])))
  (define (from-on i) (cond [(= i (vector-length wraps)) #f] [(counts? i) i] [else (from-on (add1 i))]))
  ;; the box before the i-th one whose rows could go on into that one's paragraph, or #f
  (define (above i)
    (let loop ([k i] [high 0])
      (define j (before k))
      (define high* (and j (+ high (plain-high f (from j) (from k) (- (floats-reach fl) high) piece-at))))
      (cond [(or (not j) (>= high* (floats-reach fl))) #f]
            [(< high* (reach (vector-ref wraps j))) j]
            [else (loop j high*)])))
  (define (work-out)
    (define nearest (before (first-from wraps start)))
    (cond
      [(not nearest) '()]
      [else
       (define first-one
         (let back ([i nearest])
           (cond [(hash-ref memo (from i) #f) (from i)]
                 [(above i) => back]
                 [else (hash-set! memo (from i) '()) (from i)])))
       (let on ([s first-one])
         (define p (and (< s start) (piece-at f s)))
         (define next (and p (block-next p)))
         (define leaves (if (piece? p) (piece-leaves p) '()))
         (cond
           [(not p) (hash-ref memo start '())]
           [(not next) '()]
           [(null? leaves)
            (define i (from-on (first-from wraps next)))
            (cond [(and i (< (from i) start)) (hash-ref! memo (from i) '()) (on (from i))] [else '()])]
           [else (hash-ref! memo next leaves) (on next)]))]))
  (cond
    [(= 0 (vector-length wraps)) '()]
    [(hash-ref memo start #f)]
    [else (define l (work-out)) (hash-set! memo start l) l]))

;; How high the text from a to b is without any box, or as much of that as shows that it is `most`
(define (plain-high f a b most piece-at)
  (define kept (floats-plain (text-flow-floats f)))
  (define plain (or (unbox kept) (let ([g (struct-copy text-flow f [floats #f] [carry #f] [pieces (make-hasheqv)] [starts (make-hasheqv)] [line (box #f)])]) (set-box! kept g) g)))
  (let loop ([s a] [high 0])
    (cond
      [(or (>= s b) (>= high most)) high]
      [else
       (define p (piece-at plain s))
       ;; a table is taken for none: it is laid out for this only where it shows
       (define more (if (piece? p) (for/sum ([r (in-vector (block-rows p))]) (text-row-full-height r)) 0))
       (if (block-next p) (loop (block-next p) (+ high more)) (+ high more))])))
