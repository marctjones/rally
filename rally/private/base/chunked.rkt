#lang racket/base
;; An immutable sequence that is read by position and changed in the middle, for lists of a hundred thousand and more.
;;
;;   (list->chunked xs)  (vector->chunked v)  (chunked->list c)
;;   (chunked-count c)  (chunked-ref c i)  (chunked-set c i x)
;;   (chunked-slice c from to) -> vector
;;   (chunked-splice c at n new) -> chunked      new, a vector, in place of the n at at
;;
;; Vectors of at most `most` one after another, and where each starts. A change copies the one or two it falls in and the two short vectors
;; that hold them: about 10 us in 100,000.
;;
;; Not Racket's treelist, whose take and drop can give a broken one (Racket 9.3; rally #680): where a node with sizes is under one without, they
;; take the whole position from the sizes, and not what is left of it there. What reads the result then reads past the end of a vector, in unsafe
;; code. A branch of 99 rows closed and opened at one place after another comes to that in some 50 rounds.
(require racket/fixnum racket/vector)
(provide chunked? list->chunked vector->chunked chunked->list chunked-count chunked-ref chunked-set chunked-slice chunked-splice)

(define most 512)
(define least 128)         ; one that a change leaves shorter is joined to the next
(struct chunked (parts starts count) #:authentic)   ; parts: a vector of vectors, none empty; starts: an fxvector

(define (from-parts parts)
  (define starts (make-fxvector (vector-length parts)))
  (define count (for/fold ([at 0]) ([p (in-vector parts)] [i (in-naturals)]) (fxvector-set! starts i at) (+ at (vector-length p))))
  (chunked parts starts count))
;; Vectors of nearly equal lengths, none over most
(define (cut v)
  (define n (vector-length v))
  (define k (quotient (+ n most -1) most))
  (for/vector #:length k ([i (in-range k)]) (vector-copy v (quotient (* i n) k) (quotient (* (add1 i) n) k))))
(define (vector->chunked v) (from-parts (cut v)))
(define (list->chunked xs) (vector->chunked (list->vector xs)))
(define (chunked->list c) (for*/list ([p (in-vector (chunked-parts c))] [x (in-vector p)]) x))

(define (check who c from to)
  (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to) (<= from to (chunked-count c)))
    (raise-arguments-error who "out of range" "from" from "to" to "count" (chunked-count c))))
;; The part that i is in; the last for the end of all
(define (part-of c i)
  (define starts (chunked-starts c))
  (let loop ([lo 0] [hi (sub1 (fxvector-length starts))])
    (cond [(>= lo hi) lo]
          [else (define mid (quotient (+ lo hi 1) 2))
                (if (<= (fxvector-ref starts mid) i) (loop mid hi) (loop lo (sub1 mid)))])))
(define (chunked-ref c i)
  (check 'chunked-ref c i (add1 i))
  (define p (part-of c i))
  (vector-ref (vector-ref (chunked-parts c) p) (- i (fxvector-ref (chunked-starts c) p))))
(define (chunked-set c i x)
  (check 'chunked-set c i (add1 i))
  (define p (part-of c i))
  (define part (vector-copy (vector-ref (chunked-parts c) p)))
  (vector-set! part (- i (fxvector-ref (chunked-starts c) p)) x)
  (define parts (vector-copy (chunked-parts c)))
  (vector-set! parts p part)
  (chunked parts (chunked-starts c) (chunked-count c)))
(define (chunked-slice c from to)
  (check 'chunked-slice c from to)
  (define out (make-vector (- to from) #f))
  (let loop ([p (if (= from to) 0 (part-of c from))] [at from])
    (when (< at to)
      (define part (vector-ref (chunked-parts c) p)) (define start (fxvector-ref (chunked-starts c) p))
      (define end (min to (+ start (vector-length part))))
      (vector-copy! out (- at from) part (- at start) (- end start))
      (loop (add1 p) end)))
  out)
(define (chunked-splice c at n new)
  (check 'chunked-splice c at (+ at n))
  (define parts (chunked-parts c))
  (define starts (chunked-starts c))
  (cond
    [(zero? (chunked-count c)) (vector->chunked new)]
    [else
     (define a (part-of c at))
     (define b (max a (part-of c (max at (+ at n -1)))))                ; the last part that something is taken from
     (define tail-start (fxvector-ref starts b)) (define tail (vector-ref parts b))
     (define middle (vector-append (vector-copy (vector-ref parts a) 0 (- at (fxvector-ref starts a))) new (vector-copy tail (- (+ at n) tail-start))))
     (define count (vector-length parts))
     ;; a short one takes its neighbour in
     (define-values (from to joined)
       (cond [(or (>= (vector-length middle) least) (= 1 (- count (- b a)))) (values a (add1 b) middle)]
             [(< (add1 b) count) (values a (+ b 2) (vector-append middle (vector-ref parts (add1 b))))]
             [else (values (sub1 a) (add1 b) (vector-append (vector-ref parts (sub1 a)) middle))]))
     (from-parts (vector-append (vector-copy parts 0 from) (cut joined) (vector-copy parts to)))]))

(module+ test
  (require rackunit racket/list)
  (define r (make-pseudo-random-generator))
  (define (any n) (random n r))
  (parameterize ([current-pseudo-random-generator r]) (random-seed 449))
  (for ([size '(0 1 500 513 3000)])
    (for/fold ([c (list->chunked (range size))] [l (range size)]) ([i 400])
      (define n (any (add1 (min (length l) (if (zero? (any 20)) 2000 40)))))
      (define at (any (add1 (- (length l) n))))
      (define new (for/list ([j (any (if (zero? (any 20)) 2000 40))]) (cons i j)))
      (define c* (chunked-splice c at n (list->vector new)))
      (define l* (append (take l at) new (drop l (+ at n))))
      (check-equal? (chunked->list c*) l*)
      (check-equal? (chunked-count c*) (length l*))
      (check-equal? (chunked->list c) l "the one before is as it was")
      (check-true (for/and ([p (in-vector (chunked-parts c*))]) (<= 1 (vector-length p) most)))
      (check-true (<= (vector-length (chunked-parts c*)) (+ 1 (quotient (length l*) 60))) "no heap of short ones")
      (unless (null? l*)
        (define k (any (length l*))) (define to (+ k (any (- (length l*) k))))
        (check-equal? (chunked-ref c* k) (list-ref l* k))
        (check-equal? (vector->list (chunked-slice c* k to)) (take (drop l* k) (- to k)))
        (check-equal? (chunked->list (chunked-set c* k 'x)) (append (take l* k) '(x) (drop l* (add1 k)))))
      (values c* l*)))
  (check-exn exn:fail? (lambda () (chunked-ref (list->chunked '(1)) 1)))
  (check-exn exn:fail? (lambda () (chunked-splice (list->chunked '(1)) 1 1 (vector))))
  ;; what breaks a treelist
  (define n 100000)
  (define whole
    (for/fold ([c (list->chunked (range n))]) ([i 300])
      (define at (add1 (* 100 (modulo (* 37 i) 1000))))
      (define out (chunked-slice c at (+ at 99)))
      (chunked-splice (chunked-splice c at 99 (vector)) at 0 out)))
  (check-equal? (chunked->list whole) (range n)))
