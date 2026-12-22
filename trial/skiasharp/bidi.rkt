#lang racket/base
;; TRIAL: which way each character runs, by Unicode's bidirectional algorithm, which neither library has. Written for the trial:
;; no explicit embeddings, overrides or isolates (X1 to X8), and no paired brackets (N0).
(require racket/fixnum)
(provide levels simple?)
;; text with nothing in it that runs right to left
(define (simple? s) (for/and ([c (in-string s)]) (char<? c #\u0590)))
(define (class c)
  (define n (char->integer c))
  (define (in? a b) (<= a n b))
  (cond
    [(memq (char-general-category c) '(mn me)) 'NSM]
    [(or (in? #x660 #x669) (in? #x66B #x66C) (= n #x6DD)) 'AN]
    [(or (in? 48 57) (in? #x6F0 #x6F9)) 'EN]
    [(or (in? #x590 #x5FF) (in? #x7C0 #x85F) (in? #xFB1D #xFB4F) (= n #x200F)) 'R]
    [(or (in? #x600 #x7BF) (in? #x860 #x8FF) (in? #xFB50 #xFDFF) (in? #xFE70 #xFEFF)) 'AL]
    [(memv c '(#\+ #\-)) 'ES] [(memv c '(#\, #\. #\: #\/ #\u00A0)) 'CS] [(memv c '(#\# #\$ #\% #\u20AC #\£ #\¥ #\°)) 'ET]
    [(memq (char-general-category c) '(lu ll lt lm lo nl mc)) 'L]
    [else 'ON]))
;; -> the paragraph's level (0 or 1) and an fxvector of a level for each character
(define (levels s direction)
  (define n (string-length s))
  (define cs (for/vector #:length n ([c (in-string s)]) (class c)))
  (define base
    (case direction
      [(ltr) 0] [(rtl) 1]
      [else (or (for/or ([c (in-vector cs)]) (case c [(L) 0] [(R AL) 1] [else #f])) 0)]))
  (define sor (if (= base 1) 'R 'L))
  (define (at i) (if (< -1 i n) (vector-ref cs i) sor))
  (define (set i c) (vector-set! cs i c))
  (for ([i (in-range n)]) (when (eq? (at i) 'NSM) (set i (at (sub1 i)))))                                       ; W1
  (for/fold ([strong sor]) ([i (in-range n)])                                                                   ; W2
    (case (at i) [(L R AL) (at i)] [(EN) (when (eq? strong 'AL) (set i 'AN)) strong] [else strong]))
  (for ([i (in-range n)]) (when (eq? (at i) 'AL) (set i 'R)))                                                   ; W3
  (for ([i (in-range 1 (max 1 (sub1 n)))])                                                                      ; W4
    (define a (at (sub1 i))) (define b (at (add1 i)))
    (case (at i) [(ES) (when (and (eq? a 'EN) (eq? b 'EN)) (set i 'EN))] [(CS) (when (and (eq? a b) (memq a '(EN AN))) (set i a))] [else (void)]))
  (for ([i (in-range n)]) (when (and (eq? (at i) 'ET) (eq? (at (sub1 i)) 'EN)) (set i 'EN)))                    ; W5
  (for ([i (in-range (sub1 n) -1 -1)]) (when (and (eq? (at i) 'ET) (eq? (at (add1 i)) 'EN)) (set i 'EN)))
  (for ([i (in-range n)]) (when (memq (at i) '(ES ET CS)) (set i 'ON)))                                         ; W6
  (for/fold ([strong sor]) ([i (in-range n)])                                                                   ; W7
    (case (at i) [(L R) (at i)] [(EN) (when (eq? strong 'L) (set i 'L)) strong] [else strong]))
  (define (side c) (case c [(L) 'L] [(R EN AN) 'R] [else #f]))
  (let loop ([i 0])                                                                                             ; N1, N2
    (when (< i n)
      (cond
        [(eq? (at i) 'ON)
         (define end (let e ([j i]) (if (and (< j n) (eq? (at j) 'ON)) (e (add1 j)) j)))
         (define a (side (at (sub1 i)))) (define b (side (at end)))
         (for ([j (in-range i end)]) (set j (if (eq? a b) a sor)))
         (loop end)]
        [else (loop (add1 i))])))
  (define out (make-fxvector n))
  (for ([i (in-range n)] [c (in-vector cs)])                                                                    ; I1, I2
    (fxvector-set! out i (if (= base 0) (case c [(R) 1] [(AN EN) 2] [else 0]) (case c [(R) 1] [else 2]))))
  (values base out))
