#lang racket/base
;; Places for the parts of a diagram (layer 2; docs/DESIGN.md section 11, "Diagrams"; rally #642). Pure: sizes and lines in, places out,
;; the same on every system and every time.
;;
;;   (lay-out-graph sizes edges #:flow 'down #:part-gap 28 #:layer-gap 52) -> (values places bends)
;;       sizes    a vector of (cons w h), one for each part
;;       edges    a vector of (cons from to), indices of parts; several between the same two, circles and a part to itself are fine
;;       flow     the way that lines go: 'down 'right 'up 'left
;;       places   a vector of (cons x y), each part's top left corner; the whole begins at 0, 0
;;       bends    a vector with a list of (cons x y) for each line: the points that it goes through between its two parts, in its own order,
;;                so that it goes round the parts between them
;;
;; Layers, as by Sugiyama, Tagawa and Toda: lines that close a circle are turned round; each part goes a layer after the last that leads
;; to it; a line that passes a layer has a stand-in there. The layers are ordered by the mean place of what each part is joined to, over
;; and over, keeping the order with the fewest crossings. Then each layer is moved, in that order, as near as its parts can come
;; to the middle of what they are joined to, which is an isotonic regression.
;; What is not joined is laid out by itself, and the pieces stand beside each other in lines.
(require "../base/contract.rkt" racket/list racket/math)
(define flow/c (or/c 'down 'right 'up 'left))
(provide flow/c
         (contract-out
          [lay-out-graph (->* ((vectorof (cons/c (>=/c 0) (>=/c 0))) (vectorof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))
                              (#:flow flow/c #:part-gap (>=/c 0) #:layer-gap (>=/c 0))
                              (values vector? vector?))]))

(define rounds 12)        ; how often the order of the layers is tried at the most
(define settle-rounds 6)  ; how often the places in them are
;; fewer in a graph so large that a window would stand still for it
(define (rounds-for most nodes) (max 2 (min most (quotient (* most 5000) (max 1 nodes)))))

(define (lay-out-graph sizes edges #:flow [flow 'down] #:part-gap [part-gap 28] #:layer-gap [layer-gap 52])
  (define n (vector-length sizes))
  (define sideways? (memq flow '(right left)))
  ;; in here every diagram flows down: `across` a layer and `along` the flow
  (define (across-of i) (let ([s (vector-ref sizes i)]) (exact->inexact (if sideways? (cdr s) (car s)))))
  (define (along-of i) (let ([s (vector-ref sizes i)]) (exact->inexact (if sideways? (car s) (cdr s)))))
  (define places (make-vector n (cons 0.0 0.0)))                       ; (cons across along) until the end
  (define bends (make-vector (vector-length edges) '()))
  (define pieces
    (for/list ([members (in-list (joined-pieces n edges))])
      (lay-out-piece (car members) (cdr members) edges across-of along-of part-gap layer-gap)))
  ;; the pieces beside each other, a new line where they would get much wider than high
  (define gap (* 2 part-gap))
  (define widest (apply max 0.0 (map piece-width pieces)))
  (define area (for/sum ([p (in-list pieces)]) (* (+ gap (piece-width p)) (+ gap (piece-height p)))))
  (define room (max widest (* 1.3 (sqrt area))))
  (define-values (total-w total-h)
    (for/fold ([x 0.0] [y 0.0] [line-h 0.0] [w 0.0] #:result (values w (+ y line-h))) ([p (in-list pieces)])
      (define next? (and (> x 0) (> (+ x (piece-width p)) room)))
      (define-values (px py) (if next? (values 0.0 (+ y line-h gap)) (values x y)))
      (define (moved at) (cons (+ px (car at)) (+ py (cdr at))))
      (for ([(i at) (in-hash (piece-places p))]) (vector-set! places i (moved at)))
      (for ([(e points) (in-hash (piece-bends p))]) (vector-set! bends e (map moved points)))
      (values (+ px (piece-width p) gap) py (if next? (piece-height p) (max line-h (piece-height p))) (max w (+ px (piece-width p))))))
  ;; from down to the way that was asked
  (define (turned a l len)                                            ; len: how long the thing is along the flow
    (define l* (if (memq flow '(up left)) (- total-h l len) l))
    (define-values (x y) (if sideways? (values l* a) (values a l*)))
    (cons (exact-round x) (exact-round y)))
  (values (for/vector #:length n ([at (in-vector places)] [i (in-naturals)]) (turned (car at) (cdr at) (along-of i)))
          (for/vector #:length (vector-length edges) ([points (in-vector bends)]) (for/list ([p (in-list points)]) (turned (car p) (cdr p) 0.0)))))

;; The parts that hang together and the lines between them, each (cons parts edge-indices), in the order the parts were given
(define (joined-pieces n edges)
  (define leader (build-vector n values))
  (define (find i) (let ([p (vector-ref leader i)]) (if (= p i) i (let ([r (find p)]) (vector-set! leader i r) r))))
  (for ([e (in-vector edges)])
    (define-values (a b) (values (find (car e)) (find (cdr e))))
    (unless (= a b) (vector-set! leader (max a b) (min a b))))
  (define members (make-hasheqv))
  (for ([i (in-range (sub1 n) -1 -1)]) (hash-update! members (find i) (lambda (l) (cons i l)) '()))
  (define lines (make-hasheqv))
  (for ([k (in-range (sub1 (vector-length edges)) -1 -1)])
    (hash-update! lines (find (car (vector-ref edges k))) (lambda (l) (cons k l)) '()))
  (for/list ([i (in-range n)] #:when (= (find i) i)) (cons (hash-ref members i) (hash-ref lines i '()))))

;; places: part -> (cons across along); bends: edge -> points
(struct piece (width height places bends))

(define (lay-out-piece parts edge-ids edges across-of along-of part-gap layer-gap)
  (define count (length parts))
  (define part (list->vector parts))
  (define index (for/hasheqv ([p (in-list parts)] [i (in-naturals)]) (values p i)))
  ;; the lines, without those from a part to itself, each (vector from to edge-id turned?)
  (define given
    (for*/list ([k (in-list edge-ids)] [e (in-value (vector-ref edges k))] #:unless (= (car e) (cdr e)))
      (vector (hash-ref index (car e)) (hash-ref index (cdr e)) k #f)))
  (define lines (without-circles count given))
  (define rank (ranks count lines))
  (define layers-n (add1 (for/fold ([m 0]) ([r (in-vector rank)]) (max m r))))

  ;; ---- nodes: the parts, then the stand-ins of the lines that pass a layer
  (define chains                                                       ; (cons line (listof node)), its ends among them
    (let ([next count])
      (for/list ([l (in-list lines)])
        (define-values (a b) (values (vector-ref l 0) (vector-ref l 1)))
        (cons l (append (list a)
                        (for/list ([_ (in-range (add1 (vector-ref rank a)) (vector-ref rank b))]) (begin0 next (set! next (add1 next))))
                        (list b))))))
  (define all (+ count (for/sum ([c (in-list chains)]) (- (length (cdr c)) 2))))
  (define layer-of (make-vector all 0))
  (define before (make-vector all '())) (define after (make-vector all '()))     ; (cons node weight)
  (for ([i (in-range count)]) (vector-set! layer-of i (vector-ref rank i)))
  (define (stand-in? v) (>= v count))
  (for ([c (in-list chains)])
    (define nodes (cdr c))
    (for ([a (in-list nodes)] [b (in-list (cdr nodes))])
      (when (stand-in? b) (vector-set! layer-of b (add1 (vector-ref layer-of a))))
      ;; a long line is kept straight before a short one is
      (define weight (cond [(and (stand-in? a) (stand-in? b)) 8.0] [(or (stand-in? a) (stand-in? b)) 2.0] [else 1.0]))
      (vector-set! after a (cons (cons b weight) (vector-ref after a)))
      (vector-set! before b (cons (cons a weight) (vector-ref before b)))))
  (for ([v (in-range all)])
    (vector-set! after v (reverse (vector-ref after v)))
    (vector-set! before v (reverse (vector-ref before v))))

  ;; ---- the order in each layer: as a walk from the first part finds them, then the best that the rounds find
  (define layers (first-order all layers-n layer-of before after))
  (define at (make-vector all 0))
  (define (number! layer) (for ([v (in-vector layer)] [i (in-naturals)]) (vector-set! at v i)))
  (for ([l (in-vector layers)]) (number! l))
  (define (crossings)
    (for/sum ([l (in-vector layers)])
      (inversions (for*/list ([v (in-vector l)] [k (in-list (sort (map (lambda (p) (vector-ref at (car p))) (vector-ref after v)) <))]) k))))
  (define (order! r sides)
    (define layer (vector-ref layers r))
    (define keyed
      (for/list ([v (in-vector layer)])
        (define ns (vector-ref sides v))
        (cons (if (null? ns) (exact->inexact (vector-ref at v)) (/ (for/fold ([s 0.0]) ([p (in-list ns)]) (+ s (vector-ref at (car p)))) (length ns))) v)))
    (define sorted (list->vector (map cdr (sort keyed < #:key car))))
    (vector-set! layers r sorted)
    (number! sorted))
  (define best
    (let loop ([i 0] [best (vector-copy* layers)] [fewest (crossings)] [idle 0])
      (cond
        [(or (= i (rounds-for rounds all)) (zero? fewest) (= idle 4)) best]
        [else
         (if (even? i)
             (for ([r (in-range 1 layers-n)]) (order! r before))
             (for ([r (in-range (- layers-n 2) -1 -1)]) (order! r after)))
         (define now (crossings))
         (if (< now fewest) (loop (add1 i) (vector-copy* layers) now 0) (loop (add1 i) best fewest (add1 idle)))])))

  ;; ---- places across: the middle of each node
  (define (width v) (if (stand-in? v) 0.0 (across-of (vector-ref part v))))
  (define middle (make-vector all 0.0))
  (define (apart a b) (+ (/ (+ (width a) (width b)) 2) (if (or (stand-in? a) (stand-in? b)) (* 0.6 part-gap) (exact->inexact part-gap))))
  (define offsets                                                      ; how far each is from the first of its layer at the least
    (for/vector #:length layers-n ([layer (in-vector best)])
      (define out (make-vector (vector-length layer) 0.0))
      (for ([i (in-range 1 (vector-length layer))])
        (vector-set! out i (+ (vector-ref out (sub1 i)) (apart (vector-ref layer (sub1 i)) (vector-ref layer i)))))
      out))
  (for ([layer (in-vector best)] [out (in-vector offsets)])
    (define half (/ (if (zero? (vector-length out)) 0.0 (vector-ref out (sub1 (vector-length out)))) 2))
    (for ([v (in-vector layer)] [o (in-vector out)]) (vector-set! middle v (- o half))))
  (define (settle! r . sides)
    (define layer (vector-ref best r)) (define out (vector-ref offsets r))
    (define wanted (make-vector (vector-length layer) 0.0)) (define weights (make-vector (vector-length layer) 0.0))
    (for ([v (in-vector layer)] [i (in-naturals)])
      (define-values (sum weight)
        (for*/fold ([s 0.0] [w 0.0]) ([side (in-list sides)] [p (in-list (vector-ref side v))])
          (values (+ s (* (cdr p) (vector-ref middle (car p)))) (+ w (cdr p)))))
      ;; what is joined to nothing there gives way to what is
      (vector-set! wanted i (- (if (zero? weight) (vector-ref middle v) (/ sum weight)) (vector-ref out i)))
      (vector-set! weights i (if (zero? weight) 0.01 weight)))
    (for ([v (in-vector layer)] [z (in-vector (isotonic wanted weights))] [o (in-vector out)]) (vector-set! middle v (+ z o))))
  (for ([_ (in-range (rounds-for settle-rounds all))])
    (for ([r (in-range 1 layers-n)]) (settle! r before))
    (for ([r (in-range (- layers-n 2) -1 -1)]) (settle! r after)))
  (for ([r (in-range 1 layers-n)]) (settle! r before after))
  (for ([r (in-range (- layers-n 1) -1 -1)]) (settle! r before after))
  (for ([r (in-range (- layers-n 2) -1 -1)]) (settle! r after))        ; at last each over the middle of what it leads to

  ;; ---- places along, and all of it to 0, 0
  (define heights
    (for/vector #:length layers-n ([layer (in-vector best)])
      (for/fold ([h 0.0]) ([v (in-vector layer)] #:unless (stand-in? v)) (max h (along-of (vector-ref part v))))))
  (define tops (make-vector layers-n 0.0))
  (for ([r (in-range 1 layers-n)]) (vector-set! tops r (+ (vector-ref tops (sub1 r)) (vector-ref heights (sub1 r)) layer-gap)))
  (define left (for/fold ([m +inf.0]) ([v (in-range all)]) (min m (- (vector-ref middle v) (/ (width v) 2)))))
  (define right (for/fold ([m -inf.0]) ([v (in-range all)]) (max m (+ (vector-ref middle v) (/ (width v) 2)))))
  (piece (- right left) (+ (vector-ref tops (sub1 layers-n)) (vector-ref heights (sub1 layers-n)))
         (for/hasheqv ([p (in-vector part)] [v (in-naturals)])
           (define r (vector-ref rank v))
           (values p (cons (- (vector-ref middle v) (/ (width v) 2) left)
                           (+ (vector-ref tops r) (/ (- (vector-ref heights r) (along-of p)) 2)))))
         (for/hasheqv ([c (in-list chains)] #:when (pair? (cdddr c)))
           (define points
             (append* (for/list ([v (in-list (cdr c))] #:when (stand-in? v))
                        (define r (vector-ref layer-of v)) (define x (- (vector-ref middle v) left))
                        (list (cons x (vector-ref tops r)) (cons x (+ (vector-ref tops r) (vector-ref heights r)))))))
           (values (vector-ref (car c) 2) (if (vector-ref (car c) 3) (reverse points) points)))))

(define (vector-copy* v) (let ([o (make-vector (vector-length v))]) (vector-copy! o 0 v) o))

;; Lines that lead back to where a walk came from are turned round.
(define (without-circles n lines)
  (define out (make-vector n '()))
  (for ([l (in-list (reverse lines))]) (vector-set! out (vector-ref l 0) (cons l (vector-ref out (vector-ref l 0)))))
  (define into (make-vector n 0))
  (for ([l (in-list lines)]) (vector-set! into (vector-ref l 1) (add1 (vector-ref into (vector-ref l 1)))))
  (define mark (make-vector n #f))                                    ; #f, 'open while the walk is under it, 'done
  (define turned (make-hasheqv))
  (define (walk v)
    (unless (vector-ref mark v)
      (vector-set! mark v 'open)
      (for ([l (in-list (vector-ref out v))])
        (if (eq? (vector-ref mark (vector-ref l 1)) 'open) (hash-set! turned (vector-ref l 2) #t) (walk (vector-ref l 1))))
      (vector-set! mark v 'done)))
  (for ([v (in-range n)] #:when (zero? (vector-ref into v))) (walk v))   ; from the parts that nothing leads to, then the rest
  (for ([v (in-range n)]) (walk v))
  (for/list ([l (in-list lines)])
    (if (hash-ref turned (vector-ref l 2) #f) (vector (vector-ref l 1) (vector-ref l 0) (vector-ref l 2) #t) l)))

;; Each part's layer: one after the last that leads to it; a part that nothing leads to goes next to the first it leads to.
(define (ranks n lines)
  (define out (make-vector n '())) (define into (make-vector n 0)) (define rank (make-vector n 0))
  (for ([l (in-list lines)])
    (vector-set! out (vector-ref l 0) (cons (vector-ref l 1) (vector-ref out (vector-ref l 0))))
    (vector-set! into (vector-ref l 1) (add1 (vector-ref into (vector-ref l 1)))))
  (define first? (for/vector #:length n ([k (in-vector into)]) (zero? k)))
  (let loop ([ready (for/list ([v (in-range n)] #:when (vector-ref first? v)) v)])
    (unless (null? ready)
      (define v (car ready))
      (loop (for/fold ([rest (cdr ready)]) ([w (in-list (vector-ref out v))])
              (vector-set! rank w (max (vector-ref rank w) (add1 (vector-ref rank v))))
              (vector-set! into w (sub1 (vector-ref into w)))
              (if (zero? (vector-ref into w)) (cons w rest) rest)))))
  (for ([v (in-range n)] #:when (and (vector-ref first? v) (pair? (vector-ref out v))))
    (vector-set! rank v (sub1 (apply min (map (lambda (w) (vector-ref rank w)) (vector-ref out v))))))
  rank)

;; A vector of the nodes for each layer, as a walk from the first node meets them
(define (first-order all layers-n layer-of before after)
  (define layers (make-vector layers-n '()))
  (define seen (make-vector all #f))
  (define (walk v)
    (unless (vector-ref seen v)
      (vector-set! seen v #t)
      (vector-set! layers (vector-ref layer-of v) (cons v (vector-ref layers (vector-ref layer-of v))))
      (for ([p (in-list (vector-ref after v))]) (walk (car p)))))
  (for ([v (in-range all)] #:when (null? (vector-ref before v))) (walk v))
  (for ([v (in-range all)]) (walk v))
  (for/vector #:length layers-n ([l (in-vector layers)]) (list->vector (reverse l))))

;; How many pairs of ks stand the wrong way round, by a merge sort
(define (inversions ks)
  (define v (list->vector ks))
  (define spare (make-vector (vector-length v) 0))
  (let sort! ([lo 0] [hi (vector-length v)])
    (cond
      [(< (- hi lo) 2) 0]
      [else
       (define mid (quotient (+ lo hi) 2))
       (define inside (+ (sort! lo mid) (sort! mid hi)))
       (define between
         (let merge ([i lo] [j mid] [k lo] [found 0])
           (cond
             [(and (< i mid) (or (= j hi) (<= (vector-ref v i) (vector-ref v j)))) (vector-set! spare k (vector-ref v i)) (merge (add1 i) j (add1 k) found)]
             [(< j hi) (vector-set! spare k (vector-ref v j)) (merge i (add1 j) (add1 k) (+ found (- mid i)))]
             [else found])))
       (vector-copy! v lo spare lo hi)
       (+ inside between)])))

;; The numbers that never go down and come nearest to wanted, by weight: neighbours that are the wrong way round share their mean.
(define (isotonic wanted weights)
  (define blocks                                                       ; (vector value weight how-many), the last first
    (for/fold ([done '()]) ([z (in-vector wanted)] [w (in-vector weights)])
      (let join ([value z] [weight w] [k 1] [done done])
        (cond [(and (pair? done) (> (vector-ref (car done) 0) value))
               (define b (car done)) (define total (+ weight (vector-ref b 1)))
               (join (/ (+ (* value weight) (* (vector-ref b 0) (vector-ref b 1))) total) total (+ k (vector-ref b 2)) (cdr done))]
              [else (cons (vector value weight k) done)]))))
  (define out (make-vector (vector-length wanted) 0.0))
  (for/fold ([i 0]) ([b (in-list (reverse blocks))])
    (for ([j (in-range (vector-ref b 2))]) (vector-set! out (+ i j) (vector-ref b 0)))
    (+ i (vector-ref b 2)))
  out)

(module+ test
  (require rackunit)
  (check-equal? (inversions '(0 1 2)) 0)
  (check-equal? (inversions '(2 1 0)) 3)
  (check-equal? (isotonic (vector 1.0 3.0 1.0) (vector 1.0 1.0 1.0)) (vector 1.0 2.0 2.0))
  (define (lay n edges . more) (keyword-apply* lay-out-graph more (make-vector n (cons 100 40)) (list->vector edges)))
  (define (keyword-apply* f more . args) (if (null? more) (apply f args) (keyword-apply f '(#:flow) more args)))
  (define (overlaps places) (for*/list ([i (in-range (vector-length places))] [j (in-range i)]
                                        #:when (let ([a (vector-ref places i)] [b (vector-ref places j)])
                                                 (and (< (abs (- (car a) (car b))) 100) (< (abs (- (cdr a) (cdr b))) 40)))) (list j i)))
  (let-values ([(places bends) (lay 3 '((0 . 1) (0 . 2)))])
    (check-equal? places (vector '(64 . 0) '(0 . 92) '(128 . 92)) "over the middle of the two under it"))
  (let-values ([(places _) (lay 2 '((0 . 1)) 'right)]) (check-equal? places (vector '(0 . 0) '(152 . 0))))
  (let-values ([(places _) (lay 2 '((0 . 1)) 'up)]) (check-equal? places (vector '(0 . 92) '(0 . 0))))
  (let-values ([(places _) (lay 2 '((0 . 1)) 'left)]) (check-equal? places (vector '(152 . 0) '(0 . 0))))
  (let-values ([(places bends) (lay 3 '((0 . 1) (1 . 2) (2 . 0) (1 . 1)))])
    (check-equal? (map cdr (vector->list places)) '(0 92 184) "a circle is cut where it comes back")
    (check-equal? (length (vector-ref bends 2)) 2 "and the line back goes round the part between")
    (check-true (> (cdr (car (vector-ref bends 2))) (cdr (cadr (vector-ref bends 2)))) "in its own order"))
  (let-values ([(places _) (lay 0 '())]) (check-equal? places (vector)))
  (let-values ([(places _) (lay 30 '())])
    (check-equal? (overlaps places) '())
    (check-true (< 2 (length (remove-duplicates (map cdr (vector->list places)))) 10) "parts that nothing joins stand in several lines"))
  ;; whatever the graph, no two parts lie on each other, and the same graph gives the same places
  (for ([seed (in-range 40)])
    (define r (make-pseudo-random-generator))
    (parameterize ([current-pseudo-random-generator r])
      (random-seed seed)
      (define n (+ 2 (random 40)))
      (define edges (for/list ([_ (in-range (random (* 2 n)))]) (cons (random n) (random n))))
      (define-values (places bends) (lay n edges))
      (check-equal? (overlaps places) '() (format "seed ~a" seed))
      (define-values (again _) (lay n edges))
      (check-equal? again places))))
