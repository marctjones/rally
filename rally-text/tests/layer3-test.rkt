#lang racket/base
;; Layer 3: the interval tree, decoration sets and text properties, through random edits, against
;; the character-id oracle (gen.rkt's id-map) and a per-character array.
(require rackunit racket/list "../rope.rkt" "../changes.rkt" "../rangeset.rkt" "../decorations.rkt"
         "../properties.rkt" "gen.rkt")

(define (random-range rng len)
  (define a (random-pos rng len))
  (values a (+ a (random (add1 (- len a)) rng))))

(test-case "the interval tree: sorted, balanced, and its overlap query agrees with a scan"
  (run-property "rangeset" #:runs 100
    (lambda (rng run)
      (define len 200)
      (define es (for/list ([k (in-range (random 120 rng))])
                   (define-values (a b) (random-range rng len))
                   (ent a b k)))
      (define rs (list->rangeset es))
      (check-equal? (rangeset-invariant-errors rs) '())
      (check-equal? (rangeset-count rs) (length es))
      (check-equal? (map ent-value (rangeset->list rs)) (map ent-value (sort es < #:key ent-from)) "equal starts keep their order")
      (for ([_ (in-range 10)])
        (define-values (a b) (random-range rng len))
        (check-equal? (sort (map ent-value (rangeset-overlapping rs a b)) <)
                      (sort (for/list ([e es] #:when (and (<= (ent-from e) b) (>= (ent-to e) a))) (ent-value e)) <))))))

;; What a decoration becomes through one change set, by the oracle: positions by the id map, and
;; "strictly inside a deletion" from the change's canonical replacements.
(define (expected-decoration d oracle reps)
  (define (inside? p) (for/or ([r reps]) (< (car r) p (cadr r))))
  (case (decoration-kind d)
    [(mark replace)
     (define from (oracle (decoration-from d) 'after))
     (define to (oracle (decoration-to d) 'before))
     (and (< from to) (struct-copy decoration d [from from] [to to]))]
    [else
     (define p (decoration-from d))
     (and (not (inside? p)) (let ([q (oracle p (decoration-side d))]) (struct-copy decoration d [from q] [to q])))]))

(define (random-decoration rng len id)
  (define-values (a b) (random-range rng len))
  (case (random 4 rng)
    [(0) (if (< a b) (decoration-mark a b id) (decoration-widget a id))]
    [(1) (if (< a b) (decoration-replace a b id) (decoration-line a id))]
    [(2) (decoration-widget a id #:side (random-side rng))]
    [else (decoration-line a id)]))

(define (sorted ds) (sort ds < #:key decoration-spec))

(test-case "decorations of the four kinds follow random edits as the oracle says"
  (run-property "decorations" #:runs 150
    (lambda (rng run)
      (define s0 (random-text-string rng 50))
      (define ds0 (for/list ([k (in-range (random 30 rng))]) (random-decoration rng (string-length s0) k)))
      (let loop ([s s0] [set (decoration-set ds0)] [expected ds0] [step 0])
        (check-equal? (sorted (decoration-set->list set)) (sorted expected) (format "run ~a step ~a" run step))
        (check-equal? (decoration-set-invariant-errors set) '())
        (when (< step 12)
          (define specs (random-specs rng (string-length s) #:touching? #t))
          (define c (changes (string-length s) specs))
          (define reps (changes-replacements c))
          (define oracle (id-map (string-length s) reps))
          (loop (apply-specs s specs) (decoration-set-map set c)
                (filter values (for/list ([d expected]) (expected-decoration d oracle reps)))
                (add1 step)))))))

(test-case "decoration kinds at the edges: typing at a mark's edge is outside it, inside it is inside"
  (define set (decoration-set (list (decoration-mark 2 5 'm) (decoration-widget 5 'w) (decoration-line 6 'l))))
  (define (after specs) (decoration-set->list (decoration-set-map set (changes 10 specs))))
  (check-equal? (map decoration-from (after '((2 2 "xx")))) '(4 7 8))
  (check-equal? (decoration-to (car (after '((5 5 "xx"))))) 5 "typed at the end: outside the mark")
  (check-equal? (decoration-from (cadr (after '((5 5 "xx"))))) 5 "a widget 'before stays before typing at it")
  (check-equal? (decoration-to (car (after '((3 3 "xx"))))) 7 "typed inside: inside")
  (check-equal? (map decoration-kind (after '((1 6 "")))) '(line) "the mark lost its text; the widget was inside the deletion")
  (check-exn #rx"not empty" (lambda () (decoration-mark 3 3 'x))))

(test-case "decorations-in and decorations-on-line"
  (define t (string->rope "one\ntwo\r\nthree"))
  (define set (decoration-set (list (decoration-mark 0 3 'a) (decoration-line 4 'second) (decoration-widget 9 'w)
                                    (decoration-line 0 'first) (decoration-replace 4 7 'fold))))
  (check-equal? (map decoration-spec (decorations-in set 3 4)) '(second) "the mark only touches 3..4; the line decoration at 4 meets it")
  (check-equal? (sort (map decoration-spec (decorations-in set 5 6)) symbol<?) '(fold))
  (check-equal? (map decoration-spec (decorations-on-line set t 1)) '(first))
  (check-equal? (map decoration-spec (decorations-on-line set t 2)) '(second))
  (check-equal? (decorations-on-line set t 3) '())
  ;; Deleting the line break before line 2 moves its decoration onto the line the two became.
  (define c (changes (rope-length t) '((3 4 ""))))
  (define t2 (changes-apply c t))
  (check-equal? (map decoration-spec (decorations-on-line (decoration-set-map set c) t2 1)) '(first second)))

(test-case "a large decoration set maps an edit near its start without visiting every range"
  (define set (decoration-set (for/list ([k (in-range 20000)]) (decoration-mark (* 10 k) (+ 5 (* 10 k)) k))))
  (define set2 (decoration-set-map set (changes 200000 '((3 3 "x")))))
  (check-equal? (decoration-from (last (decoration-set->list set2))) 199991)
  (check-equal? (decoration-set-invariant-errors set2) '())
  (check-true (<= (decoration-set-depth set2) 20)))

(test-case "removing the decorations that start in a range agrees with a filter, on shifted trees too"
  (run-property "remove-starting" #:runs 100
    (lambda (rng run)
      (define len 200)
      (define ds (for/list ([k (in-range (random 120 rng))])
                   (define-values (a b) (random-range rng len))
                   (if (< a b) (decoration-mark a b k) (decoration-widget a k))))
      ;; an edit first, so nodes carry shifts the removal must honour
      (define p (random-pos rng len))
      (define set (decoration-set-map (decoration-set ds) (changes len (list (list p p "abc")))))
      (define-values (a b) (random-range rng (+ len 3)))
      (define-values (left gone) (decoration-set-remove-starting set a b))
      (define (starts-in? d) (and (<= a (decoration-from d)) (< (decoration-from d) b)))
      (check-equal? (decoration-set-invariant-errors left) '())
      (check-equal? (sorted (decoration-set->list left))
                    (sorted (filter (lambda (d) (not (starts-in? d))) (decoration-set->list set))))
      (check-equal? (sorted gone) (sorted (filter starts-in? (decoration-set->list set)))))))

;; Properties: a per-character array of hashes is the oracle for put and remove.
(define (oracle-put arr from to key value)
  (for/vector ([h (in-vector arr)] [i (in-naturals)]) (if (and (<= from i) (< i to)) (hash-set h key value) h)))
(define (oracle-remove arr from to key)
  (for/vector ([h (in-vector arr)] [i (in-naturals)]) (if (and (<= from i) (< i to)) (hash-remove h key) h)))

(test-case "properties: put and remove agree with a per-character array"
  (run-property "properties" #:runs 150
    (lambda (rng run)
      (define len (add1 (random 40 rng)))
      (let loop ([ps empty-property-set] [arr (make-vector len (hash))] [step 0])
        (for ([i (in-range len)])
          (check-equal? (property-set-at ps i) (vector-ref arr i) (format "run ~a step ~a char ~a" run step i)))
        (when (< step 12)
          (define-values (a b) (random-range rng len))
          (define key (list-ref '(link source lang) (random 3 rng)))
          (if (zero? (random 3 rng))
              (loop (property-set-remove ps a b key) (oracle-remove arr a b key) (add1 step))
              (let ([v (random 5 rng)]) (loop (property-set-put ps a b key v) (oracle-put arr a b key v) (add1 step)))))))))

;; Put and remove by their definition, on a list of all the ranges, each (list from to key value): cut every range of the
;; key, and join what is put with the equal ranges it touches.
(define (simple-remove ranges from to key)
  (append* (for/list ([r (in-list ranges)])
             (define-values (a b) (values (car r) (cadr r)))
             (if (and (= (caddr r) key) (< a to) (> b from) (< from to))
                 (filter (lambda (r) (< (car r) (cadr r))) (list (list* a (min b from) (cddr r)) (list* (max a to) b (cddr r))))
                 (list r)))))
(define (simple-put ranges from to key value)
  (cond
    [(= from to) ranges]
    [else
     (define-values (touching others)
       (partition (lambda (r) (and (equal? (cddr r) (list key value)) (or (= (cadr r) from) (= (car r) to))))
                  (simple-remove ranges from to key)))
     (cons (list (apply min from (map car touching)) (apply max to (map cadr touching)) key value) others)]))
;; by key and place: ranges of two keys that start together are in no order that matters
(define (in-order ranges) (sort ranges (lambda (a b) (or (< (caddr a) (caddr b)) (and (= (caddr a) (caddr b)) (< (car a) (car b)))))))

(test-case "properties: put and remove change what their definition on the whole list does, in one form"
  (run-property "properties, by definition" #:runs 200 #:seed 7
    (lambda (rng run)
      ;; few values, and ranges that are often of one or two characters side by side, as the breaks of empty cells are
      (define len (+ 5 (random 60 rng)))
      (for/fold ([ps empty-property-set] [ranges '()] #:result (void)) ([step (in-range 60)])
        (define from (random (add1 len) rng))
        (define to (min len (+ from (if (zero? (random 4 rng)) (random (add1 len) rng) (random 3 rng)))))
        (define key (random 3 rng))
        (define value (random 2 rng))
        (define remove? (zero? (random 3 rng)))
        (define ps* (if remove? (property-set-remove ps from to key) (property-set-put ps from to key value)))
        (define ranges* (if remove? (simple-remove ranges from to key) (simple-put ranges from to key value)))
        (define got (property-set->list ps*))
        (check-equal? (in-order got) (in-order ranges*) (format "run ~a step ~a" run step))
        (check-equal? (map car got) (sort (map car got) <))
        (check-equal? (property-set-count ps*) (length ranges*))
        (values ps* ranges*)))))

(test-case "properties follow random edits as the oracle says, and copy and paste with the text"
  (run-property "properties/map" #:runs 150
    (lambda (rng run)
      (define len (add1 (random 40 rng)))
      (define ps0 (for/fold ([ps empty-property-set]) ([k (in-range 6)])
                    (define-values (a b) (random-range rng len))
                    (property-set-put ps a b k k)))
      (define specs (random-specs rng len #:touching? #t))
      (define c (changes len specs))
      (define oracle (id-map len (changes-replacements c)))
      (define expected
        (sort (for*/list ([r (property-set->list ps0)]
                          [from (in-value (oracle (car r) 'after))] [to (in-value (oracle (cadr r) 'before))]
                          #:when (< from to))
                (list from to (caddr r) (cadddr r)))
              < #:key caddr))
      (check-equal? (sort (property-set->list (property-set-map ps0 c)) < #:key caddr) expected)
      ;; Copy a range and paste it at the end: the pasted characters carry the same properties.
      (define-values (a b) (random-range rng len))
      (define pasted (property-set-paste ps0 len (property-set-slice ps0 a b)))
      (for ([i (in-range a b)])
        (check-equal? (property-set-at pasted (+ len (- i a))) (property-set-at ps0 i))))))

;; ---- sorted-list->rangeset and rangeset-at (the engine's text-style runs, #698) ---------------------

(test-case "sorted-list->rangeset builds the same ranges, balanced, as inserting them one by one"
  (define es (for/list ([i 1000]) (ent (* 3 i) (+ (* 3 i) 2) i)))
  (define s (sorted-list->rangeset es))
  (check-equal? (rangeset->list s) (rangeset->list (list->rangeset es)))
  (check-equal? (rangeset-invariant-errors s) '())
  (check-true (<= (rangeset-max-depth s) 11) "balanced: depth about log2 of 1000")
  (check-exn #rx"in order of their starts" (lambda () (sorted-list->rangeset (list (ent 5 6 'a) (ent 1 2 'b))))))

(test-case "rangeset-at finds the run holding a position, or the next start, through shifts"
  (define s (sorted-list->rangeset (list (ent 0 3 'a) (ent 5 9 'b) (ent 12 14 'c))))
  (define (at s p) (let-values ([(hit next) (rangeset-at s p)]) (list (and hit (ent-value hit)) next)))
  (check-equal? (at s 0) '(a 5))
  (check-equal? (at s 3) '(#f 5) "an end is not inside")
  (check-equal? (at s 7) '(b 12))
  (check-equal? (at s 14) '(#f #f))
  ;; an insertion of 4 characters at 4 moves b and c by 4 (one subtree shift), and at still finds them
  (define s2 (rangeset-map s (changes 20 (list (list 4 4 "wxyz"))) (lambda (e map-pos inside?) e)))
  (check-equal? (at s2 10) '(b 16))
  (check-equal? (at s2 17) '(c #f)))

(test-case "a widget's side is 'before or 'after (#161)"
  (check-exn #rx"decoration-widget: contract violation" (lambda () (decoration-widget 0 'w #:side 'left))))

(test-case "where two sets differ is found without reading what they share"
  (define (says rs p) (sort (for/list ([e (rangeset-overlapping rs p p)] #:when (or (< p (ent-to e)) (= p (ent-from e)))) (ent-value e)) <))
  (define (told? spans p) (for/or ([s spans]) (<= (car s) p (cdr s))))
  (run-property "rangeset-differences" #:runs 200
    (lambda (rng run)
      (define len 150)
      (define (some n) (for/list ([_ (in-range n)]) (define-values (a b) (random-range rng len)) (ent a (min b (+ a 20)) (random 4 rng))))
      (define a (list->rangeset (some (random 60 rng))))
      ;; from a by edits, or made apart from what a has
      (define taken (let-values ([(left _gone) (rangeset-remove-starting a (random 100 rng) (random 150 rng))]) left))
      (define more (rangeset-insert* taken (some (random 3 rng))))
      (define b (if (zero? (random 3 rng)) (list->rangeset (rangeset->list more)) more))
      (define spans (rangeset-differences a b values))
      (for ([p (in-range (add1 len))] #:unless (told? spans p)) (check-equal? (says a p) (says b p) (format "at ~a" p)))
      (check-equal? (rangeset-differences a a values) '())
      (check-equal? (rangeset-differences a (list->rangeset (rangeset->list a)) values) '() "made apart")
      (check-equal? (rangeset-differences a b (lambda (v) #f)) '() "what does not count")))
  (define asked 0)
  (define (key v) (set! asked (add1 asked)) v)
  (define many (sorted-list->rangeset (for/list ([i 20000]) (ent (* 3 i) (+ 2 (* 3 i)) i))))
  (define (moved c) (rangeset-map many c (lambda (e to _inside) (ent (to (ent-from e) 'after) (to (ent-to e) 'before) (ent-value e)))))
  (define c (changes-single 60000 30000 30000 "xy"))
  (define-values (left _gone) (rangeset-remove-starting (moved c) 45000 45001))
  (check-equal? (rangeset-differences (moved c) left key) '())
  (define-values (without _one) (rangeset-remove-starting (moved c) 44999 45002))
  (check-equal? (length (rangeset-differences (moved c) without key)) 1)
  (check-true (< asked 400) (format "~a of 20,000 read" asked))
  ;; also where nothing counts, as with decorations that only colour (#530), or only some of it does
  (for ([counts? (list (lambda (v) #f) odd? (lambda (v) (= v 14999)))])
    (set! asked 0)
    (define (key v) (set! asked (add1 asked)) (and (counts? v) v))
    (check-equal? (rangeset-differences (moved c) (moved c) key) '())
    (check-equal? (length (rangeset-differences (moved c) without key)) (if (counts? 14999) 1 0))
    (check-true (< asked 400) (format "~a of 20,000 read" asked)))
  (check-equal? (rangeset-differences (list->rangeset (list (ent 5 90 'x))) (list->rangeset (list (ent 5 91 'x))) values) '((90 . 91)) "one that got longer"))
