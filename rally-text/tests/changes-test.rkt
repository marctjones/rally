#lang racket/base
;; Layer 2 against a string oracle: apply, invert, compose and mapping. The mapping oracle is
;; independent of the change set's arithmetic: each character carries an id, and a 'before position
;; goes just after the nearest character on its left that survives (the start if none), an 'after
;; one just before the nearest surviving character on its right (the end if none).
(require rackunit racket/list "../rope.rkt" "../changes.rkt" "gen.rkt")

(test-case "a change set from ranges, its lengths, and the canonical form"
  (define c (changes 6 (list (list 4 5 "XY") (list 1 2 ""))))
  (check-equal? (changes-length c) 6)
  (check-equal? (changes-new-length c) 6)
  (check-equal? (changes-replacements c) '((1 2 "") (4 5 "XY")))
  (check-equal? (rope->string (changes-apply c (string->rope "abcdef"))) "acdXYf")
  (check-equal? (changes 3 '((0 1 "x") (1 2 "y"))) (changes 3 '((0 2 "xy"))) "touching replacements merge")
  (check-equal? (changes 3 '((1 1 "x") (1 1 "y"))) (changes 3 '((1 1 "xy"))) "insertions at one place keep their order")
  (check-true (changes-empty? (changes-empty 5)))
  (check-true (changes-empty? (changes 5 '((2 2 "")))))
  (check-exn #rx"overlap" (lambda () (changes 5 '((0 3 "") (2 4 "")))))
  (check-exn #rx"another length" (lambda () (changes-apply c (string->rope "abc")))))

(test-case "mapping a position, with a side"
  (define ins (changes 4 '((2 2 "xyz"))))
  (check-equal? (changes-map-pos ins 2 #:side 'before) 2)
  (check-equal? (changes-map-pos ins 2 #:side 'after) 5)
  (check-equal? (changes-map-pos ins 3) 6)
  (define del (changes 6 '((1 4 "Q"))))
  (for ([p '(1 2 4)])
    (check-equal? (changes-map-pos del p #:side 'before) 1)
    (check-equal? (changes-map-pos del p #:side 'after) 2))
  (check-equal? (changes-map-pos del 0 #:side 'after) 0)
  (check-equal? (changes-map-pos del 5) 3))

(test-case "apply agrees with the string; invert undoes; inverting twice gives the change back"
  (parameterize ([rope-chunk-max 16])
    (run-property "apply/invert" #:runs 300
      (lambda (rng run)
        (define s (random-text-string rng 80))
        (define t (string->rope s))
        (define specs (random-specs rng (string-length s) #:touching? (zero? (random 2 rng))))
        (define c (changes (string-length s) specs))
        (define t2 (changes-apply c t))
        (check-equal? (rope->string t2) (apply-specs s specs))
        (check-equal? (rope-invariant-errors t2) '())
        (check-equal? (changes-new-length c) (rope-length t2))
        (define inv (changes-invert c t))
        (check-equal? (rope->string (changes-apply inv t2)) s "apply then invert is the identity")
        (check-equal? (changes-invert inv t2) c "the inverse's inverse is the change")))))

;; #427: a long text that is put in is kept as a rope. Nobody outside can tell.
(test-case "a change that holds ropes is the change that holds strings"
  (define (both make) (values (parameterize ([text-string-max 1000000]) (make)) (parameterize ([text-string-max 2]) (make))))
  (define (same? strings ropes where)
    (check-equal? ropes strings where)
    (check-equal? (equal-hash-code ropes) (equal-hash-code strings) where)
    (check-equal? (changes-replacements ropes) (changes-replacements strings) where)
    (check-equal? (changes-sections ropes) (changes-sections strings) where)
    (check-equal? (format "~a" ropes) (format "~a" strings) where))
  (parameterize ([rope-chunk-max 16])
    (run-property "ropes" #:runs 300
      (lambda (rng run)
        (define t (string->rope (random-text-string rng 60)))
        (define (some-change t) (changes (rope-length t) (random-specs rng (rope-length t) #:touching? #t)))
        (define-values (a other) (values (some-change t) (some-change t)))
        (define t2 (changes-apply a t))
        (define b (some-change t2))
        (define-values (ab ab/ropes) (both (lambda () (changes-compose a b))))
        (same? ab ab/ropes "composed")
        (define t3 (changes-apply ab/ropes t))
        (check-equal? (rope->string t3) (rope->string (changes-apply b t2)))
        (check-equal? (rope-invariant-errors t3) '())
        (define-values (back back/ropes) (both (lambda () (changes-invert ab t))))
        (same? back back/ropes "taken back")
        (check-equal? (rope->string (changes-apply back/ropes t3)) (rope->string t))
        (define-values (moved moved/ropes) (both (lambda () (let-values ([(x y) (changes-rebase ab/ropes other)]) (cons x y)))))
        (same? (car moved) (car moved/ropes) "rebased")
        (same? (cdr moved) (cdr moved/ropes) "rebased, the other")))))

(test-case "mapping agrees with the character-id oracle"
  (run-property "map" #:runs 300
    (lambda (rng run)
      (define len (random 40 rng))
      (define specs (random-specs rng len))
      (define c (changes len specs))
      (define oracle (id-map len specs))
      (for* ([pos (in-range (add1 len))] [side '(before after)])
        (check-equal? (changes-map-pos c pos #:side side) (oracle pos side) (format "pos ~a ~a ~s" pos side specs))))))

(test-case "composition: the text is exact, it is associative, and the empty change is its identity"
  (parameterize ([rope-chunk-max 16])
    (run-property "compose" #:runs 300
      (lambda (rng run)
        (define s (random-text-string rng 60))
        (define t (string->rope s))
        (define-values (cs texts)
          (for/fold ([cs '()] [ts (list t)] #:result (values (reverse cs) (reverse ts))) ([_ (in-range 3)])
            (define cur (car ts))
            (define c (changes (rope-length cur) (random-specs rng (rope-length cur) #:touching? #t)))
            (values (cons c cs) (cons (changes-apply c cur) ts))))
        (define-values (a b c) (apply values cs))
        (define ab (changes-compose a b))
        (check-equal? (rope->string (changes-apply ab t)) (rope->string (list-ref texts 2)))
        (check-equal? (changes-compose (changes-compose a b) c) (changes-compose a (changes-compose b c)) "associative")
        (check-equal? (changes-compose (changes-empty (changes-length a)) a) a)
        (check-equal? (changes-compose a (changes-empty (changes-new-length a))) a)
        (check-equal? (rope->string (changes-apply (changes-compose* (rope-length t) cs) t)) (rope->string (last texts)))
        ;; A change composed with its inverse changes no text.
        (check-equal? (rope->string (changes-apply (changes-compose a (changes-invert a t)) t)) s)))))

;; Mapping through a composition equals mapping through each change in turn for every position off
;; the composition's replaced ranges. A position at or inside one of them lands, either way, inside
;; that range's new text, and the composition puts it at the start ('before) or the end ('after).
(test-case "mapping through a composition equals mapping through each change, off its replaced ranges"
  (run-property "compose/map" #:runs 400
    (lambda (rng run)
      (define len (random 30 rng))
      (define a (changes len (random-specs rng len #:touching? #t)))
      (define b (changes (changes-new-length a) (random-specs rng (changes-new-length a) #:touching? #t)))
      (define ab (changes-compose a b))
      (for* ([pos (in-range (add1 len))] [side '(before after)])
        (define seq (changes-map-pos b (changes-map-pos a pos #:side side) #:side side))
        (define where (format "pos ~a ~a a ~a b ~a" pos side a b))
        (if (changes-touches? ab pos)
            (check-true (<= (changes-map-pos ab pos #:side 'before) seq (changes-map-pos ab pos #:side 'after)) where)
            (check-equal? (changes-map-pos ab pos #:side side) seq where))))))

(test-case "at a shared edge no one change set can agree with both orders (TEXT-ENGINE-DESIGN §4.2)"
  ;; "abcd" -> "aQcd" two ways: delete b then insert Q where it was; insert Q after b then delete b.
  (define x (changes-compose (changes 4 '((1 2 ""))) (changes 3 '((1 1 "Q")))))
  (define y (changes-compose (changes 4 '((2 2 "Q"))) (changes 5 '((1 2 "")))))
  (check-equal? x y "both compose to: replace b with Q")
  (check-equal? (changes-map-pos (changes 3 '((1 1 "Q"))) (changes-map-pos (changes 4 '((1 2 ""))) 1 #:side 'after) #:side 'after) 2)
  (check-equal? (changes-map-pos (changes 5 '((1 2 ""))) (changes-map-pos (changes 4 '((2 2 "Q"))) 1 #:side 'after) #:side 'after) 1))

(test-case "the change between two texts turns one into the other, and reads little of a large one"
  (parameterize ([rope-chunk-max 16])
    (run-property "changes-between" #:runs 300
      (lambda (rng run)
        (define s (random-text-string rng 80))
        (define t (string->rope s))
        (define new (if (zero? (random 4 rng))
                        (string->rope (random-text-string rng 80))   ; nothing shared
                        (changes-apply (changes (string-length s) (random-specs rng (string-length s) #:touching? #f)) t)))
        (check-equal? (rope->string (changes-apply (changes-between t new) t)) (rope->string new)))))
  (define big (string->rope (make-string 200000 #\a)))
  (define edited (rope-replace big 100000 100000 "b"))
  (define-values (start end) (rope-shared-ends big edited))
  (check-true (< (- 200000 start end) 10000) "all but the chunks around the edit")
  (check-equal? (changes-replacements (changes-between big edited)) '((100000 100000 "b")))
  (check-true (changes-empty? (changes-between big big))))

(test-case "an insertion at the start of a replaced range may be listed after it; a bad side raises (#161)"
  (define c (changes 6 '((2 4 "R") (2 2 "I") (4 4 "E"))))
  (check-equal? c (changes 6 '((2 2 "I") (2 4 "R") (4 4 "E"))))
  (check-equal? (rope->string (changes-apply c (string->rope "abcdef"))) "abIREef")
  (check-exn #rx"overlap" (lambda () (changes 6 '((2 4 "a") (3 5 "b")))))
  (check-exn #rx"changes: contract violation" (lambda () (changes 6 '((2 4)))))
  (check-exn #rx"changes-map-pos: contract violation" (lambda () (changes-map-pos c 1 #:side 'left))))

(test-case "rebase: two changes of one document meet in one text, either way round (#161)"
  (run-property "rebase" #:runs 500
    (lambda (rng run)
      (define s (random-text-string rng 25))
      (define len (string-length s))
      (define a (changes len (random-specs rng len #:touching? #t)))
      (define b (changes len (random-specs rng len #:touching? #t)))
      (define-values (a* b*) (changes-rebase a b))
      (define t (string->rope s))
      ;; the oracle: at each place a's insertion, b's insertion, then the character unless either deletes it
      (define (ins c i) (apply string-append (for/list ([r (changes-replacements c)] #:when (= (car r) i)) (caddr r))))
      (define (del? c i) (for/or ([r (changes-replacements c)]) (and (<= (car r) i) (< i (cadr r)))))
      (define both
        (apply string-append
               (for/list ([i (in-range (add1 len))])
                 (string-append (ins a i) (ins b i) (if (or (= i len) (del? a i) (del? b i)) "" (string (string-ref s i)))))))
      (check-equal? (rope->string (changes-apply a* (changes-apply b t))) both)
      (check-equal? (rope->string (changes-apply b* (changes-apply a t))) both)))
  (check-exn #rx"changes-rebase: .*different lengths" (lambda () (changes-rebase (changes-empty 1) (changes-empty 2)))))
