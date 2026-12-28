#lang racket/base
;; Markers, selections and the undo tree against oracles: markers through random edit sequences
;; against the character-id oracle (changes-test.rkt's id-map), selections against the same oracle
;; and their sorting and merging rules, and the undo tree against a tree of plain strings.
(require rackunit racket/list "../rope.rkt" "../changes.rkt" "../markers.rkt" "../history.rkt"
         "gen.rkt")

(define (marker-set-table* ms) (for/hash ([p (in-list (marker-set->list ms))]) (values (car p) (cdr p))))

(test-case "markers follow random edits as the character-id oracle says"
  (run-property "markers" #:runs 200
    (lambda (rng run)
      (define s0 (random-text-string rng 40))
      (define ms0 (for/fold ([ms empty-marker-set]) ([k (in-range 8)])
                    (marker-set-add ms k (random-pos rng (string-length s0)) #:side (random-side rng))))
      (let loop ([s s0] [ms ms0] [expected (for/hash ([(k m) (in-hash (marker-set-table* ms0))]) (values k (marker-pos m)))] [step 0])
        (for ([(k pos) (in-hash expected)])
          (check-equal? (marker-set-position ms k) pos (format "run ~a step ~a marker ~a" run step k)))
        (when (< step 15)
          (define specs (random-specs rng (string-length s) #:touching? #t))
          (define c (changes (string-length s) specs))
          ;; Touching specs merge in the change set, so the oracle is given its canonical ranges.
          (define oracle (id-map (string-length s) (changes-replacements c)))
          (loop (apply-specs s specs) (marker-set-map ms c)
                (for/hash ([(k pos) (in-hash expected)]) (values k (oracle pos (marker-side (marker-set-ref ms k)))))
                (add1 step)))))))

(test-case "a marker set: add, remove, look up"
  (define ms (marker-set-add (marker-set-add empty-marker-set 'a 3) 'b 5 #:side 'after))
  (check-equal? (marker-set-position ms 'a) 3)
  (check-equal? (marker-set-count ms) 2)
  (check-false (marker-set-position (marker-set-remove ms 'a) 'a))
  (define ms2 (marker-set-map ms (changes 10 '((3 3 "xx")))))
  (check-equal? (marker-set-position ms2 'a) 3)
  (check-equal? (marker-set-position ms2 'b) 7))

(test-case "selections sort and merge; the main range is kept"
  (define s (make-selection (list (sel-range 8 10) (caret 2) (sel-range 4 9)) 2))
  (check-equal? (selection-ranges s) (list (caret 2) (sel-range 4 10)))
  (check-equal? (selection-main s) (sel-range 4 10))
  (check-equal? (selection-ranges (make-selection (list (caret 3) (caret 3)))) (list (caret 3)))
  (check-equal? (selection-ranges (make-selection (list (sel-range 1 3) (sel-range 3 5)))) (list (sel-range 1 3) (sel-range 3 5))
                "two ranges that only touch stay two")
  (check-equal? (selection-ranges (make-selection (list (sel-range 1 3) (caret 3)))) (list (sel-range 1 3))
                "a caret at a range's edge joins it")
  (check-equal? (selection-ranges (selection-add (selection-cursor 1) (caret 5))) (list (caret 1) (caret 5)))
  (check-equal? (selection-main-index (selection-add (selection-cursor 1) (caret 5))) 1))

(test-case "a caret moves past typing at it; a range neither grows nor survives losing its text"
  (define typing (changes 5 '((2 2 "ab"))))
  (check-equal? (selection-main (selection-map (selection-cursor 2) typing)) (caret 4))
  (check-equal? (selection-main (selection-map (selection-single 2 4) typing)) (sel-range 4 6))
  (check-equal? (selection-main (selection-map (selection-single 0 2) typing)) (sel-range 0 2))
  (check-equal? (selection-main (selection-map (selection-single 4 2) (changes 5 '((1 5 ""))))) (caret 1))
  (check-equal? (selection-main (selection-map (selection-single 4 1) (changes 5 '((0 0 "x"))))) (sel-range 5 2)
                "a backward range stays backward"))

(test-case "several selections through random edits: each edge where the oracle puts it, still sorted and merged"
  (run-property "selections" #:runs 200
    (lambda (rng run)
      (define len (random 40 rng))
      (define ranges (for/list ([_ (in-range (add1 (random 5 rng)))])
                       (define a (random-pos rng len))
                       (if (zero? (random 2 rng)) (caret a) (sel-range a (random-pos rng len)))))
      (define sel (make-selection ranges (random (length ranges) rng)))
      (define specs (random-specs rng len #:touching? #t))
      (define c (changes len specs))
      (define oracle (id-map len (changes-replacements c)))
      (define expected
        (make-selection
         (for/list ([r (in-list (selection-ranges sel))])
           (define h (oracle (sel-range-head r) 'after))
           (cond
             [(sel-range-empty? r) (caret h)]
             [else
              ;; an end of the range that is an end of what a change took away goes to the same end of what came for it
              (define (taken? which pos) (for/or ([x (in-list (changes-replacements c))]) (and (< (car x) (cadr x)) (= pos (which x)))))
              (define from (oracle (sel-range-from r) (if (taken? car (sel-range-from r)) 'before 'after)))
              (define to (oracle (sel-range-to r) (if (taken? cadr (sel-range-to r)) 'after 'before)))
              (cond [(>= from to) (caret h)]
                    [(< (sel-range-head r) (sel-range-anchor r)) (sel-range to from)]
                    [else (sel-range from to)])]))
         (selection-main-index sel)))
      (define got (selection-map sel c))
      (check-equal? got expected)
      (check-true (selection-length-ok? got (changes-new-length c)))
      (for ([a (in-list (selection-ranges got))] [b (in-list (cdr (selection-ranges got)))])
        (check-true (if (or (sel-range-empty? a) (sel-range-empty? b))
                        (< (sel-range-to a) (sel-range-from b))
                        (<= (sel-range-to a) (sel-range-from b)))
                    "sorted, and none overlapping")))))

(test-case "the undo tree: undo, redo and branches against a tree of strings"
  (parameterize ([rope-chunk-max 16])
    (run-property "history" #:runs 150
      (lambda (rng run)
        ;; oracle: node id -> string; the history's current node must hold the text's string.
        (define s0 (random-text-string rng 30))
        (let loop ([h empty-history] [t (string->rope s0)] [oracle (hasheqv 0 s0)] [step 0])
          (check-equal? (rope->string t) (hash-ref oracle (history-current h)) (format "run ~a step ~a" run step))
          (when (< step 30)
            (case (random 5 rng)
              [(0 1)
               (define c (changes (rope-length t) (random-specs rng (rope-length t) #:touching? #t)))
               (define t2 (changes-apply c t))
               (define group? (zero? (random 3 rng)))
               (define h2 (history-record h c t #:group? group?))
               ;; A grouped change rewrites the current node's text; a new one is a new node.
               (loop h2 t2 (hash-set oracle (history-current h2) (rope->string t2)) (add1 step))]
              [(2 3)
               (define-values (h2 c _sel) (history-undo h t))
               (if h2
                   (loop h2 (changes-apply c t) oracle (add1 step))
                   (begin (check-false (history-can-undo? h)) (loop h t oracle (add1 step))))]
              [else
               (define kids (history-children h))
               (define child (and (pair? kids) (zero? (random 2 rng)) (list-ref kids (random (length kids) rng))))
               (define-values (h2 c _sel) (history-redo h t child))
               (cond
                 [h2 (when child (check-equal? (history-current h2) child))
                     (loop h2 (changes-apply c t) oracle (add1 step))]
                 [else (check-false (history-can-redo? h)) (loop h t oracle (add1 step))])])))))))

(test-case "undo after a new edit keeps the undone branch; redo goes back down the branch last left"
  (define t0 (string->rope "abc"))
  (define (edit h t specs) (let ([c (changes (rope-length t) specs)]) (values (history-record h c t) (changes-apply c t))))
  (define-values (h1 t1) (edit empty-history t0 '((3 3 "d"))))           ; abcd
  (define-values (h2 c2 _s2) (history-undo h1 t1))                            ; abc
  (define t2 (changes-apply c2 t1))
  (define-values (h3 t3) (edit h2 t2 '((0 0 "X"))))                       ; Xabc, a second branch
  (check-equal? (length (history-children h2)) 1)
  (define-values (h4 c4 _s4) (history-undo h3 t3))
  (check-equal? (length (history-children h4)) 2 "both branches are kept")
  (define-values (h5 c5 _s5) (history-redo h4 (changes-apply c4 t3)))
  (check-equal? (rope->string (changes-apply c5 (changes-apply c4 t3))) "Xabc" "redo takes the branch last left")
  (define-values (h6 c6 _s6) (history-redo h4 (changes-apply c4 t3) (car (history-children h4))))
  (check-equal? (rope->string (changes-apply c6 (changes-apply c4 t3))) "abcd" "or the one named"))

(test-case "grouped typing is one undo step, and selections come back"
  (define t0 (string->rope ""))
  (define-values (h t)
    (for/fold ([h empty-history] [t t0]) ([ch (in-string "hello")] [i (in-naturals)])
      (define c (changes (rope-length t) (list (list i i (string ch)))))
      (values (history-record h c t #:group? #t #:selection-before (caret i) #:selection-after (caret (add1 i)))
              (changes-apply c t))))
  (check-equal? (history-node-count h) 2)
  (define-values (h2 c sel) (history-undo h t))
  (check-equal? (rope->string (changes-apply c t)) "")
  (check-equal? sel (caret 0))
  (define-values (h3 c3 sel3) (history-redo h2 (changes-apply c t)))
  (check-equal? sel3 (caret 5)))

(test-case "steps carried through a program's changes: every node holds what it should (#161)"
  ;; Every character is one of a kind: the opened document's, one the person typed or one a program did. So
  ;; what a node's document holds is known without the engine: what was opened and what the program typed, less
  ;; what the program deleted, and less or more what the steps from the root to that node deleted or typed.
  (parameterize ([rope-chunk-max 16])
    (run-property "carried history" #:seed 161 #:runs 400
      (lambda (rng run)
        (define next (box #x4E00))
        (define (fresh! n) (begin0 (build-string n (lambda (i) (integer->char (+ (unbox next) i)))) (set-box! next (+ n (unbox next)))))
        (define (random-change t)
          (changes (rope-length t) (for/list ([s (random-specs rng (rope-length t) #:touching? #t)])
                                     (list (car s) (cadr s) (fresh! (string-length (caddr s)))))))
        (define (typed c) (append* (map (lambda (s) (string->list (caddr s))) (changes-replacements c))))
        (define (deleted c t) (append* (map (lambda (s) (string->list (rope-ref-string t (car s) (cadr s)))) (changes-replacements c))))
        (define s0 (fresh! (random 20 rng)))
        ;; steps: a node's id -> (list parent typed deleted) by the steps from the root to it
        (let loop ([h empty-history] [t (string->rope s0)] [steps (hasheqv 0 (cons '() '()))] [shared (string->list s0)] [gone '()] [step 0])
          (define path (hash-ref steps (history-current h)))
          (define now (string->list (rope->string t)))
          (define (where) (format "run ~a step ~a" run step))
          (check-equal? (sort now char<?)
                        (sort (remove* (append gone (cdr path)) (append shared (car path))) char<?) (where))
          (define opened (filter (lambda (ch) (memv ch now)) (string->list s0)))
          (check-equal? (filter (lambda (ch) (memv ch opened)) now) opened "and in the order it was opened in")
          (when (< step 30)
            (case (random 8 rng)
              [(0 1 2)
               (define c (random-change t))
               (define h2 (history-record h c t #:group? (zero? (random 3 rng))))
               (loop h2 (changes-apply c t)
                     (hash-set steps (history-current h2) (cons (append (typed c) (car path)) (append (deleted c t) (cdr path))))
                     shared gone (add1 step))]
              [(3 4)
               (define c (random-change t))
               (loop (history-map h c t) (changes-apply c t) steps (append (typed c) shared) (append (deleted c t) gone) (add1 step))]
              [(5 6)
               (define-values (h2 c _s) (history-undo h t))
               (check-equal? (and h2 #t) (history-can-undo? h) (where))
               (cond
                 [h2 (define t2 (changes-apply c t))
                     (check-false (changes-empty? c) "an undo does something")
                     ;; and redo gives back exactly what was there
                     (define-values (h3 c3 _s3) (history-redo h2 t2))
                     (check-equal? (rope->string (changes-apply c3 t2)) (rope->string t) (where))
                     (loop h2 t2 steps shared gone (add1 step))]
                 [else (loop h t steps shared gone (add1 step))])]
              [else
               (define kids (history-children h))
               (define child (and (pair? kids) (zero? (random 2 rng)) (list-ref kids (random (length kids) rng))))
               (define-values (h2 c _s) (history-redo h t child))
               (unless child (check-equal? (and h2 #t) (history-can-redo? h) (where)))
               (if h2 (loop h2 (changes-apply c t) steps shared gone (add1 step)) (loop h t steps shared gone (add1 step)))])))))))

(test-case "make-selection checks the index of the main range (#161)"
  (for ([main '(1 -1 #f)])
    (check-exn #rx"make-selection: contract violation" (lambda () (make-selection (list (caret 0)) main)))))

;; #516
(test-case "a selection whose text is replaced has what stands there now; what is typed at its ends stays outside"
  (define (moved from to n . specs) (define r (selection-main (selection-map (selection-single from to) (changes n specs)))) (list (sel-range-anchor r) (sel-range-head r)))
  (check-equal? (moved 4 7 13 '(4 7 "TWO")) '(4 7))
  (check-equal? (moved 7 4 13 '(4 7 "longer")) '(10 4) "a selection made backwards stays so")
  (check-equal? (moved 0 13 13 '(0 13 "all")) '(0 3) "all of the text")
  (check-equal? (moved 4 7 13 '(4 5 "xy")) '(4 8) "only its start is replaced")
  (check-equal? (moved 4 7 13 '(6 7 "xy")) '(4 8) "only its end")
  (check-equal? (moved 4 9 13 '(4 5 "ab") '(8 9 "cd")) '(4 11) "both apart")
  (check-equal? (moved 4 7 13 '(4 4 "xy")) '(6 9)) (check-equal? (moved 4 7 13 '(7 7 "xy")) '(4 7))
  (check-equal? (moved 4 7 13 '(2 4 "xyz")) '(5 8) "what ends where it starts is not it")
  (check-equal? (moved 4 7 13 '(7 9 "xyz")) '(4 7) "nor what starts where it ends")
  (check-equal? (moved 4 7 13 '(4 7 "")) '(4 4))
  (check-equal? (apply = (moved 4 7 13 '(2 9 "xyz"))) #t "it is inside of what was replaced")
  (check-equal? (selection-main (selection-map (selection-cursor 7) (changes 13 '((4 7 "TWO!"))))) (caret 8)))
