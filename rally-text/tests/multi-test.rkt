#lang racket/base
;; Several selections as pure operations (multi.rkt): the unit cases, then the properties of the
;; wave 4 brief: n ranges typed into equal n single edits composed; undo restores every range and the
;; text; ranges an edit brings together merge.
(require rackunit racket/list racket/string "../main.rkt" "gen.rkt")

(define (ranges-of s) (for/list ([r (selection-ranges (editor-state-selection s))]) (cons (sel-range-from r) (sel-range-to r))))
(define (typing-anns t) (list (cons user-event-annotation 'typing) (cons time-annotation t)))

;; A random selection of up to n ranges in a document of length len (merged, so maybe fewer).
(define (random-selection rng len [n 5])
  (define rs (for/list ([_ (in-range (add1 (random n rng)))])
               (define a (random-pos rng len))
               (case (random 3 rng)
                 [(0) (caret a)]
                 [else (let ([b (random-pos rng len)]) (if (zero? (random 2 rng)) (sel-range a b) (sel-range b a)))])))
  (make-selection rs (random (length rs) rng)))

;; The invariant make-selection promises: sorted, and nothing overlapping or touching a caret.
(define (check-normal sel)
  (for ([a (in-list (selection-ranges sel))] [b (in-list (cdr (selection-ranges sel)))])
    (check-true (< (sel-range-from a) (sel-range-from b)) "sorted")
    (if (or (sel-range-empty? a) (sel-range-empty? b))
        (check-true (< (sel-range-to a) (sel-range-from b)) "a caret does not touch another range")
        (check-true (<= (sel-range-to a) (sel-range-from b)) "no overlap")))
  (check-true (< -1 (selection-main-index sel) (selection-count sel))))

(test-case "selection helpers: drop, range-at, main, update, strings"
  (define s (make-selection (list (sel-range 0 2) (caret 4) (sel-range 6 9)) 1))
  (check-equal? (selection-count s) 3)
  (check-equal? (selection-range-at s 1) 0)
  (check-equal? (selection-range-at s 2) 0 "an edge counts")
  (check-equal? (selection-range-at s 4) 1)
  (check-false (selection-range-at s 3))
  (define d0 (selection-drop s 0))
  (check-equal? (selection-ranges d0) (list (caret 4) (sel-range 6 9)))
  (check-equal? (selection-main-index d0) 0 "the main range stays main when an earlier one goes")
  (define d1 (selection-drop s 1))
  (check-equal? (selection-main-index d1) 0 "the main one dropped: the one before it")
  (check-equal? (selection-main-index (selection-drop s 2)) 1)
  (check-exn #rx"at least one" (lambda () (selection-drop (selection-cursor 3) 0)))
  (check-exn #rx"index" (lambda () (selection-drop s 3)))
  (check-equal? (selection-main-index (selection-set-main s 2)) 2)
  (check-equal? (selection-ranges (selection-update s (lambda (r i) (caret (add1 (sel-range-to r))))))
                (list (caret 3) (caret 5) (caret 10)))
  ;; update merges what comes together, and the main one stays main
  (define u (selection-update (make-selection (list (caret 1) (caret 3) (caret 7)) 2)
                              (lambda (r i) (caret (+ (sel-range-head r) (if (< i 2) (- 3 (sel-range-head r)) 0))))))
  (check-equal? (selection-ranges u) (list (caret 3) (caret 7)))
  (check-equal? (selection-main-index u) 1)
  (check-equal? (selection-strings (string->rope "abcdefghij") s) '("ab" "" "ghi")))

(test-case "typing into every range: one transaction, one undo step, a caret after each"
  (define s (make-editor-state "one two three" #:extensions (list (history-extension))
                               #:selection (make-selection (list (caret 3) (caret 7) (caret 13)) 0)))
  (define s2 (state-dispatch s (multi-insert-transaction s "!" #:annotations (typing-anns 0))))
  (check-equal? (editor-state-string s2) "one! two! three!")
  (check-equal? (ranges-of s2) '((4 . 4) (9 . 9) (16 . 16)))
  (check-equal? (selection-main-index (editor-state-selection s2)) 0)
  ;; typing again joins the same step (500 ms); every caret still gets its own text
  (define s3 (state-dispatch s2 (multi-insert-transaction s2 "?" #:annotations (typing-anns 100))))
  (check-equal? (editor-state-string s3) "one!? two!? three!?")
  (define-values (undone) (apply-transaction s3 (undo-transaction s3)))
  (check-equal? (editor-state-string undone) "one two three" "one undo step undoes both keystrokes")
  (check-equal? (editor-state-selection undone) (editor-state-selection s) "every caret is back")
  (define redone (apply-transaction undone (redo-transaction undone)))
  (check-equal? (editor-state-string redone) "one!? two!? three!?")
  (check-equal? (editor-state-selection redone) (editor-state-selection s3)))

(test-case "typing over ranges replaces each; a list gives each its own piece"
  (define s (make-editor-state "aa bb cc" #:selection (make-selection (list (sel-range 0 2) (sel-range 6 3) (sel-range 6 8)) 1)))
  ;; 3..6 (backwards) and 6..8 touch but are both ranges: three of them
  (check-equal? (selection-count (editor-state-selection s)) 3)
  (define s2 (apply-transaction s (multi-insert-transaction s "X")))
  (check-equal? (editor-state-string s2) "X XX")
  (check-equal? (ranges-of s2) '((1 . 1) (3 . 3) (4 . 4)))
  (check-equal? (selection-main-index (editor-state-selection s2)) 1)
  (define s3 (apply-transaction s (multi-insert-transaction s '("1" "22" "333"))))
  (check-equal? (editor-state-string s3) "1 22333")
  (check-exn #rx"one string per range" (lambda () (multi-insert-transaction s '("1")))))

(test-case "multi-edit: select modes, no-edit ranges move with the text, edits coalesce"
  (define sel (make-selection (list (sel-range 2 4) (caret 8) (caret 10)) 2))
  ;; Format-like: wrap the first range, keep it selected; leave the caret at 8 alone; type at 10.
  (define-values (cs sel2)
    (multi-edit 12 sel (list (range-edit 2 4 "[cd]" #:select 'select) #f (range-edit 10 10 "Z"))))
  (check-equal? (changes-replacements cs) '((2 4 "[cd]") (10 10 "Z")))
  (check-equal? (selection-ranges sel2) (list (sel-range 2 6) (caret 10) (caret 13)))
  (check-equal? (selection-main-index sel2) 2)
  ;; 'start leaves the caret before the insertion
  (define-values (cs3 sel3) (multi-edit 12 sel (list (range-edit 2 4 "ab" #:select 'start) #f #f)))
  (check-equal? (selection-ranges sel3) (list (caret 2) (caret 8) (caret 10)))
  ;; two Backspaces whose ranges overlap are one deletion
  (define-values (cs4 sel4)
    (multi-edit 12 (make-selection (list (caret 5) (caret 6)) 1) (list (list 3 5 "") (list 4 6 ""))))
  (check-equal? (changes-replacements cs4) '((3 6 "")))
  (check-equal? (selection-ranges sel4) (list (caret 3)))
  (check-equal? (selection-main-index sel4) 0)
  (check-exn #rx"one edit" (lambda () (multi-edit 12 sel (list #f))))
  (check-exn #rx"from" (lambda () (range-edit 5 2 ""))))

(test-case "carets that an edit brings together merge"
  (define s (make-editor-state "abcdef" #:selection (make-selection (list (caret 1) (caret 2) (caret 4)) 1)))
  ;; Backspace at each caret: [0,1] [1,2] [3,4] touch but do not overlap, so three deletions
  (define tr (multi-transaction s (lambda (r i) (range-edit (max 0 (sub1 (sel-range-from r))) (sel-range-from r) ""))))
  (define s2 (apply-transaction s tr))
  (check-equal? (editor-state-string s2) "cef")
  (check-equal? (ranges-of s2) '((0 . 0) (1 . 1)) "the first two carets are one now")
  (check-equal? (selection-main-index (editor-state-selection s2)) 0 "the main caret was in the merge")
  ;; a caret sitting inside text another range's edit removes goes to where the text was, and merges
  (define s3 (make-editor-state "abcdef" #:selection (make-selection (list (sel-range 1 4) (caret 5)) 1)))
  (define s4 (apply-transaction s3 (multi-transaction s3 (lambda (r i) (if (zero? i) (range-edit 1 4 "") #f)))))
  (check-equal? (editor-state-string s4) "aef")
  (check-equal? (ranges-of s4) '((1 . 1) (2 . 2)) "a caret that was outside the deleted text stays its own: 1 and 2")
  (define s5 (apply-transaction s3 (multi-transaction s3 (lambda (r i) (if (zero? i) (range-edit 1 5 "") #f)))))
  (check-equal? (ranges-of s5) '((1 . 1)) "the caret was in the deleted text: one caret"))

(test-case "every match of a string"
  (define t (string->rope "Cat cat concat CAT cat."))
  (check-equal? (text-find-all t "cat") '((4 . 7) (11 . 14) (19 . 22)))
  (check-equal? (text-find-all t "cat" #:case-sensitive? #f) '((0 . 3) (4 . 7) (11 . 14) (15 . 18) (19 . 22)))
  (check-equal? (text-find-all t "cat" #:case-sensitive? #f #:whole-word? #t) '((0 . 3) (4 . 7) (15 . 18) (19 . 22)))
  (check-equal? (text-find-all t "cat" #:case-sensitive? #f #:within '(4 . 19)) '((4 . 7) (11 . 14) (15 . 18)))
  (check-equal? (text-find-all (string->rope "aaaa") "aa") '((0 . 2) (2 . 4)) "not overlapping")
  (check-equal? (text-find-all t "") '())
  (check-equal? (text-find-all (string->rope "Straße STRASSE") "straße" #:case-sensitive? #f) '((0 . 6)) "folds by character, offsets exact")
  (define sel (selection-select-matches t "cat" #:case-sensitive? #f #:near 10))
  (check-equal? (selection-count sel) 5)
  (check-equal? (selection-main-index sel) 2 "the first match at or after 10")
  (check-equal? (selection-main-index (selection-select-matches t "cat" #:near 99)) 0 "wraps to the first")
  (check-false (selection-select-matches t "dog"))
  ;; every match as a transaction: replace them all, as one step
  (define s (make-editor-state "x cat y cat" #:extensions (list (history-extension))
                               #:selection (selection-select-matches (string->rope "x cat y cat") "cat")))
  (define s2 (state-dispatch s (multi-insert-transaction s "dog")))
  (check-equal? (editor-state-string s2) "x dog y dog")
  (check-equal? (editor-state-string (apply-transaction s2 (undo-transaction s2))) "x cat y cat")
  (check-equal? (editor-state-selection (apply-transaction s2 (undo-transaction s2))) (editor-state-selection s)))

;; ---- properties -----------------------------------------------------------------------------------

(test-case "property: typing into n ranges equals the n single edits composed (text, change set, selection)"
  (run-property "multi typing" #:seed 41
    (lambda (rng run)
      (define str (random-text-string rng 40))
      (define len (string-length str))
      (define sel (random-selection rng len))
      (define ins (random-text-string rng 6))
      (define s (make-editor-state str #:selection sel))
      (define tr (multi-insert-transaction s ins))
      (define rs (selection-ranges sel))
      ;; n single edits, last range first so each is still at its place; each is its own change set
      ;; for the document the one before it gave, and they compose into the multi change set.
      (define singles
        (let loop ([rs (reverse rs)] [cur-len len] [acc '()])
          (cond [(null? rs) (reverse acc)]
                [else (define r (car rs))
                      (define c (changes-single cur-len (sel-range-from r) (sel-range-to r) ins))
                      (loop (cdr rs) (changes-new-length c) (cons c acc))])))
      (define composed (changes-compose* len singles))
      (check-equal? (transaction-changes tr) composed)
      (define s2 (apply-transaction s tr))
      (check-equal? (editor-state-string s2) (apply-specs str (for/list ([r rs]) (list (sel-range-from r) (sel-range-to r) ins))))
      ;; the same text by dispatching the single edits one after the other
      (define s-single
        (for/fold ([st (make-editor-state str)]) ([r (reverse rs)])
          (define tr1 (make-transaction st #:changes (list (list (sel-range-from r) (sel-range-to r) ins))))
          (apply-transaction st tr1)))
      (check-equal? (editor-state-string s2) (editor-state-string s-single))
      ;; a caret after each typed text, the oracle's offsets
      (define expect
        (for/fold ([acc '()] [delta 0] #:result (reverse acc)) ([r rs])
          (define end (+ (sel-range-from r) delta (string-length ins)))
          (values (cons end acc) (+ delta (- (string-length ins) (- (sel-range-to r) (sel-range-from r)))))))
      (check-equal? (map sel-range-head (selection-ranges (editor-state-selection s2))) (remove-duplicates expect)
                    "a caret after each typed text; deleting carets that land together are one")
      (check-normal (editor-state-selection s2)))))

(test-case "property: undo restores the text and every range; redo goes back"
  (run-property "multi undo" #:seed 42
    (lambda (rng run)
      (define str (random-text-string rng 40))
      (define sel (random-selection rng (string-length str)))
      (define s0 (make-editor-state str #:selection sel #:extensions (list (history-extension))))
      ;; a few multi-edits, each its own step (no time: never joined), the selection moves each time
      (define states
        (for/fold ([sts (list s0)]) ([k (in-range (add1 (random 3 rng)))])
          (define s (car sts))
          (define ins (random-text-string rng 5))
          (define mode (random 3 rng))
          (define tr
            (case mode
              [(0) (multi-insert-transaction s ins)]
              [(1) (multi-transaction s (lambda (r i) (range-edit (sel-range-from r) (sel-range-to r) ins #:select 'select)))]
              [else (multi-transaction s (lambda (r i) (range-edit (max 0 (- (sel-range-from r) 1)) (sel-range-to r) "")))]))
          (if (transaction-doc-changed? tr) (cons (apply-transaction s tr) sts) sts))) ; an edit of nothing is no undo step
      ;; undo step by step: each state before comes back, text and selection
      (define back
        (for/fold ([cur (car states)]) ([prev (cdr states)])
          (define u (undo-transaction cur))
          (check-not-false u)
          (define s (apply-transaction cur u))
          (check-equal? (editor-state-string s) (editor-state-string prev))
          (check-equal? (editor-state-selection s) (editor-state-selection prev))
          s))
      (check-equal? (editor-state-string back) str)
      (check-equal? (editor-state-selection back) sel)
      (check-false (undo-transaction back))
      ;; and redo to the end
      (define fwd
        (for/fold ([cur back]) ([next (reverse (cdr (reverse (reverse states))))] [i (in-naturals)])
          (apply-transaction cur (redo-transaction cur))))
      (check-equal? (editor-state-string fwd) (editor-state-string (car states)))
      (check-equal? (editor-state-selection fwd) (editor-state-selection (car states))))))

(test-case "property: ranges an edit brings together merge; the result is always a normal selection"
  (run-property "multi merge" #:seed 43
    (lambda (rng run)
      (define str (random-text-string rng 30))
      (define len (string-length str))
      (define sel (random-selection rng len 7))
      (define s (make-editor-state str #:selection sel))
      ;; Backspace-like or Delete-like at every range: edits may overlap and are coalesced.
      (define back? (zero? (random 2 rng)))
      (define n-back (add1 (random 3 rng)))
      (define tr (multi-transaction s (lambda (r i)
                                        (if (and (sel-range-empty? r) back?)
                                            (range-edit (max 0 (- (sel-range-from r) n-back)) (sel-range-to r) "")
                                            (range-edit (sel-range-from r) (min len (+ (sel-range-to r) (if (sel-range-empty? r) n-back 0))) "")))))
      (define s2 (apply-transaction s tr))
      (check-normal (editor-state-selection s2))
      (check-true (selection-length-ok? (editor-state-selection s2) (editor-state-length s2)))
      (check-true (<= (selection-count (editor-state-selection s2)) (selection-count sel)))
      ;; the text is the oracle's: the union of the deleted ranges removed
      (define deleted (make-vector len #f))
      (for ([r (selection-ranges sel)])
        (define-values (f t)
          (if (and (sel-range-empty? r) back?)
              (values (max 0 (- (sel-range-from r) n-back)) (sel-range-to r))
              (values (sel-range-from r) (min len (+ (sel-range-to r) (if (sel-range-empty? r) n-back 0))))))
        (for ([k (in-range f t)]) (vector-set! deleted k #t)))
      (check-equal? (editor-state-string s2)
                    (list->string (for/list ([c (in-string str)] [k (in-naturals)] #:unless (vector-ref deleted k)) c)))
      ;; every caret is a caret (nothing was inserted), and two that landed on one place are one
      (check-true (andmap sel-range-empty? (selection-ranges (editor-state-selection s2)))))))

(test-case "property: selecting matches equals the regexp oracle, and replacing them all is one undo step"
  (run-property "multi matches" #:seed 44
    (lambda (rng run)
      (define str (string-append* (for/list ([_ (in-range (random 40 rng))]) (vector-ref (vector "a" "b" "ab" " " "A" "\n") (random 6 rng)))))
      (define q (vector-ref (vector "a" "ab" "b a" "aa" "A") (random 5 rng)))
      (define t (string->rope str))
      (define expect (map (lambda (p) (cons (car p) (cdr p))) (regexp-match-positions* (regexp (regexp-quote q)) str)))
      (check-equal? (text-find-all t q) expect)
      (define sel (selection-select-matches t q))
      (check-equal? (and sel (map (lambda (r) (cons (sel-range-from r) (sel-range-to r))) (selection-ranges sel)))
                    (and (pair? expect) expect))
      (when sel
        (check-normal sel)
        (check-equal? (selection-strings t sel) (for/list ([_ expect]) q))
        (define s (make-editor-state str #:selection sel #:extensions (list (history-extension))))
        (define s2 (state-dispatch s (multi-insert-transaction s "<>")))
        (check-equal? (editor-state-string s2) (string-replace str q "<>"))
        (define u (apply-transaction s2 (undo-transaction s2)))
        (check-equal? (editor-state-string u) str)
        (check-equal? (editor-state-selection u) sel)))))

(test-case "typing keeps its user event beside other annotations, unless they have one (#161)"
  (define s (make-editor-state "abc"))
  (define (event anns) (transaction-annotation (multi-insert-transaction s "x" #:annotations anns) user-event-annotation 'none))
  (check-equal? (event '()) 'typing)
  (check-equal? (event (list (cons time-annotation 5))) 'typing)
  (check-equal? (transaction-annotation (multi-insert-transaction s "x" #:annotations (list (cons time-annotation 5))) time-annotation) 5)
  (check-equal? (event (list (cons user-event-annotation 'paste))) 'paste))
