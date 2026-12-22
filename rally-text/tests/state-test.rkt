#lang racket/base
;; Layer 4: states, transactions and the four ways extensions take part, tested without a window,
;; as §4.4 promises: build a state, apply transactions, check the result against a string oracle.
(require rackunit racket/list "../main.rkt" "gen.rkt")

(define mark-word (effect-type 'mark-word #:map (lambda (v c) (cons (changes-map-pos c (car v) #:side 'after) (changes-map-pos c (cdr v))))))

(test-case "a state and a transaction"
  (define s (make-editor-state "hello" #:selection (selection-cursor 5)))
  (define tr (make-transaction s #:changes '((5 5 " world")) #:annotations (list (cons user-event-annotation 'typing))))
  (define s2 (apply-transaction s tr))
  (check-equal? (editor-state-string s2) "hello world")
  (check-equal? (editor-state-string s) "hello" "the old state is unchanged")
  (check-equal? (selection-main (editor-state-selection s2)) (caret 11) "the caret moved past the typing")
  (check-equal? (transaction-annotation tr user-event-annotation) 'typing)
  (check-true (transaction-doc-changed? tr))
  (define s3 (apply-transaction s2 (make-transaction s2 #:selection (selection-single 0 5))))
  (check-equal? (selection-main (editor-state-selection s3)) (sel-range 0 5))
  (check-exn #rx"not inside" (lambda () (make-transaction s #:selection (selection-cursor 9))))
  (check-exn #rx"another length" (lambda () (apply-transaction s2 tr))))

(test-case "state fields: an initial value and a pure update, in order"
  (define edits (state-field 'edits #:init 0 #:update (lambda (n tr s) (if (transaction-doc-changed? tr) (add1 n) n))))
  (define len-seen (state-field 'len #:init (lambda (s) (editor-state-length s))
                                #:update (lambda (old tr s) (list (editor-state-length s) (state-field-ref s edits)))))
  (define s (make-editor-state "abc" #:extensions (list edits len-seen)))
  (check-equal? (state-field-ref s len-seen) 3)
  (define s2 (apply-transaction s (make-transaction s #:changes '((0 1 "")))))
  (check-equal? (state-field-ref s2 edits) 1)
  (check-equal? (state-field-ref s2 len-seen) '(2 1) "a field sees the new text and the fields before it")
  (check-exn #rx"no such field" (lambda () (state-field-ref (make-editor-state "") edits))))

(test-case "reconfiguring: a field that stays keeps its value, a new one starts, a removed one is gone"
  (define a (state-field 'a #:init 0 #:update (lambda (n tr s) (add1 n))))
  (define b (state-field 'b #:init 'fresh #:update (lambda (v tr s) v)))
  (define s (apply-transaction (make-editor-state "x" #:extensions (list a)) (make-transaction (make-editor-state "x" #:extensions (list a)))))
  (define s2 (state-reconfigure s (list a b)))
  (check-equal? (state-field-ref s2 a) 1)
  (check-equal? (state-field-ref s2 b) 'fresh)
  (check-exn #rx"no such field" (lambda () (state-field-ref (state-reconfigure s2 (list b)) a))))

(test-case "a transaction filter may refuse, or change, a transaction; listeners run after it commits"
  ;; "Don't type inside a signed clause": 0..6 is read-only.
  (define (touches-clause? tr) (for/or ([r (changes-replacements (transaction-changes tr))]) (and (< (car r) 6) (> (cadr r) 0))))
  (define read-only (transaction-filter 'clause (lambda (s tr) (and (not (touches-clause? tr)) tr))))
  ;; Upper-cases what is typed.
  (define shout (transaction-filter 'shout
                  (lambda (s tr)
                    (make-transaction s #:changes (for/list ([r (changes-replacements (transaction-changes tr))])
                                                    (list (car r) (cadr r) (string-upcase (caddr r))))))))
  (define seen '())
  (define log (transaction-listener 'log (lambda (old new tr) (set! seen (cons (editor-state-string new) seen)))))
  (define boom (transaction-listener 'boom (lambda (old new tr) (error "a listener failed"))))
  (define s (make-editor-state "SIGNED rest" #:extensions (list read-only shout boom log)))
  (check-false (state-dispatch s (make-transaction s #:changes '((2 3 "x")))) "refused")
  (check-equal? seen '() "no listener runs for a refused transaction")
  ;; The failing listener's error is logged; a logger of the test's own keeps it out of the output.
  (define logged (make-logger))
  (define r (make-log-receiver logged 'error))
  (define s2 (parameterize ([current-logger logged]) (state-dispatch s (make-transaction s #:changes '((11 11 " ok"))))))
  (check-regexp-match #rx"listener boom: a listener failed" (vector-ref (sync r) 1))
  (check-equal? (editor-state-string s2) "SIGNED rest OK")
  (check-equal? seen '("SIGNED rest OK") "a listener that raises does not stop the others")
  ;; state-dispatch/filtered also gives the transaction that applied: the rewrite, not the one asked for
  (define-values (s3 tr3) (state-dispatch/filtered s (make-transaction s #:changes '((11 11 " ok")))))
  (check-equal? (editor-state-string s3) "SIGNED rest OK")
  (check-equal? (changes-replacements (transaction-changes tr3)) '((11 11 " OK")))
  (define-values (s4 tr4) (state-dispatch/filtered s (make-transaction s #:changes '((2 3 "x")))))
  (check-false s4) (check-false tr4))

(test-case "decoration providers read the state"
  (define spelling (state-field 'spelling #:init empty-decoration-set
                                #:update (lambda (set tr s)
                                           (define set2 (decoration-set-map set (transaction-changes tr)))
                                           (for/fold ([set2 set2]) ([e (transaction-effects tr)] #:when (effect-of? e mark-word))
                                             (decoration-set-add set2 (decoration-mark (car (effect-value e)) (cdr (effect-value e)) 'misspelled))))))
  (define provider (decoration-provider 'spelling (lambda (s) (state-field-ref s spelling))))
  (define s (make-editor-state "teh cat" #:extensions (list spelling provider)))
  (define s2 (apply-transaction s (make-transaction s #:effects (list (effect mark-word (cons 0 3))))))
  (define s3 (apply-transaction s2 (make-transaction s2 #:changes '((0 0 "the ")))))
  (check-equal? (map decoration-from (state-decorations-in s3 0 20)) '(4))
  (check-equal? (map car (state-decorations s3)) '(spelling)))

(test-case "effects map through a change set by their type's map"
  (define e (effect mark-word (cons 2 4)))
  (check-equal? (effect-value (effect-map e (changes 6 '((0 0 "xx"))))) (cons 4 6))
  (define plain (effect (effect-type 'plain) 'v))
  (check-eq? (effect-map plain (changes 6 '((0 0 "xx")))) plain))

(test-case "text properties live beside the text, set by effects and mapped through changes"
  (define s (make-editor-state "see the note"))
  (define s2 (apply-transaction s (make-transaction s #:effects (list (effect set-property-effect (list 8 12 'link "note.md"))))))
  (check-equal? (property-set-at (editor-state-properties s2) 9) (hash 'link "note.md"))
  (define s3 (apply-transaction s2 (make-transaction s2 #:changes '((0 0 "please ")))))
  (check-equal? (property-set-at (editor-state-properties s3) 16) (hash 'link "note.md"))
  (define s4 (apply-transaction s3 (make-transaction s3 #:effects (list (effect remove-property-effect (list 0 19 'link))))))
  (check-equal? (property-set->list (editor-state-properties s4)) '()))

(define (typing s at str time)
  (make-transaction s #:changes (list (list at at str)) #:annotations (list (cons user-event-annotation 'typing) (cons time-annotation time))))

(test-case "undo and redo through the history extension; typing groups, a pause or a paste does not"
  (define s0 (make-editor-state "" #:extensions (list history-field)))
  (define s1 (for/fold ([s s0]) ([c (in-string "abc")] [i (in-naturals)]) (apply-transaction s (typing s i (string c) (* i 100)))))
  (define s2 (apply-transaction s1 (typing s1 3 "d" 5000)))            ; after a pause: a new step
  (define s3 (apply-transaction s2 (make-transaction s2 #:changes '((4 4 "PASTE")) #:annotations (list (cons user-event-annotation 'paste)))))
  (check-equal? (editor-state-string s3) "abcdPASTE")
  (define (undo s) (apply-transaction s (undo-transaction s)))
  (define (redo s) (apply-transaction s (redo-transaction s)))
  (check-equal? (map editor-state-string (list (undo s3) (undo (undo s3)) (undo (undo (undo s3))))) '("abcd" "abc" ""))
  (check-false (undo-transaction (undo (undo (undo s3)))))
  (check-equal? (editor-state-string (redo (redo (undo (undo s3))))) "abcdPASTE")
  (check-equal? (selection-main (editor-state-selection (undo (undo s3)))) (caret 3) "undo puts the selection back")
  ;; Typing after an undo starts a branch; the undone step is still there.
  (define b (apply-transaction (undo s3) (typing (undo s3) 0 "X" 9000)))
  (check-equal? (editor-state-string b) "Xabcd")
  (define back (undo b))
  (check-equal? (length (history-children (state-history back))) 2)
  (check-equal? (editor-state-string (apply-transaction back (redo-transaction back (car (history-children (state-history back)))))) "abcdPASTE"))

(test-case "a change kept out of undo stays, and undo takes back the person's own steps (#161)"
  (define (undo s) (apply-transaction s (undo-transaction s)))
  (define (redo s) (apply-transaction s (redo-transaction s)))
  (define (program s . specs) (apply-transaction s (make-transaction s #:changes specs #:annotations (list (cons add-to-history-annotation #f)))))
  (define (type s at str time) (apply-transaction s (typing s at str time)))
  (define s0 (make-editor-state "one two" #:selection (selection-cursor 7) #:extensions (list history-field)))
  (define s1 (type s0 7 " three" 0))
  ;; before what was typed, inside it, and over a part of it
  (define s2 (program s1 '(0 3 "ONE!") '(10 10 "<>") ))
  (check-equal? (editor-state-string s2) "ONE! two th<>ree")
  (check-equal? (editor-state-string (undo s2)) "ONE! two<>")
  (check-equal? (selection-main (editor-state-selection (undo s2))) (caret 10)
                "the caret goes back to where it was, past what the program put there")
  (check-equal? (editor-state-string (redo (undo s2))) "ONE! two th<>ree")
  (check-equal? (editor-state-string (undo (program s1 '(5 9 "")))) "one t")
  ;; a program that deletes all that was typed leaves no step to undo, and the one before is next
  (define s3 (program (type s1 13 "!" 5000) '(13 14 "")))
  (check-equal? (editor-state-string (undo s3)) "one two")
  (check-false (undo-transaction (program s1 '(7 13 ""))))
  ;; typing goes on as one step around a program's change
  (define s4 (type (program (type s0 7 "a" 0) '(0 0 "> ")) 10 "b" 100))
  (check-equal? (editor-state-string s4) "> one twoab")
  (check-equal? (editor-state-string (undo s4)) "> one two")
  (check-false (undo-transaction (undo s4)))
  ;; what was undone can still be redone
  (check-equal? (editor-state-string (redo (program (undo s1) '(0 4 "")))) "two three"))

(test-case "random transactions with undo, redo, markers and decorations agree with the oracles"
  (run-property "state" #:runs 120
    (lambda (rng run)
      (define s0 (random-text-string rng 30))
      (define len0 (string-length s0))
      (define marks (state-field 'marks
                                 #:init (for/fold ([ms empty-marker-set]) ([k 5]) (marker-set-add ms k (random-pos rng len0) #:side (random-side rng)))
                                 #:update (lambda (ms tr s) (marker-set-map ms (transaction-changes tr)))))
      (define decos (state-field 'decos
                                 #:init (decoration-set (for/list ([k 5]) (decoration-widget (random-pos rng len0) k)))
                                 #:update (lambda (d tr s) (decoration-set-map d (transaction-changes tr)))))
      (define provider (decoration-provider 'decos (lambda (s) (state-field-ref s decos))))
      ;; The oracles: the string at each history node; markers and widgets by the character-id map,
      ;; through every transaction, undo and redo included (they are change sets like any other).
      (let loop ([st (make-editor-state s0 #:extensions (list history-field marks decos provider))]
                 [strings (hasheqv 0 s0)] [step 0])
        (check-equal? (editor-state-string st) (hash-ref strings (history-current (state-history st))) (format "run ~a step ~a" run step))
        (when (< step 25)
          (define len (editor-state-length st))
          (define tr
            (case (random 4 rng)
              [(0 1) (make-transaction st #:changes (random-specs rng len #:touching? #t)
                                       #:annotations (list (cons user-event-annotation (if (zero? (random 2 rng)) 'typing 'paste))
                                                           (cons time-annotation (* step 100))))]
              [(2) (undo-transaction st)]
              [else (redo-transaction st)]))
          (cond
            [(not tr) (loop st strings (add1 step))]
            [else
             (define reps (changes-replacements (transaction-changes tr)))
             (define oracle (id-map len reps))
             (define st2 (apply-transaction st tr))
             (for ([p (marker-set->list (state-field-ref st marks))])
               (check-equal? (marker-set-position (state-field-ref st2 marks) (car p))
                             (oracle (marker-pos (cdr p)) (marker-side (cdr p))) (format "run ~a step ~a marker ~a" run step (car p))))
             (define expected-widgets
               (sort (for/list ([d (decoration-set->list (state-field-ref st decos))]
                                #:unless (for/or ([r reps]) (< (car r) (decoration-from d) (cadr r))))
                       (cons (decoration-spec d) (oracle (decoration-from d) 'before)))
                     < #:key car))
             (check-equal? (sort (for/list ([d (state-decorations-in st2 0 (editor-state-length st2))]) (cons (decoration-spec d) (decoration-from d))) < #:key car)
                           expected-widgets)
             (check-equal? (editor-state-string st2) (apply-specs (editor-state-string st) reps))
             (loop st2 (hash-set strings (history-current (state-history st2)) (editor-state-string st2)) (add1 step))]))))))

(test-case "an error names the function that was called (#161)"
  (define s (make-editor-state "abc"))
  (check-exn #rx"^make-editor-state:" (lambda () (make-editor-state "" #:extensions '(no))))
  (check-exn #rx"^state-reconfigure:" (lambda () (state-reconfigure s '(no))))
  (check-exn #rx"^state-history:" (lambda () (state-history s)))
  (check-exn #rx"^undo-transaction:" (lambda () (undo-transaction s)))
  (check-exn #rx"^redo-transaction:" (lambda () (redo-transaction s)))
  (check-exn #rx"^history-boundary-transaction:" (lambda () (history-boundary-transaction s))))
