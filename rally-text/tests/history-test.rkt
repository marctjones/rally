#lang racket/base
;; Undo by source (history.rkt, change.rkt, document-changes.rkt; rally #203): queues, undo past other sources'
;; steps, redo, groups, the limit, kinds of change other than text, and text properties. The tree itself, and changes
;; in the background, are in markers-test.rkt and state-test.rkt.
(require rackunit racket/list racket/stream "../main.rkt" (only-in "../changes.rkt" text-string-max) (submod "../history.rkt" private) "gen.rkt")

(define mine person-queue)
(define helper (undo-queue 'helper (lambda (source) (eq? source 'helper))))
(define everyone (undo-queue 'everyone (lambda (source) (memq source '(person helper)))))

;; A document driven by hand: a history and the text it is at.
(struct doc (h t))
(define (start str #:queues [queues (list mine helper everyone)] #:limit [limit #f])
  (doc (make-history #:queues queues #:limit limit) (string->rope str)))
(define (edit d source from to str #:group [group #f] #:label [label #f])
  (define c (changes-single (rope-length (doc-t d)) from to str))
  (doc (history-record (doc-h d) c (doc-t d) #:source source #:group group #:label label
                       #:selection-before (selection-cursor from) #:selection-after (selection-cursor (+ from (string-length str))))
       (changes-apply c (doc-t d))))
(define (move step d q)
  (define-values (h c sel) (step (doc-h d) (doc-t d) #:queue q))
  (and h (doc h (changes-apply c (doc-t d)))))
(define (undo d [q mine]) (move history-undo d q))
(define (redo d [q mine]) (move history-redo d q))
(define (str d) (and d (rope->string (doc-t d))))
(define (undo-at d id [dependents 'refuse] #:source [source 'person])
  (move (lambda (h t #:queue q) (history-undo-at h t id #:dependents dependents #:source source)) d #f))
(define (plan d id [dependents 'refuse]) (history-undo-plan (doc-h d) (doc-t d) id #:dependents dependents))

;; What a program gives is checked (rally #413); an editor state's own path is not, and has the same structures.
(test-case "a history's functions say what is wrong with what they are given"
  (check-exn #rx"^history-record: contract violation" (lambda () (history-record empty-history "no change" 'one)))
  (check-exn #rx"^history-undo: contract violation" (lambda () (history-undo empty-history 'one #:queue 'person)))
  (check-exn #rx"^history-undo-at: contract violation" (lambda () (history-undo-at empty-history 'one 1 #:dependents 'some)))
  (check-pred history? (state-history (make-editor-state "" #:extensions (list history-field)))))

(test-case "a queue is a name and a test; a history keeps what its queues want"
  (check-equal? (undo-queue-name mine) 'person)
  (check-equal? (map undo-queue-name (history-queues empty-history)) '(person))
  (check-equal? (history-limit empty-history) 10000)
  (check-exn #rx"symbol" (lambda () (undo-queue "mine" values)))
  (check-exn #rx"-> any/c" (lambda () (undo-queue 'mine (lambda () #t))))
  (check-exn #rx"non-empty list" (lambda () (make-history #:queues '())))
  (check-exn #rx"one name" (lambda () (make-history #:queues (list mine (undo-queue 'person void)))))
  (check-exn #rx"^history-undo: the history does not keep this queue" (lambda () (history-undo empty-history empty-rope #:queue helper)))
  (check-exn #rx"^history-node-time: .*no such node" (lambda () (history-node-time empty-history 7)))
  ;; nobody's queue wants the program's change: it is in the background
  (define d (edit (edit (start "" #:queues (list mine)) 'person 0 0 "typed") 'program 0 0 "> "))
  (check-equal? (history-node-count (doc-h d)) 2)
  (check-equal? (str (undo d)) "> "))

(test-case "the worked example of the design: five steps by three sources"
  (define numbering (undo-queue 'numbering (lambda (s) (eq? s 'numbering))))
  (define assistant (undo-queue 'assistant (lambda (s) (eq? s 'assistant))))
  (define d
    (let* ([d (start "" #:queues (list mine numbering assistant))]
           [d (edit d 'person 0 0 "Fees are due in 30 days." #:label "Typing")]
           [d (edit d 'numbering 0 0 "4. ")]
           [d (edit d 'assistant 27 27 " Late fees are 1% a month." #:label "Late fees")]
           [d (edit d 'person 42 43 "2" #:label "Typing")])
      (edit d 'person 53 53 " Notice is by email." #:label "Typing")))
  (check-equal? (str d) "4. Fees are due in 30 days. Late fees are 2% a month. Notice is by email.")
  (check-equal? (map (lambda (q) (history-undo-step (doc-h d) #:queue q)) (list mine numbering assistant)) '(5 2 3))
  (check-equal? (history-node-label (doc-h d) (history-undo-step (doc-h d) #:queue assistant)) "Late fees")
  (check-equal? (history-node-source (doc-h d) 2) 'numbering)
  (check-equal? (str (undo d)) "4. Fees are due in 30 days. Late fees are 2% a month.")
  (check-equal? (str (undo (undo d))) "4. Fees are due in 30 days. Late fees are 1% a month.")
  (check-equal? (str (undo (undo (undo d)))) "4.  Late fees are 1% a month.")
  (check-false (undo (undo (undo (undo d)))))
  (define un-numbered (undo d numbering))
  (check-equal? (str un-numbered) "Fees are due in 30 days. Late fees are 2% a month. Notice is by email.")
  (check-equal? (history-node-undoes (doc-h un-numbered)) '(2) "the undo is a step, and says what it undid")
  (check-equal? (history-node-undoes (doc-h un-numbered) 2) '())
  (check-equal? (str (redo un-numbered numbering)) (str d))
  (check-equal? (str (undo d assistant)) "4. Fees are due in 30 days.2 Notice is by email.")
  (check-equal? (str (redo (undo d assistant) assistant)) (str d))
  ;; an older step, with what builds on it (#204)
  (check-equal? (history-steps (doc-h d)) '(5 4 3 2 1))
  (check-equal? (history-steps (doc-h d) #:queue mine) '(5 4 1))
  (define with (plan d 3 'with))
  (check-equal? (list (undo-plan-steps with) (undo-plan-dependents with)) '((4 3) (4)))
  (check-equal? (undo-plan-dependents (plan d 2)) '())
  (check-equal? (undo-plan-dependents (plan d 1)) '())
  (define refused (plan d 3))
  (check-equal? (list (undo-plan-dependents refused) (undo-plan-change refused) (undo-plan-obstacle refused)) '((4) #f #f))
  (check-false (undo-at d 3))
  (define both (undo-at d 3 'with))
  (check-equal? (str both) "4. Fees are due in 30 days. Notice is by email.")
  (check-equal? (history-node-undoes (doc-h both)) '(4 3))
  (check-equal? (history-node-label (doc-h both)) "Late fees" "it is called what the step chosen is")
  (check-equal? (history-steps (doc-h both)) '(5 2 1))
  (check-equal? (history-steps (doc-h both) #:undone? #t) '(5 4 3 2 1))
  (check-equal? (str (redo both)) (str d) "Redo of the one who undid gives both back")
  (check-equal? (str (undo-at d 3 'only)) "4. Fees are due in 30 days.2 Notice is by email.")
  (check-false (plan both 3) "it is undone")
  (check-exn #rx"no such node" (lambda () (plan d 99))))

(test-case "what builds on a step"
  (define (dependents-of d id) (undo-plan-dependents (plan d id)))
  (define d (edit (start "one three") 'person 4 4 "two "))
  (check-equal? (dependents-of (edit d 'helper 5 5 "x") 1) '(2) "typed inside it")
  (check-equal? (dependents-of (edit d 'helper 8 8 "x") 1) '() "typed at its end")
  (check-equal? (dependents-of (edit d 'helper 4 4 "x") 1) '() "typed at its start")
  (check-equal? (dependents-of (edit d 'helper 7 9 "") 1) '(2) "deletes some of it")
  (check-equal? (dependents-of (edit (edit d 'helper 5 5 "xyz") 'helper 6 7 "") 1) '(3 2) "through another")
  (define cut (edit (start "one two three") 'person 4 8 ""))
  (check-equal? (dependents-of (edit cut 'helper 3 5 "") 1) '(2) "removes the place")
  (check-equal? (dependents-of (edit cut 'helper 4 5 "") 1) '() "beside the place")
  ;; one undone is not counted, and what is typed where it was does not build on it
  (check-equal? (dependents-of (undo (edit d 'helper 5 5 "x") helper) 1) '())
  ;; one of a group brings the others of it
  (define g (edit (edit (edit d 'helper 0 0 "a" #:group 'g) 'person 0 0 "b") 'helper 8 8 "x" #:group 'g))
  (check-equal? (dependents-of g 1) '(4 2)))

(test-case "a step says what it relied on"
  (define d (edit (start "") 'person 0 0 "Total 5. "))
  (define c (changes-single 9 9 9 "So it is five."))
  (define d2 (doc (history-record (doc-h d) c (doc-t d) #:source 'helper #:relies-on '(1)) (changes-apply c (doc-t d))))
  (check-equal? (history-node-relies-on (doc-h d2)) '(1))
  (check-equal? (undo-plan-dependents (plan d2 1)) '(2))
  (check-equal? (str (undo-at d2 1 'with)) "")
  (check-exn #rx"no such node" (lambda () (history-record (doc-h d) c (doc-t d) #:relies-on '(7)))))

(define (random-older-run rng run)
  (define first-text "abcdefghij")
  (define d
    (for/fold ([d (start first-text)]) ([i (in-range 8)])
      (define len (rope-length (doc-t d)))
      (define from (random (add1 len) rng))
      (define to (min len (+ from (random 4 rng))))
      (edit d (list-ref '(person helper) (random 2 rng)) from to (make-string (random 3 rng) (integer->char (+ 65 i))))))
  (for ([dependents (in-list '(with only))])
    (define end
      (let loop ([d d])
        (define left (history-steps (doc-h d)))
        (if (null? left) d (loop (undo-at d (list-ref left (random (length left) rng)) dependents)))))
    (check-equal? (str end) first-text (format "run ~a, ~a" run dependents)))
  ;; without the dependents a program takes away only what nothing builds on
  (let loop ([d d])
    (define free (filter (lambda (id) (null? (undo-plan-dependents (plan d id)))) (history-steps (doc-h d))))
    (if (null? free)
        (check-equal? (str d) first-text (format "run ~a, refuse" run))
        (loop (undo-at d (list-ref free (random (length free) rng)))))))
(test-case "every step undone, in any order, gives the start"
  (run-property "older steps" #:runs 300 #:seed 5 random-older-run))

(test-case "each queue undoes and redoes in its own order, and only its own new edit takes Redo away"
  (define d (edit (edit (edit (start "") 'person 0 0 "a") 'helper 1 1 "B") 'person 2 2 "c"))
  (define gone (undo (undo d)))
  (check-equal? (str gone) "B")
  (check-false (undo gone))
  (check-equal? (str (redo gone)) "aB" "the step undone last comes back first")
  (check-equal? (str (redo (redo gone))) "aBc")
  (check-false (redo (redo (redo gone))))
  ;; the helper goes on: the person can still redo, and the helper undo
  (define on (edit gone 'helper 1 1 "D"))
  (check-equal? (str (redo (redo on))) "aBcD")
  (check-equal? (str (undo (redo on) helper)) "aB")
  ;; the person types: nothing to redo, but for the helper
  (define typed (edit (undo gone helper) 'person 0 0 "x"))
  (check-equal? (str typed) "x")
  (check-false (redo typed))
  (check-equal? (str (redo typed helper)) "Bx")
  ;; a step undone through one queue is undone in all
  (check-equal? (str (undo d everyone)) "aB")
  (check-equal? (str (undo (undo d everyone))) "B")
  (check-equal? (str (redo (undo d everyone))) "aBc"))

(test-case "a step undone waits in its place inside another's text"
  ;; "big " is typed inside a step of the person's, both are undone, and a helper writes between
  (define d (edit (edit (start "") 'person 0 0 "hello world") 'person 6 6 "big "))
  (define one (edit (undo d) 'helper 0 0 "> "))
  (check-equal? (str one) "> hello world")
  (define two (undo one))
  (check-equal? (str two) "> ")
  (check-equal? (str (redo (redo two))) "> hello big world"))

(test-case "a deletion of what another typed, both undone, in either order"
  (define d (edit (edit (start "") 'person 0 0 "abcdef") 'helper 0 3 ""))
  (check-equal? (str (undo d)) "")
  (check-equal? (str (redo (undo d))) "def")
  (check-false (undo (undo d) helper) "nothing is left for it to give back")
  (check-equal? (str (undo d helper)) "abcdef")
  (check-equal? (str (undo (undo d helper))) "")
  ;; an edit inside what an undo gave back keeps its place when an older step is undone
  (define e (edit (undo (edit (edit (start "0abc9") 'person 0 0 "p") 'helper 2 5 "") helper) 'helper 3 3 "X"))
  (check-equal? (str e) "p0aXbc9")
  (check-equal? (str (undo e)) "0aXbc9"))

(test-case "a group is one step while nothing comes between, and is undone together when something did"
  (define (stream d text) (edit d 'helper (rope-length (doc-t d)) (rope-length (doc-t d)) text #:group 'run-1))
  (define d (stream (stream (start "") "one ") "two "))
  (check-equal? (history-node-count (doc-h d)) 2)
  (define mixed (stream (edit d 'person 0 0 "me: ") "three"))
  (check-equal? (str mixed) "me: one two three")
  (check-equal? (history-node-count (doc-h mixed)) 4)
  (check-equal? (str (undo mixed helper)) "me: ")
  (check-equal? (history-node-undoes (doc-h (undo mixed helper))) '(3 1))
  (check-equal? (str (redo (undo mixed helper) helper)) "me: one two three")
  (check-equal? (str (undo mixed)) "one two three")
  (define next (edit mixed 'helper 0 0 "!" #:group 'run-2))
  (check-equal? (str (undo next helper)) "me: one two three" "another run is another step"))

;; Found by review: the 'redo was taken back without the older 'undo it answers, and so the person's edit was lost.
(test-case "undoing one source's step leaves what another has redone"
  (define d1 (edit (undo (edit (start "hello") 'person 3 4 "a")) 'helper 5 5 "a"))
  (define redone (redo d1))
  (check-equal? (str redone) "helaoa")
  (check-equal? (str (undo redone helper)) "helao")
  (check-equal? (str (redo (undo redone helper) helper)) "helaoa")
  (check-equal? (str (undo redone)) "helloa")
  (define d2 (redo (edit (undo (edit (start "hello") 'person 0 0 "X")) 'helper 5 5 "!")))
  (check-equal? (str d2) "Xhello!")
  (check-equal? (str (undo d2 helper)) "Xhello"))

;; With few letters, so that equal ones stand side by side: which of them comes back must not be guessed (#258).
(test-case "undo and then redo through one queue gives the same text, whatever came before"
  (for ([seed (in-range 1500)])
    (random-seed seed)
    (define (letters n) (build-string n (lambda (_) (string-ref "ab" (random 2)))))
    (for/fold ([d (start "abba" #:queues (list mine helper))]) ([_ (in-range 14)])
      (define n (rope-length (doc-t d)))
      (define q (if (zero? (random 2)) mine helper))
      (define-values (from r) (values (random (add1 n)) (random 10)))
      (define next-d
        (cond [(< r 6) (define to (min n (+ from (random 4))))
                       (define s (letters (random 4)))
                       (if (and (= from to) (string=? s "")) d (edit d (undo-queue-name q) from to s))]
              [(< r 8) (or (undo d q) d)]
              [else (or (redo d q) d)]))
      (for ([q (in-list (list mine helper))])
        (define u (undo next-d q))
        (check-equal? (and u #t) (history-can-undo? (doc-h next-d) #:queue q))
        (when u (check-equal? (str (redo u q)) (str next-d) (format "seed ~a" seed))))
      next-d)))

(test-case "of two equal characters side by side, Redo brings back the one Undo took (#258)"
  (define bot (undo-queue 'bot (lambda (source) (eq? source 'bot))))
  (define d (edit (undo (edit (edit (start "hello" #:queues (list mine helper bot)) 'helper 0 0 "yz") 'bot 0 1 "yz") bot) 'person 0 1 ""))
  (check-equal? (str d) "zhello")
  (check-equal? (str (undo d helper)) "hello")
  (check-equal? (str (redo (undo d helper) helper)) "zhello")
  ;; also when it was undone, and another edit made, before it was redone
  (define e (edit (redo (edit (undo (edit (start "hello") 'helper 5 5 "z") helper) 'person 5 5 "c") helper) 'helper 4 6 ""))
  (check-equal? (str e) "hellc")
  (check-equal? (str (redo (undo e))) (str e)))

(test-case "the selection to restore is where the undone step was"
  (define d (edit (edit (start "abc") 'person 3 3 "def") 'helper 0 0 ">>"))
  (define-values (h c sel) (history-undo (doc-h d) (doc-t d)))
  (check-equal? (selection-main sel) (caret 5))
  (define-values (h2 c2 sel2) (history-redo h (changes-apply c (doc-t d))))
  (check-equal? (selection-main sel2) (caret 8)))

(test-case "over the limit the oldest steps become part of the start"
  (define d (for/fold ([d (start "" #:limit 3)]) ([c (in-string "abcdef")] [i (in-naturals)]) (edit d 'person i i (string c))))
  (check-equal? (str d) "abcdef")
  (check-equal? (history-node-count (doc-h d)) 4)
  (check-equal? (str (undo (undo (undo d)))) "abc")
  (check-false (undo (undo (undo (undo d)))))
  (check-equal? (str (redo (undo (undo d)))) "abcde")
  ;; an undone step that leaves the record stays undone
  (define e (undo (edit (edit (start "" #:limit 3) 'person 0 0 "a") 'helper 1 1 "B")))
  (check-equal? (str e) "B")
  (define f (edit (edit e 'helper 1 1 "C") 'helper 2 2 "D"))
  (check-equal? (str f) "BCD")
  (check-false (undo f))
  (check-equal? (str (undo (undo f helper) helper)) "B"))

;; ---- other kinds of change ---------------------------------------------------------------------------

;; A whole value replaced: nothing can be told apart, so steps are undone from the last.
(struct swap (new)
  #:methods gen:change
  [(define (change-apply c v) (values (swap-new c) (swap v)))
   (define (change-compose a b [undone #f]) b)])

(test-case "a kind of change that cannot be told from another is undone in order, and says what is in the way"
  (define h (history-record (history-record (make-history #:queues (list mine helper)) (swap 'one) 'none) (swap 'two) 'one #:source 'helper))
  (check-false (history-can-undo? h))
  (check-equal? (history-obstacle h) 2)
  (check-false (history-obstacle h #:queue helper))
  (define-values (none c0 s0) (history-undo h 'two))
  (check-false none)
  (define-values (h2 c sel) (history-undo h 'two #:queue helper))
  (check-equal? (swap-new c) 'one)
  (define-values (h3 c3 sel3) (history-undo h2 'one))
  (check-equal? (swap-new c3) 'none)
  ;; and what no queue wants may be in the way too
  (check-equal? (history-obstacle (history-map (history-record empty-history (swap 'one) 'none) (swap 'x) 'one)) 'background))

;; Without change-compose, steps of one group stay apart.
(struct add (n)
  #:methods gen:change
  [(define (change-apply c v) (values (+ v (add-n c)) (add (- (add-n c)))))
   (define (change-rebase a b [back #f]) (values a b))
   (define (change-empty? c) (zero? (add-n c)))])

(test-case "a kind of change may leave out all but change-apply"
  (define h (for/fold ([h (make-history #:queues (list mine helper))]) ([n '(1 10 100)] [source '(person person helper)] [v '(0 1 11)])
              (history-record h (add n) v #:source source #:group 'g #:selection-after 'here)))
  (check-equal? (history-node-count h) 4)
  (check-equal? (history-children h 1) '(2))
  (define-values (h2 c sel) (history-undo h 111 #:queue helper))
  (check-equal? (add-n c) -100)
  (check-equal? (history-obstacle h) 2 "two steps cannot be taken back as one"))

;; ---- editor states: sources, groups, labels and text properties --------------------------------------

;; #329: a program that edits all day, in one place or in many, leaves little to pass.
(test-case "few changes wait for the next undo, however many a program made"
  (define (program n edit-at)     ; -> the document after the person typed "me" and the program made n edits
    (for/fold ([d (edit (start (make-string 5000 #\a) #:queues (list mine)) 'person 0 0 "me")]) ([i (in-range n)])
      (define-values (from to new) (edit-at i))
      (edit d 'program from to new)))
  (for ([edit-at (list (lambda (i) (values (+ 10 i) (+ 10 i) "x")) (lambda (i) (define p (+ 10 (* 3 i))) (values p p "x"))
                       (lambda (i) (values 10 11 "")) (lambda (i) (define p (+ 10 (* 3 i))) (values p (add1 p) "bc")))]
        [most '(11 11 11 200)])
    (define d (program 1000 edit-at))
    (check-true (<= 1 (waiting (doc-h d)) most) (format "~a wait" (waiting (doc-h d))))
    (define u (undo d))
    (check-equal? (str u) (substring (str d) 2))
    (check-equal? (str (redo u)) (str d))))

;; #223: a menu bar asks after every frame, while others' steps come. rebases: how many were asked of the kind.
(define rebases 0)
(struct counted (n)
  #:methods gen:change
  [(define (change-apply c v) (values (+ v (counted-n c)) (counted (- (counted-n c)))))
   (define (change-rebase a b [back #f]) (set! rebases (add1 rebases)) (values a b))
   (define (change-empty? c) (zero? (counted-n c)))])

(test-case "whether there is something to undo is brought up to date by a step, and not worked out again"
  (define first (history-record (make-history #:queues (list mine helper)) (counted 1) 0))
  (check-true (history-can-undo? first))
  (for ([source '(helper nobody)])     ; steps, and changes in the background
    (set! rebases 0)
    (define last
      (for/fold ([h first]) ([i (in-range 200)])
        (define h2 (history-record h (counted 1) (add1 i) #:source source))
        (check-true (history-can-undo? h2))
        h2))
    (check-equal? rebases 200 (format "one for each change of ~a" source))
    (define-values (h c _s) (history-undo last 201))
    (check-equal? (counted-n c) -1)
    (check-false (history-can-undo? h))
    (check-true (history-can-redo? h))))

(define (state str . exts) (make-editor-state str #:extensions (if (null? exts) (list (history-extension #:queues (list mine helper))) exts)))
(define (change-state s specs #:effects [effects '()] . annotations)
  (apply-transaction s (make-transaction s #:changes specs #:effects effects #:annotations annotations)))
(define (undo-state s [q #f]) (apply-transaction s (undo-transaction s #:queue q)))
(define (redo-state s [q #f]) (apply-transaction s (redo-transaction s #:queue q)))
(define (typed s at str time [source 'person])
  (change-state s (list (list at at str)) (cons user-event-annotation 'typing) (cons time-annotation time) (cons source-annotation source)))

(test-case "the source of a transaction chooses its queue"
  (define s (change-state (typed (state "") 0 "mine " 0) '((5 5 "theirs")) (cons source-annotation 'helper) (cons label-annotation "Suggest")))
  (check-equal? (editor-state-string (undo-state s)) "theirs")
  (check-equal? (editor-state-string (undo-state s helper)) "mine ")
  (check-equal? (editor-state-string (redo-state (undo-state s))) "mine theirs")
  (define h (state-history s))
  (check-equal? (history-node-label h (history-undo-step h #:queue helper)) "Suggest")
  ;; with the default queues, a source other than the person is in the background
  (define d (change-state (typed (state "" history-field) 0 "mine " 0) '((5 5 "theirs")) (cons source-annotation 'helper)))
  (check-equal? (editor-state-string (undo-state d)) "theirs")
  (check-false (undo-transaction (undo-state d)))
  (check-equal? (history-limit (state-history (state "" (history-extension #:limit 5)))) 5))

(test-case "an author is told beside the source, chooses no queue and keeps typing of two apart (rally #700)"
  (define (by a) (cons author-annotation a))
  (define (type s at str time . more) (apply change-state s (list (list at at str)) (cons user-event-annotation 'typing) (cons time-annotation time) more))
  (define s (type (type (type (state "" history-field) 0 "a" 0) 1 "b" 10 (by 'robot)) 2 "c" 20 (by 'robot)))
  (define h (state-history s))
  (check-equal? (map (lambda (i) (history-node-author h i)) (history-steps h)) '(robot #f))
  (check-equal? (editor-state-string (undo-state s)) "a")
  (check-equal? (editor-state-string (redo-state (undo-state s))) "abc"))

(test-case "typing is one step also when a program writes between the letters"
  (define s (for/fold ([s (state "")]) ([c (in-string "hello")] [i (in-naturals)])
              (change-state (typed s i (string c) (* i 100)) (list (let ([end (+ i i 1)]) (list end end ".")))
                            (cons source-annotation 'helper) (cons group-annotation 'run))))
  (check-equal? (editor-state-string s) "hello.....")
  (check-equal? (editor-state-string (undo-state s)) ".....")
  (check-equal? (editor-state-string (undo-state s helper)) "hello")
  (check-equal? (editor-state-string (redo-state (undo-state s))) "hello....."))

(define (properties s) (property-set->list (editor-state-properties s)))
(define (link from to v) (effect set-property-effect (list from to 'link v)))

(test-case "ranges of one property that touch are one"
  (run-property "one form" #:runs 2000
    (lambda (rng run)
      (for/fold ([ps empty-property-set]) ([_ (in-range 6)])
        (define-values (a b) (values (random 9 rng) (random 9 rng)))
        (define-values (from to) (values (min a b) (max a b)))
        (define after
          (case (random 4 rng)
            [(0) (property-set-remove ps from to 'k)]
            [(1 2) (property-set-put ps from to 'k (random 2 rng))]
            [else (property-set-map ps (changes-single 8 (min from 8) (min to 8) ""))]))
        (define ranges (property-set->list after))
        (check-false (for*/or ([x ranges] [y ranges]) (and (= (cadr x) (car y)) (equal? (cddr x) (cddr y)))) (format "run ~a: ~s" run ranges))
        after))))

(test-case "text properties are undone and redone with the text"
  (define s (change-state (state "see the note") '() #:effects (list (link 8 12 "a.md"))))
  (check-equal? (properties (undo-state s)) '())
  (check-equal? (properties (redo-state (undo-state s))) '((8 12 link "a.md")))
  ;; a deletion takes the link with it, and its undo brings it back, also past another's edit
  (define cut (change-state s '((7 12 ""))))
  (check-equal? (properties cut) '())
  (check-equal? (properties (undo-state cut)) '((8 12 link "a.md")))
  (check-equal? (properties (undo-state (change-state cut '((0 0 "> ")) (cons source-annotation 'helper)))) '((10 14 link "a.md")))
  (define half (change-state s '((10 12 ""))))
  (check-equal? (properties half) '((8 10 link "a.md")))
  (check-equal? (properties (undo-state half)) '((8 12 link "a.md")))
  ;; the later of two on the same words stands, until it is undone as well
  (define both (change-state s '() #:effects (list (link 8 12 "b.md")) (cons source-annotation 'helper)))
  (check-false (undo-transaction both))
  (check-equal? (properties (undo-state both helper)) '((8 12 link "a.md")))
  (check-equal? (properties (undo-state (undo-state both helper))) '())
  (define removed (change-state s '() #:effects (list (effect remove-property-effect (list 8 10 'link)))))
  (check-equal? (properties removed) '((10 12 link "a.md")))
  (check-equal? (properties (undo-state removed)) '((8 12 link "a.md")))
  ;; what changes nothing is no step, and leaves Redo as it is
  (define none (change-state (undo-state removed) '() #:effects (list (effect remove-property-effect (list 0 3 'link)))))
  (check-equal? (properties (redo-state none)) '((10 12 link "a.md"))))

(test-case "a property builds on the text or the property it is set on"
  (define s0 (typed (state "one three") 4 "two " 0))
  (define (dependents-of s) (undo-at-transaction s 1))
  (define (link-by s from to v) (change-state s '() #:effects (list (link from to v)) (cons source-annotation 'helper)))
  (check-false (dependents-of (link-by s0 4 7 "a")) "on what was typed alone: it goes with it, so it is refused")
  (check-true (transaction? (dependents-of (link-by s0 0 9 "a"))) "on more than that")
  (define linked (link-by s0 4 7 "a"))
  (check-equal? (properties (apply-transaction linked (undo-at-transaction linked 1 #:dependents 'with))) '()))

(define (random-effects rng len)
  (for/list ([_ (in-range (random 3 rng))])
    (define-values (a b) (values (random-pos rng len) (random-pos rng len)))
    (define key (if (zero? (random 2 rng)) 'link 'bold))
    (if (zero? (random 3 rng))
        (effect remove-property-effect (list (min a b) (max a b) key))
        (effect set-property-effect (list (min a b) (max a b) key (random 3 rng))))))
;; each character's properties, for ranges that meet may be split otherwise than they were
(define (look s) (list (editor-state-string s) (for/list ([i (in-range (editor-state-length s))]) (property-set-at (editor-state-properties s) i))))

(test-case "random edits of text and properties, undone and redone"
  (run-property "properties" #:runs 300
    (lambda (rng run)
      (define s0 (random-text-string rng 20))
      (define start (change-state (make-editor-state s0) '() #:effects (random-effects rng (string-length s0))))
      (define first (make-editor-state (editor-state-text start) #:properties (editor-state-properties start)
                                       #:extensions (list (history-extension #:queues (list mine helper everyone)))))
      (define one-source? (zero? (random 2 rng)))
      (define-values (last looks)
        (for/fold ([s first] [looks '()]) ([step (in-range 10)])
          (define specs (random-specs rng (editor-state-length s)))
          (define len (changes-new-length (changes (editor-state-length s) specs)))
          (define s2 (change-state s specs #:effects (random-effects rng len)
                                   (cons source-annotation (if (or one-source? (zero? (random 2 rng))) 'person 'helper))))
          (values s2 (if (equal? (history-current (state-history s2)) (history-current (state-history s))) looks (cons (look s) looks)))))
      (when one-source?
        (for/fold ([s last]) ([expected looks] [i (in-naturals)])
          (define back (undo-state s))
          (check-equal? (look back) expected (format "run ~a undo ~a" run i))
          (check-equal? (look (redo-state back)) (look s) (format "run ~a redo ~a" run i))
          back))
      (define all (let loop ([s last])
                    ;; at the end through the queue of both: when each set the same, neither has anything to undo alone
                    (define tr (or (undo-transaction s) (undo-transaction s #:queue helper) (undo-transaction s #:queue everyone))) (if tr (loop (apply-transaction s tr)) s)))
      (check-equal? (look all) (look first) (format "run ~a: the start" run)))))

;; #426
(test-case "two people's edits of the same text come back exactly, undone in any order and redone"
  (define queues (list mine helper))
  (define (by s source specs effects [group #f])
    (change-state s specs #:effects effects (cons source-annotation source) (cons group-annotation group)))
  ;; a step that has nothing to do by now, as another's hides all it did, is passed over
  (define (undone s id)
    (define tr (undo-at-transaction s id #:dependents 'only))
    (if tr (apply-transaction s tr) s))
  ;; until neither queue has more: what had nothing to do when it was its turn may have something later
  (define (to-the-end s move)
    (define tr (or (move s mine) (move s helper)))
    (if tr (to-the-end (apply-transaction s tr) move) s))
  (define (redo-of s q) (redo-transaction s #:queue q))
  (define (undo-of s q) (undo-transaction s #:queue q))
  (define (new str effects)
    (define s (change-state (make-editor-state str) '() #:effects effects))
    (make-editor-state (editor-state-text s) #:properties (editor-state-properties s) #:extensions (list (history-extension #:queues queues))))
  ;; the second takes off the link that the first had put on what it typed
  (let* ([s0 (new "abcdefghi" '())]
         [s1 (by s0 'person '((5 8 "xyz")) (list (effect set-property-effect (list 7 8 'link 1))))]
         [s2 (by s1 'helper '() (list (effect remove-property-effect (list 4 9 'link))))])
    (define all (undone (undone s2 1) 2))
    (check-equal? (look all) (look s0))
    (check-equal? (look (to-the-end all redo-of)) (look s2)))
  (run-property "two people" #:runs 500 #:seed 5
    (lambda (rng run)
      (define s0 (random-text-string rng 12))
      (define first (new s0 (random-effects rng (string-length s0))))
      (define last
        (for/fold ([s first]) ([_ (in-range (+ 2 (random 4 rng)))])
          (define specs (random-specs rng (editor-state-length s)))
          (define source (if (zero? (random 2 rng)) 'person 'helper))
          (by s source specs (random-effects rng (changes-new-length (changes (editor-state-length s) specs))) (and (zero? (random 3 rng)) 'group))))
      (define by-turns (to-the-end last undo-of))
      (check-equal? (look by-turns) (look first) "undone by turns")
      (check-equal? (look (to-the-end by-turns redo-of)) (look last) "undone by turns, redone")
      (define order (parameterize ([current-pseudo-random-generator rng]) (shuffle (history-steps (state-history last)))))
      (define any-order (for/fold ([s last]) ([id (in-list order)]) (undone s id)))
      (check-equal? (look any-order) (look first) (format "undone in the order ~a" order))
      (check-equal? (look (to-the-end any-order redo-of)) (look last) (format "undone in the order ~a, redone" order)))))

;; #224: a change in the background is passed as exactly as a step.
(test-case "text properties come back the same whether a program's changes are steps or are in the background"
  (run-property "properties, background" #:runs 600 #:seed 4
    (lambda (rng run)
      (define s0 (random-text-string rng 20))
      (define (with-queues qs)
        (change-state (make-editor-state s0 #:extensions (list (history-extension #:queues qs))) '()))
      (define-values (recorded background)
        (for/fold ([a (with-queues (list mine helper))] [b (with-queues (list mine))]) ([step (in-range 6)])
          (define specs (random-specs rng (editor-state-length a)))
          (define effects (random-effects rng (changes-new-length (changes (editor-state-length a) specs))))
          (define source (cons source-annotation (if (zero? (random 2 rng)) 'person 'helper)))
          (values (change-state a specs #:effects effects source) (change-state b specs #:effects effects source))))
      (check-equal? (look background) (look recorded))
      ;; the next undo is the same, and Redo gives back what was there. (The one after it need not be: recorded steps are
      ;; then passed by both undos at once, and the background was taken past the first already.)
      (define-values (ta tb) (values (undo-transaction recorded) (undo-transaction background)))
      (check-equal? (and tb #t) (and ta #t) (format "run ~a" run))
      (when (and ta tb)
        (define back (apply-transaction background tb))
        (check-equal? (look back) (look (apply-transaction recorded ta)) (format "run ~a: undone" run))
        (check-equal? (look (redo-state back)) (look background) (format "run ~a: redone" run))))))

;; ---- random steps of random sources, against an oracle -----------------------------------------------

;; Every character ever typed is another one, so a text says which are there. One is there when the edit that typed
;; it is not undone and no edit that deleted it is in force. Two characters that were ever there together keep their
;; order.
(define (check-order! seen s where)
  (for* ([i (in-range (string-length s))] [j (in-range (add1 i) (string-length s))])
    (define a (string-ref s i)) (define b (string-ref s j))
    (hash-set! seen (cons a b) #t)
    (when (hash-ref seen (cons b a) #f) (fail (format "~a: ~a and ~a changed places" where a b)))))

(define queues (list mine helper everyone))
(define (edits-of h) (filter (lambda (id) (null? (history-node-undoes h id))) (range 1 (history-current h))))

(define (random-history-run rng run #:background? background? #:groups? groups?)
  (define fresh (let ([n #x4E00]) (lambda () (set! n (add1 n)) (integer->char n))))
  (define (fresh-string k) (build-string k (lambda (_) (fresh))))
  (define s0 (fresh-string (random 8 rng)))
  (define seen (make-hash))
  ;; edits: the newest first, as (vector source group typed deleted live?)
  (define edits '())
  (define permanent (make-hasheqv)) (define gone (make-hasheqv))
  (for ([ch (in-string s0)]) (hash-set! permanent ch #t))
  (define (expected)
    (define there (hash-copy permanent))
    (for ([e edits] #:when (vector-ref e 4)) (for ([ch (vector-ref e 2)]) (hash-set! there ch #t)))
    (for ([e edits] #:when (vector-ref e 4)) (for ([ch (vector-ref e 3)]) (hash-remove! there ch)))
    (for ([ch (in-hash-keys gone)]) (hash-remove! there ch))
    (sort (hash-keys there) char<?))
  (define (check! d where)
    (check-equal? (sort (string->list (str d)) char<?) (expected) where)
    (check-order! seen (str d) where))
  ;; what an undo or redo did, read from the text: the edits whose state must have changed are those of one step
  (define (live! id-set live?) (for ([e id-set]) (vector-set! e 4 live?)))
  (define (wants? q e) (case (undo-queue-name q) [(person) (eq? (vector-ref e 0) 'person)] [(helper) (eq? (vector-ref e 0) 'helper)] [else #t]))
  (define final
    (for/fold ([d (start s0 #:queues queues)]) ([step (in-range 24)])
      (define where (format "run ~a step ~a" run step))
      (define len (rope-length (doc-t d)))
      (define q (list-ref queues (random 3 rng)))
      (define d2
        (case (random 6 rng)
          [(0 1 2)
           (define from (random (add1 len) rng))
           (define to (min len (+ from (random 4 rng))))
           (define new (fresh-string (random 4 rng)))
           (define source (if (and background? (zero? (random 4 rng))) 'program (if (zero? (random 2 rng)) 'person 'helper)))
           (define group (and groups? (zero? (random 2 rng)) (random 2 rng)))
           (define typed (string->list new)) (define deleted (string->list (rope-ref-string (doc-t d) from to)))
           (cond
             [(and (null? typed) (null? deleted)) d]
             [(eq? source 'program)
              (for ([ch typed]) (hash-set! permanent ch #t)) (for ([ch deleted]) (hash-set! gone ch #t))
              (edit d source from to new)]
             [else (set! edits (cons (vector source group typed deleted #t) edits))
                   (edit d source from to new #:group group)])]
          [(3 4)
           (define u (undo d q))
           (check-equal? (and u #t) (history-can-undo? (doc-h d) #:queue q) where)
           (cond
             [u
              ;; the newest live edit of the queue, with its group, and before it any that by now have nothing to do
              (define before (expected))
              (let loop ([es edits])
                (define e (findf (lambda (e) (and (vector-ref e 4) (wants? q e))) es))
                (live! (filter (lambda (o) (or (eq? o e) (and (vector-ref e 1) (vector-ref o 4) (equal? (vector-ref o 1) (vector-ref e 1))
                                                              (eq? (vector-ref o 0) (vector-ref e 0)))))
                               es)
                       #f)
                (when (equal? before (expected)) (loop es)))
              ;; and Redo gives it back
              (define back (redo u q))
              (check-equal? (str back) (str d) (format "~a: redo" where))
              u]
             [else d])]
          [else d]))
      (check! d2 where)
      ;; a plan carried past a step does what one worked out from the start does
      (for ([q (in-list queues)])
        (define known (doc-h d2)) (define fresh (without-plans known))
        (check-equal? (history-can-undo? known #:queue q) (history-can-undo? fresh #:queue q) where)
        (check-equal? (history-undo-step known #:queue q) (history-undo-step fresh #:queue q) where)
        (check-equal? (history-can-redo? known #:queue q) (history-can-redo? fresh #:queue q) where)
        (check-equal? (history-redo-step known #:queue q) (history-redo-step fresh #:queue q) where)
        (check-equal? (str (undo d2 q)) (str (undo (doc fresh (doc-t d2)) q)) where)
        (check-equal? (str (redo d2 q)) (str (redo (doc fresh (doc-t d2)) q)) where))
      d2))
  ;; undoing everything, whoever's turn it is, gives the start (but for the background)
  (define left (let loop ([d final]) (define u (or (undo d (list-ref queues (random 3 rng))) (undo d everyone))) (if u (loop u) d)))
  (for ([e edits]) (vector-set! e 4 #f))
  (check-equal? (sort (string->list (str left)) char<?) (expected) (format "run ~a: all undone" run))
  (unless background? (check-equal? (str left) s0 (format "run ~a: the start" run)))
  (check-order! seen (str left) (format "run ~a: all undone" run))
  (define again (let loop ([d left]) (define r (redo d everyone)) (if r (loop r) d)))
  (check-order! seen (str again) (format "run ~a: redone" run)))

(test-case "random steps of random sources, undone and redone through random queues"
  (run-property "queues" #:runs 400 (lambda (rng run) (random-history-run rng run #:background? #f #:groups? #f)))
  (run-property "queues, groups" #:runs 300 #:seed 2 (lambda (rng run) (random-history-run rng run #:background? #f #:groups? #t)))
  (run-property "queues, background" #:runs 300 #:seed 3 (lambda (rng run) (random-history-run rng run #:background? #t #:groups? #t))))

;; #427: long texts are kept as ropes, which these are too short for, unless the bounds are as low as here.
(test-case "the same with what is typed kept as ropes"
  (parameterize ([text-string-max 1] [rope-chunk-max 16])
    (run-property "ropes, groups" #:runs 200 #:seed 6 (lambda (rng run) (random-history-run rng run #:background? #f #:groups? #t)))
    (run-property "ropes, background" #:runs 100 #:seed 7 (lambda (rng run) (random-history-run rng run #:background? #t #:groups? #t)))))

(test-case "a step of thousands of keys is undone and redone, whatever its keys did"
  (define text (build-string 5000 (lambda (i) (integer->char (+ 97 (modulo i 26))))))
  (for ([spec-of (list (lambda (i) (list (+ 2000 i) (+ 2000 i) "x")) (lambda (i) (list 2000 2001 "")) (lambda (i) (list (+ 2000 i) (+ 2001 i) "é")))])
    (define s0 (make-editor-state text #:extensions (list (history-extension))))
    (define s (for/fold ([s s0]) ([i (in-range 1500)]) (change-state s (list (spec-of i)) (cons group-annotation 'typing))))
    (check-equal? (history-current (state-history s)) 1)
    (define back (undo-state s))
    (check-equal? (editor-state-string back) text)
    (check-equal? (editor-state-string (redo-state back)) (editor-state-string s))))

(test-case "looking back: the values on the way to the current one, and where a step's text is now"
  (define (typed s source at str) (state-dispatch s (make-transaction s #:changes (list (list at at str)) #:annotations (list (cons source-annotation source)))))
  (define s0 (make-editor-state "" #:extensions (list (history-extension #:queues (list (undo-queue 'all (lambda (_) #t)))))))
  (define s (typed (typed (typed s0 'person 0 "abc") 'helper 1 "XY") 'person 0 "- "))
  (check-equal? (history-path (state-history s)) '(3 2 1 0))
  (define past (for/list ([m (in-stream (state-past s))]) m))
  (check-equal? (map history-moment-step past) '(3 2 1 0))
  (check-equal? (map (lambda (m) (editor-state-string (history-moment-value m))) past) '("- aXYbc" "aXYbc" "abc" ""))
  (check-equal? (map (lambda (m) (and (history-moment-back m) (change-places (history-moment-back m)))) past) '(((0 . 2)) ((1 . 3)) ((0 . 3)) #f))
  (check-eq? (history-moment-value (car past)) s)
  (check-equal? (change-places (undo-plan-change (state-undo-plan s 2))) '((3 . 5)))
  (check-equal? (change-places (undo-plan-change (state-undo-plan s 1 #:dependents 'only))) '((2 . 3) (5 . 7)))
  (check-equal? (change-places (changes-single 5 2 2 "x")) '((2 . 2))))
