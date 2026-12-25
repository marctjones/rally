#lang racket/base
;; One text that two sides edit, neither waiting for the other (layer 1; docs/DESIGN.md §11, C3; rally #407): the person, in a
;; view, and the author of a described editor, who may be in another place. Pure, and only the text package.
;;
;; The author's texts have versions, numbers that go up. The person's edits have numbers too, 1, 2, 3 ..., and each is sent
;; with the version it was made on. The author says with each text which edit is the last that it holds. That one number stands
;; for all before it, so an answer may be late, or be passed over, and a text that comes says exactly which edits are still to
;; be laid over it (changes-rebase). Of two insertions at one place the person's comes first, on both sides.
;;
;;   the view's side                                   the author's side
;;   (view-side version text held)                     (shared-text string)
;;   (view-side-edit s change)       the person's      (shared-text-take t edit)       the person's
;;   (view-side-take s version held text)  the author's    (shared-text-change t string)   the author's own
;;   (view-side-due s)               what to send
;;
;; At most `most-sent` edits are out without an answer. What is typed after that is joined into one change, which waits,
;; and is sent as one edit when an answer comes: an author that has stopped costs no more than the text itself, and one that
;; starts again gets everything.
;;
;; The author keeps its own changes for edits that were made before the view had them. Only the view knows which it has, so
;; it says so: when it is `most-silent` versions on from the last it named, it sends an edit that changes nothing. A view
;; that nobody can type in never does, and an author may not listen, so the author keeps `most-own` changes and forgets
;; the oldest. An edit made on a version from before those has no exact place any more: what was typed goes in near where it
;; was, and nothing is taken out.
;;
;; A text may have properties (rally #434), and then an edit says which it sets and takes off. So a text here is a rich text, a text with a
;; property set, and a change is one of that (rally-text/document-changes.rkt); a plain text has none. Where both sides set one property of the
;; same characters the author's stands. Composing and rebasing may leave out where a property ends among words that both touched. So what is
;; sent, and what the view is told to change, says the properties exactly: they are compared with those of the text that must come out.
(require racket/list "../base/text-lib.rkt" "../base/rich-text.rkt" "view-values.rkt")
(provide most-sent most-silent most-own view-side view-side-version view-side-length view-side-number view-side-waiting? view-side-edit view-side-due view-side-take view-side-ahead
         shared-text shared-text? shared-text-string shared-text-properties shared-text-version shared-text-held shared-text-take shared-text-change
         data->rich-text)

(define most-sent 100)
(define most-silent 100)
(define most-own 1000)

;; ---- a rich text and its changes -----------------------------------------------------------------------

(define plain rich-text-change)
(define (after d c) (let-values ([(d* _back) (change-apply c d)]) d*))
(define (length-of d) (rope-length (rich-text-rope d)))
(define (has-properties? d) (positive? (property-set-count (rich-text-properties d))))
;; ranges: (from to key value) ...
(define (data->rich-text text ranges)
  (rich-text text (for/fold ([ps empty-property-set]) ([r (in-list ranges)]) (apply property-set-put ps r))))

;; The change from a to b whose text part is c.
(define (change-with c a b)
  (define had (property-set-map (rich-text-properties a) c)) (define have (rich-text-properties b))
  (cond
    [(and (zero? (property-set-count had)) (zero? (property-set-count have))) (plain c)]
    [else
     ;; the ranges of one and not of the other, where the two differ
     (define places (property-set-differences had have values))
     (define (near ps) (remove-duplicates (append* (for/list ([p (in-list places)]) (property-set-in ps (car p) (max (cdr p) (add1 (car p))))))))
     (define old (near had)) (define new (near have))
     (define in-old (for/hash ([r (in-list old)]) (values r #t))) (define in-new (for/hash ([r (in-list new)]) (values r #t)))
     (plain c (append (for/list ([r (in-list old)] #:unless (hash-has-key? in-new r)) (property-step (first r) (second r) (third r) #f #f))
                      (for/list ([r (in-list new)] #:unless (hash-has-key? in-old r)) (property-step (first r) (second r) (third r) (fourth r)))))]))
(define (change-between a b) (change-with (changes-between (rich-text-rope a) (rich-text-rope b)) a b))
;; a and then b, as one change of from, which they make into to
(define (joined a b from to) (change-with (changes-compose (rich-text-change-text a) (rich-text-change-text b)) from to))

(define (steps->data steps)
  (for/list ([s (in-list steps)])
    (define where (list (property-step-from s) (property-step-to s) (property-step-key s)))
    (if (property-step-put? s) (append where (list (property-step-value s))) where)))
(define (data->steps l) (for/list ([s (in-list l)]) (property-step (first s) (second s) (third s) (and (pair? (cdddr s)) (fourth s)) (pair? (cdddr s)))))

;; ---- the view's ----------------------------------------------------------------------------------------

;; base: the author's text of that version. rich?: whether it is one with properties, and so what the edits are sent as. sent: the edits
;; out, oldest first, as (cons number change), each a change of what base and those before it give. number: the last one's. all: the text with those,
;; which waiting is a change of, or #f. shown: the text with that too. told: the version the last edit named.
(struct side (version base rich? sent number all waiting shown told))
;; The numbers go on from the last edit that the author holds: a view made again does not send one that was there before.
(define (view-side version text [held 0] #:rich? [rich? #f]) (side version text rich? '() held text #f text version))
(define view-side-version side-version)
(define view-side-number side-number)
(define (view-side-length s) (length-of (side-base s)))    ; of the author's text
(define (view-side-waiting? s) (and (side-waiting s) #t))
;; The changes the view's text has and the author's has not, in order.
(define (view-side-ahead s) (append (map cdr (side-sent s)) (if (side-waiting s) (list (side-waiting s)) '())))

(define (view-side-edit s change)
  (define shown (after (side-shown s) change))
  (define w (side-waiting s))
  (define both (if w (joined w change (side-all s) shown) change))
  (struct-copy side s [waiting (and (not (change-empty? both)) both)] [shown shown]))

;; -> the side, and the edit to send now, or #f; one with no replacements only names the version. all?: also when as many are out as may be, since the view is going.
(define (view-side-due s #:all? [all? #f])
  (define silent? (and (side-version s) (>= (- (side-version s) (or (side-told s) 0)) most-silent)))
  (define w (or (side-waiting s) (and silent? (plain (changes-empty (length-of (side-shown s)))))))
  (cond
    [(and w (or all? (< (length (side-sent s)) most-sent)))
     (define n (add1 (side-number s)))
     (define replacements (changes-replacements (rich-text-change-text w)))
     (values (struct-copy side s [sent (append (side-sent s) (list (cons n w)))] [number n] [all (side-shown s)] [waiting #f] [told (side-version s)])
             (if (side-rich? s)
                 (rich-text-edited (side-version s) n replacements (steps->data (rich-text-change-steps w)))
                 (text-edited (side-version s) n replacements)))]
    [else (values s #f)]))

;; The author's text of a version, which holds the edits up to the one numbered held. -> the side, and the change that brings
;; the view's text up to date with it, or #f when there is none.
(define (view-side-take s version held text)
  (define-values (taken ahead) (partition (lambda (e) (<= (car e) held)) (side-sent s)))
  (define seen (for/fold ([t (side-base s)]) ([e (in-list taken)]) (after t (cdr e))))
  (define-values (sent theirs all)
    (for/fold ([sent '()] [theirs (change-between seen text)] [all text] #:result (values (reverse sent) theirs all)) ([e (in-list ahead)])
      (define-values (mine* theirs*) (change-rebase (cdr e) theirs))
      (values (cons (cons (car e) mine*) sent) theirs* (after all mine*))))
  (define-values (waiting change) (if (side-waiting s) (change-rebase (side-waiting s) theirs) (values #f theirs)))
  (define shown (if waiting (after all waiting) all))
  (define exact (change-with (rich-text-change-text change) (side-shown s) shown))
  (values (struct-copy side s [version version] [base text] [sent sent] [all all] [waiting (and waiting (not (change-empty? waiting)) waiting)] [shown shown])
          (and (not (change-empty? exact)) exact)))

;; ---- the author's ------------------------------------------------------------------------------------

;; own: the author's own changes that an edit still to come may not have seen, oldest first, as (cons version change).
;; forgotten: the version of the last that is not kept any more, 0 for none.
(struct shared (rich version held own forgotten) #:reflection-name 'shared-text)
(define shared-text? shared?)
(define (shared-text [s ""] #:properties [ranges '()]) (shared (data->rich-text (string->rope s) ranges) 0 0 '() 0))
(define (shared-text-string t) (rope->string (rich-text-rope (shared-rich t))))
(define (shared-text-properties t) (property-set->list (rich-text-properties (shared-rich t))))
(define shared-text-version shared-version)
(define shared-text-held shared-held)

;; t with an edit of the person's. The author's changes that it was not made on are passed. One that t holds changes nothing.
(define (shared-text-take t e)
  (define-values (version number replacements steps)
    (if (rich-text-edited? e)
        (values (rich-text-edited-version e) (rich-text-edited-number e) (rich-text-edited-replacements e) (rich-text-edited-steps e))
        (values (text-edited-version e) (text-edited-number e) (text-edited-replacements e) '())))
  (cond
    [(<= number (shared-held t)) t]
    [else
     (define unseen (filter (lambda (o) (> (car o) version)) (shared-own t)))
     (define before (if (null? unseen) (length-of (shared-rich t)) (changes-length (rich-text-change-text (cdar unseen)))))
     (define made (if (< version (shared-forgotten t)) (plain (typed-near before replacements)) (plain (changes before replacements) (data->steps steps))))
     (define-values (edit own)
       (for/fold ([edit made] [own '()] #:result (values edit (reverse own))) ([o (in-list unseen)])
         (define-values (edit* theirs) (change-rebase edit (cdr o)))
         (values edit* (cons (cons (car o) theirs) own))))
     (shared (after (shared-rich t) edit) (add1 (shared-version t)) number own (shared-forgotten t))]))
;; What an edit of a text that is not known any more put in, for one of this length.
(define (typed-near length replacements)
  (define typed (for/list ([r (in-list replacements)]) (cons (min length (first r)) (third r))))
  (changes length (for/list ([same (in-list (group-by car typed))]) (list (caar same) (caar same) (apply string-append (map cdr same))))))

;; t with s for its text: a change of the author's own. Without other properties those there are stay with their characters.
(define (shared-text-change t s #:properties [ranges #f])
  (define old (shared-rich t))
  (define rope (string->rope s))
  (define c
    (if ranges
        (change-between old (data->rich-text rope ranges))
        (plain (changes-between (rich-text-rope old) rope))))
  (define version (add1 (shared-version t)))
  (if (change-empty? c)
      t
      (let* ([own (append (shared-own t) (list (cons version c)))] [over (- (length own) most-own)] [new (after old c)])
        (if (> over 0)
            (shared new version (shared-held t) (drop own over) (car (list-ref own (sub1 over))))
            (shared new version (shared-held t) own (shared-forgotten t))))))

(module+ test
  (require rackunit)
  ;; A view and an author that hear of each other late. The view's text is checked against what the author ends with.
  (define (type s at str) (view-side-edit s (plain (changes (length-of (side-shown s)) (list (list at at str))))))
  (define (text-of s) (rope->string (rich-text-rope (side-shown s))))
  (define (string->rich s) (data->rich-text (string->rope s) '()))
  (define (answer s t) (let-values ([(s* c) (view-side-take s (shared-text-version t) (shared-text-held t) (shared-rich t))]) s*))
  (define (send s) (view-side-due s))

  (test-case "an answer to the first of two edits keeps the second"
    (define-values (s1 e1) (send (type (view-side 0 (string->rich "ac")) 1 "b")))
    (define-values (s2 e2) (send (type s1 3 "d")))
    (check-equal? (list e1 e2) (list (text-edited 0 1 '((1 1 "b"))) (text-edited 0 2 '((3 3 "d")))))
    (define t1 (shared-text-take (shared-text "ac") e1))
    (check-equal? (text-of (answer s2 t1)) "abcd")
    (check-equal? (length (view-side-ahead (answer s2 t1))) 1)
    (define t2 (shared-text-take t1 e2))
    (check-equal? (shared-text-string t2) "abcd")
    (check-equal? (view-side-ahead (answer (answer s2 t1) t2)) '())
    (check-equal? (text-of (answer s2 t2)) "abcd" "the answer that was passed over is not missed")
    (check-eq? (shared-text-take t2 e1) t2 "an edit that comes twice is taken once"))

  (test-case "what both change at once is in both texts"
    (define start (shared-text "one two"))
    (define-values (s1 e1) (send (type (view-side 0 (string->rich "one two")) 7 "!")))
    (define mine (shared-text-change start "one or two"))         ; before it has heard of the "!"
    (define s2 (answer s1 mine))
    (check-equal? (text-of s2) "one or two!")
    (define-values (s3 e2) (send (type s2 0 ">")))                 ; on the author's version 1, after edit 1
    (check-equal? (text-edited-version e2) 1)
    (define both (shared-text-take (shared-text-take mine e1) e2))
    (check-equal? (shared-text-string both) ">one or two!")
    (check-equal? (text-of (answer s3 both)) ">one or two!"))

  (test-case "a view that only reads says now and then which version it has, and the author forgets what it has seen"
    (define start (shared-text ""))
    (define-values (t s told)
      (for/fold ([t start] [s (view-side 0 (string->rich ""))] [told 0]) ([i (in-range (* 5 most-silent))])
        (define t* (shared-text-change t (string-append (shared-text-string t) "line\n")))
        (define-values (s* e) (send (answer s t*)))
        (when e (check-equal? (text-edited-replacements e) '()))
        (values (if e (shared-text-take t* e) t*) s* (if e (add1 told) told))))
    (check-true (<= 4 told 5))
    (check-true (<= (length (shared-own t)) most-silent))
    (check-equal? (text-of (answer s t)) (shared-text-string t)))

  (test-case "an author that hears nothing keeps a bounded number of changes, and an edit from before them loses no text"
    (define-values (_s e) (send (type (view-side 0 (string->rich "ab")) 1 "typed")))
    (define t (for/fold ([t (shared-text "ab")]) ([i (in-range (+ most-own 5))]) (shared-text-change t (format "~a ab" i))))
    (check-equal? (length (shared-own t)) most-own)
    (define t* (shared-text-take t e))
    (check-true (regexp-match? #rx"typed" (shared-text-string t*)))
    (check-equal? (string-length (shared-text-string t*)) (+ 5 (string-length (shared-text-string t))))
    (check-equal? (shared-text-held t*) 1))

  (test-case "with no answer the edits out are bounded, and the rest waits as one and is not lost"
    (define-values (s sent)
      (for/fold ([s (view-side 0 (string->rich ""))] [sent '()]) ([i (in-range (+ most-sent 30))])
        (define-values (s* e) (send (type s i (string (integer->char (+ 97 (modulo i 26)))))))
        (values s* (if e (cons e sent) sent))))
    (check-equal? (length sent) most-sent)
    (check-equal? (length (view-side-ahead s)) (add1 most-sent))
    (check-equal? (string-length (text-of s)) (+ most-sent 30))
    (define t (for/fold ([t (shared-text "")]) ([e (in-list (reverse sent))]) (shared-text-take t e)))
    (define-values (s* last) (send (answer s t)))
    (check-equal? (length (text-edited-replacements last)) 1 "one edit with all of it")
    (check-equal? (shared-text-string (shared-text-take t last)) (text-of s))
    (check-equal? (text-of s*) (text-of s)))

  ;; Two sides that type, delete, and set and take off properties at random, and hear of each other late. After each answer the change the view is
  ;; given leads from what it showed to what its side says, and when all has been answered both have the same.
  (test-case "random edits with properties end in one text on both sides"
    (define (pick l) (list-ref l (random (length l))))
    (define (random-change d)
      (define n (length-of d))
      (define a (random (add1 n))) (define b (min n (+ a (random 4))))
      (define c (case (random 3) [(0) (changes n (list (list a a (pick '("x" "yz" "\n")))))] [(1) (changes n (list (list a b "")))] [else (changes-empty n)]))
      (define m (changes-new-length c))
      (define from (random (add1 m))) (define to (min m (+ from (random 5))))
      (plain c (if (and (< from to) (zero? (random 2))) (list (let ([put? (zero? (random 3))]) (property-step from to (pick '(bold align)) (and put? (random 2)) put?))) '())))
    (for ([seed (in-range 400)])
      (random-seed seed)
      (define start (shared-text "one two\nthree" #:properties '((0 3 bold 1) (4 9 align 0))))
      (define-values (s t showing)
        (for/fold ([s (view-side 0 (shared-rich start) #:rich? #t)] [t start] [post '()] #:result (values s (for/fold ([t t]) ([e (in-list post)]) (shared-text-take t e)) #f))
                  ([_ (in-range 30)])
          (case (random 4)
            [(0 1) (define-values (s* e) (view-side-due (view-side-edit s (random-change (side-shown s)))))
                   (values s* t (if e (append post (list e)) post))]
            [(2) (define d (after (shared-rich t) (random-change (shared-rich t))))
                 (values s (shared-text-change t (rope->string (rich-text-rope d)) #:properties (property-set->list (rich-text-properties d))) post)]
            [else (define-values (now later) (split-at post (random (add1 (length post)))))
                  (define t* (for/fold ([t t]) ([e (in-list now)]) (shared-text-take t e)))
                  (define-values (s* c) (view-side-take s (shared-text-version t*) (shared-text-held t*) (shared-rich t*)))
                  (check-equal? (property-set->list (rich-text-properties (if c (after (side-shown s) c) (side-shown s)))) (property-set->list (rich-text-properties (side-shown s*))))
                  (values s* t* later)])))
      (define-values (end _c) (view-side-take s (shared-text-version t) (shared-text-held t) (shared-rich t)))
      (check-equal? (view-side-ahead end) '())
      (check-equal? (text-of end) (shared-text-string t))
      (check-equal? (property-set->list (rich-text-properties (side-shown end))) (shared-text-properties t))))

  (test-case "a style that the person sets goes out as a step, and stays with its characters"
    (define start (shared-text "a word" #:properties '((0 1 bold #t))))
    (define-values (s e) (send (view-side-edit (view-side 0 (shared-rich start) #:rich? #t) (plain (changes-empty 6) (list (property-step 2 6 'italic #t) (property-step 0 1 'bold #f #f))))))
    (check-equal? e (rich-text-edited 0 1 '() '((2 6 italic #t) (0 1 bold))))
    (define mine (shared-text-change start "a long word"))
    (define both (shared-text-take mine e))
    (check-equal? (list (shared-text-string both) (shared-text-properties both)) '("a long word" ((7 11 italic #t))))))
