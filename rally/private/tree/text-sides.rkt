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
(require racket/list "../base/text-lib.rkt" "view-values.rkt")
(provide most-sent most-silent most-own view-side view-side-version view-side-length view-side-number view-side-waiting? view-side-edit view-side-due view-side-take view-side-ahead
         shared-text shared-text? shared-text-string shared-text-version shared-text-held shared-text-take shared-text-change)

(define most-sent 100)
(define most-silent 100)
(define most-own 1000)

;; base: the author's text of that version. sent: the edits out, oldest first, as (cons number change), each a change of what
;; base and those before it give. number: the last one's. waiting: a change of what they all give, or #f. told: the version the last edit named.
(struct side (version base sent number waiting told))
;; The numbers go on from the last edit that the author holds: a view made again does not send one that was there before.
(define (view-side version text [held 0]) (side version text '() held #f version))
(define view-side-version side-version)
(define view-side-number side-number)
(define (view-side-length s) (rope-length (side-base s)))    ; of the author's text
(define (view-side-waiting? s) (and (side-waiting s) #t))
;; The changes the view's text has and the author's has not, in order.
(define (view-side-ahead s) (append (map cdr (side-sent s)) (if (side-waiting s) (list (side-waiting s)) '())))

(define (view-side-edit s change)
  (define w (side-waiting s))
  (define joined (if w (changes-compose w change) change))
  (struct-copy side s [waiting (and (not (changes-empty? joined)) joined)]))

;; -> the side, and the edit to send now, or #f; one with no replacements only names the version. all?: also when as many are out as may be, since the view is going.
(define (view-side-due s #:all? [all? #f])
  (define silent? (and (side-version s) (>= (- (side-version s) (or (side-told s) 0)) most-silent)))
  (define w (or (side-waiting s) (and silent? (changes-empty (rope-length (view-side-text s))))))
  (cond
    [(and w (or all? (< (length (side-sent s)) most-sent)))
     (define n (add1 (side-number s)))
     (values (struct-copy side s [sent (append (side-sent s) (list (cons n w)))] [number n] [waiting #f] [told (side-version s)])
             (text-edited (side-version s) n (changes-replacements w)))]
    [else (values s #f)]))

;; The text the view shows.
(define (view-side-text s) (for/fold ([t (side-base s)]) ([c (in-list (view-side-ahead s))]) (changes-apply c t)))

;; The author's text of a version, which holds the edits up to the one numbered held. -> the side, and the change that brings
;; the view's text up to date with it, or #f when there is none.
(define (view-side-take s version held text)
  (define-values (taken ahead) (partition (lambda (e) (<= (car e) held)) (side-sent s)))
  (define seen (for/fold ([t (side-base s)]) ([e (in-list taken)]) (changes-apply (cdr e) t)))
  (define-values (sent theirs)
    (for/fold ([sent '()] [theirs (changes-between seen text)] #:result (values (reverse sent) theirs)) ([e (in-list ahead)])
      (define-values (mine* theirs*) (changes-rebase (cdr e) theirs))
      (values (cons (cons (car e) mine*) sent) theirs*)))
  (define-values (waiting change) (if (side-waiting s) (changes-rebase (side-waiting s) theirs) (values #f theirs)))
  (values (side version text sent (side-number s) (and waiting (not (changes-empty? waiting)) waiting) (side-told s))
          (and (not (changes-empty? change)) change)))

;; ---- the author's ------------------------------------------------------------------------------------

;; own: the author's own changes that an edit still to come may not have seen, oldest first, as (cons version change).
;; forgotten: the version of the last that is not kept any more, 0 for none.
(struct shared (rope version held own forgotten) #:reflection-name 'shared-text)
(define shared-text? shared?)
(define (shared-text [s ""]) (shared (string->rope s) 0 0 '() 0))
(define (shared-text-string t) (rope->string (shared-rope t)))
(define shared-text-version shared-version)
(define shared-text-held shared-held)

;; t with an edit of the person's. The author's changes that it was not made on are passed. One that t holds changes nothing.
(define (shared-text-take t e)
  (cond
    [(<= (text-edited-number e) (shared-held t)) t]
    [else
     (define unseen (filter (lambda (o) (> (car o) (text-edited-version e))) (shared-own t)))
     (define before (if (null? unseen) (rope-length (shared-rope t)) (changes-length (cdar unseen))))
     (define-values (edit own)
       (for/fold ([edit (if (< (text-edited-version e) (shared-forgotten t)) (typed-near before e) (changes before (text-edited-replacements e)))] [own '()] #:result (values edit (reverse own))) ([o (in-list unseen)])
         (define-values (edit* theirs) (changes-rebase edit (cdr o)))
         (values edit* (cons (cons (car o) theirs) own))))
     (shared (changes-apply edit (shared-rope t)) (add1 (shared-version t)) (text-edited-number e) own (shared-forgotten t))]))
;; What an edit of a text that is not known any more put in, for one of this length.
(define (typed-near length e)
  (define typed (for/list ([r (in-list (text-edited-replacements e))]) (cons (min length (first r)) (third r))))
  (changes length (for/list ([same (in-list (group-by car typed))]) (list (caar same) (caar same) (apply string-append (map cdr same))))))

;; t with s for its text: a change of the author's own.
(define (shared-text-change t s)
  (define new (string->rope s))
  (define c (changes-between (shared-rope t) new))
  (define version (add1 (shared-version t)))
  (if (changes-empty? c)
      t
      (let* ([own (append (shared-own t) (list (cons version c)))] [over (- (length own) most-own)])
        (if (> over 0)
            (shared new version (shared-held t) (drop own over) (car (list-ref own (sub1 over))))
            (shared new version (shared-held t) own (shared-forgotten t))))))

(module+ test
  (require rackunit)
  ;; A view and an author that hear of each other late. The view's text is checked against what the author ends with.
  (define (type s at str) (view-side-edit s (changes (rope-length (view-text s)) (list (list at at str)))))
  (define view-text view-side-text)
  (define (text-of s) (rope->string (view-text s)))
  (define (answer s t) (let-values ([(s* c) (view-side-take s (shared-text-version t) (shared-text-held t) (string->rope (shared-text-string t)))]) s*))
  (define (send s) (view-side-due s))

  (test-case "an answer to the first of two edits keeps the second"
    (define-values (s1 e1) (send (type (view-side 0 (string->rope "ac")) 1 "b")))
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
    (define-values (s1 e1) (send (type (view-side 0 (string->rope "one two")) 7 "!")))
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
      (for/fold ([t start] [s (view-side 0 (string->rope ""))] [told 0]) ([i (in-range (* 5 most-silent))])
        (define t* (shared-text-change t (string-append (shared-text-string t) "line\n")))
        (define-values (s* e) (send (answer s t*)))
        (when e (check-equal? (text-edited-replacements e) '()))
        (values (if e (shared-text-take t* e) t*) s* (if e (add1 told) told))))
    (check-true (<= 4 told 5))
    (check-true (<= (length (shared-own t)) most-silent))
    (check-equal? (text-of (answer s t)) (shared-text-string t)))

  (test-case "an author that hears nothing keeps a bounded number of changes, and an edit from before them loses no text"
    (define-values (_s e) (send (type (view-side 0 (string->rope "ab")) 1 "typed")))
    (define t (for/fold ([t (shared-text "ab")]) ([i (in-range (+ most-own 5))]) (shared-text-change t (format "~a ab" i))))
    (check-equal? (length (shared-own t)) most-own)
    (define t* (shared-text-take t e))
    (check-true (regexp-match? #rx"typed" (shared-text-string t*)))
    (check-equal? (string-length (shared-text-string t*)) (+ 5 (string-length (shared-text-string t))))
    (check-equal? (shared-text-held t*) 1))

  (test-case "with no answer the edits out are bounded, and the rest waits as one and is not lost"
    (define-values (s sent)
      (for/fold ([s (view-side 0 (string->rope ""))] [sent '()]) ([i (in-range (+ most-sent 30))])
        (define-values (s* e) (send (type s i (string (integer->char (+ 97 (modulo i 26)))))))
        (values s* (if e (cons e sent) sent))))
    (check-equal? (length sent) most-sent)
    (check-equal? (length (view-side-ahead s)) (add1 most-sent))
    (check-equal? (string-length (text-of s)) (+ most-sent 30))
    (define t (for/fold ([t (shared-text "")]) ([e (in-list (reverse sent))]) (shared-text-take t e)))
    (define-values (s* last) (send (answer s t)))
    (check-equal? (length (text-edited-replacements last)) 1 "one edit with all of it")
    (check-equal? (shared-text-string (shared-text-take t last)) (text-of s))
    (check-equal? (text-of s*) (text-of s))))
