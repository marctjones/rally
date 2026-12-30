#lang racket/base
;; What if: the whole file a second time, to be changed freely and held against the first. A person raises the rates in one of them, sees
;; what that comes to for each customer, and keeps it or throws it away.
;;
;; A world is the file and what was changed in the world, always: what is changed in the file later shows in each world as well, unless
;; the world says something else about that very thing. So the two differ in nothing but what the person tries out. A world has steps
;; and an Undo of its own, and nothing of it is in the file before it is kept. Keeping it is one step there, which can be taken back.
;;
;; The name and the idea are from "Worlds: Controlling the Scope of Side Effects" by Warth, Ohshima, Kaehler and Kay (2011), where a program
;; sprouts a world, does things in it and commits them, or doesn't. Two that are changed and seen next to each other are
;; what Lunzer and Hornbæk called a subjunctive interface (2008).
(require racket/contract/base racket/list racket/string (except-in "../../../rally/main.rkt" step-number) "../../../rally/work.rkt" "../../../rally/objects.rkt"
         "../../../rally/forms.rkt" "../base/things.rkt" "../base/formula.rkt" "../base/copies.rkt" "model.rkt" "making.rkt" "book.rkt" "commands.rkt")
(provide
 (contract-out
  [struct worlds ([file book?] [others signal?] [shown signal?] [beside? signal?])]
  [struct world ([name string?] [book book?] [base any/c])]
  [make-worlds (-> book? worlds?)]
  [shown-book (-> worlds? signal?)]
  [try-out! (-> worlds? string? any)]                        ; an off-because when it can't be
  [try-in-one! (-> worlds? string? (-> book? any) any)]      ; makes one of nearly that name and does something in it, seen beside the file
  [show-world! (-> worlds? (or/c #f world?) any)]
  [compare! (-> worlds? any/c any)]
  [keep-world! (-> worlds? world? any)]
  [drop-world! (-> worlds? world? any)]
  [world-commands (-> worlds? (listof command?))]
  [totals (-> things? things? (listof (list/c string? string? string?)))]
  ;; ---- in the file
  [worlds->drafts (-> worlds? (listof draft?))]            ; to be read in a signal's proc, which then follows them
  [set-drafts! (-> worlds? (listof draft?) any)]
  [struct draft ([name string?] [author string?] [base things?] [value things?])]))

;; others: the worlds, in the order in which they were made. shown: #f for the file, or a world. beside?: whether both are seen
(struct worlds (file others shown beside?))
;; base: a box with the file's value that the world was last brought up to
(struct world (name book base))
(struct draft (name author base value) #:transparent)

(define following "The file")           ; the author of what a world takes over from the file. Its Undo leaves that alone.
(define (make-worlds b)
  (define ws (worlds b (signal '()) (signal #f) (signal #f)))
  (signal-observe! (book-value b) (lambda (_) (for ([w (in-list (signal-peek (worlds-others ws)))]) (follow! ws w))))
  ws)
(define (shown-book ws) (signal-map (lambda (w) (if w (world-book w) (worlds-file ws))) (worlds-shown ws)))

(define (make-world ws name author base value)
  (define b (make-book (work value #:check problem-in #:undo-wants (lambda (who) (not (equal? who following)))) #:author author #:beside (worlds-file ws)))
  (world name b (box base)))

;; What the file has now goes into the world, but for what was changed in the world itself. Where the two don't go together, as when a table
;; was removed in one and got a record in the other, the world stays as it was, and that is said when it is to be kept.
(define (follow! ws w)
  (define file (worlds-file ws))
  (define v (now file))
  (define b (world-book w))
  (define base (unbox (world-base w)))
  (unless (eq? v base)
    (define-values (new _clashes) (bring-values base (now b) v (lambda (_id _field) following)))
    (unless (problem-in new)
      (set-box! (world-base w) v)
      ;; each step there is one here, under the same name
      (define step (let ([ss (work-steps (signal-peek (book-state file)))]) (and (pair? ss) (first ss))))
      (change! b (if step (work-step-label step) "As in the file") (lambda (_) new) #:author following #:group (list 'following (and step (work-step-id step)))))))

;; ---- what a person does -----------------------------------------------------------------------------

;; From the file, or from the world that is seen
(define (try-out! ws words)
  (define name (string-trim words))
  (define from (signal-peek (worlds-shown ws)))
  (define file (worlds-file ws))
  (cond
    [(string=? name "") (off-because "Say in a few words what you want to try.")]
    [(or (string-ci=? name "The file") (ormap (lambda (w) (string-ci=? name (world-name w))) (signal-peek (worlds-others ws)))) (off-because (format "There is one called ~a already." name))]
    [(signal-peek (book-then file)) (off-because "This is the past: go back to now first")]
    [else
     (define w (make-world ws name (book-author file) (if from (unbox (world-base from)) (now file)) (now (if from (world-book from) file))))
     (with-transaction (signal-update! (worlds-others ws) (lambda (all) (append all (list w)))) (show-world! ws w))]))
(define (try-in-one! ws name f)
  (define taken (map world-name (signal-peek (worlds-others ws))))
  (define free (if (member name taken string-ci=?) (for/first ([i (in-naturals 2)] #:unless (member (format "~a, ~a" name i) taken string-ci=?)) (format "~a, ~a" name i)) name))
  (with-transaction
    (define r (try-out! ws free))
    (cond [(off-because? r) r]
          [else (define w (signal-peek (worlds-shown ws)))
                (f (world-book w))
                (compare! ws #t)])))
(define (show-world! ws w)
  (with-transaction
    (for ([b (list (worlds-file ws) (if w (world-book w) (worlds-file ws)))]) (signal-set! (book-goal b) #f))
    (signal-set! (worlds-shown ws) w)
    (unless w (signal-set! (worlds-beside? ws) #f))
    (place! (if w (world-book w) (worlds-file ws)))))
;; What is looked at may be in the other world only
(define (place! b) (unless (signal-peek (book-current b)) (go-to! b (signal-peek (book-table b))) (unless (signal-peek (book-current b)) (go-to! b (thing-id (first (tables (now b))))))))
(define (compare! ws on?)
  (define all (signal-peek (worlds-others ws)))
  (cond [(null? all) (off-because "There is nothing to compare the file with yet: try something with What If")]
        [else (with-transaction (when (and on? (not (signal-peek (worlds-shown ws)))) (show-world! ws (last all))) (signal-set! (worlds-beside? ws) (and on? #t)))]))

(define (leave! ws w)
  (with-transaction
    (when (eq? w (signal-peek (worlds-shown ws))) (show-world! ws #f))
    (signal-update! (worlds-others ws) (lambda (all) (remq w all)))))
;; One step in the file. The file has all that it had, since the world followed it; if it couldn't, both are brought together here,
;; and what each says otherwise is proposed.
(define (keep-world! ws w)
  (define file (worlds-file ws))
  (define theirs (now (world-book w)))
  (define-values (v clashes) (bring-values (unbox (world-base w)) (now file) theirs (lambda (_id _field) (book-author file))))
  (define wrong (problem-in v))
  (cond
    [(signal-peek (book-then file)) (off-because "This is the past: go back to now first")]
    [wrong (off-because (format "It doesn't go together with the file any more. ~a." wrong))]
    [else
     (define mine (now file))
     (define n (length (changed-cells mine v)))
     (with-transaction
       (leave! ws w)
       (change! file (format "Keep “~a”" (world-name w)) (lambda (_) v))
       (for ([c (in-list clashes)]) (propose! file (clash->proposal c mine theirs (format "“~a”" (world-name w)))))
       (when (pair? clashes) (signal-set! (book-panel file) 'proposed))
       (place! file))
     (say! file (cond [(equal? mine v) (format "“~a” was as the file is, so nothing changed." (world-name w))]
                      [else (format "The file is as in “~a” now: ~a value~a changed. Undo takes all of it back." (world-name w) n (if (= n 1) "" "s"))]))]))
(define (drop-world! ws w)
  (leave! ws w)
  (say! (worlds-file ws) (format "“~a” is gone. The file is as it was." (world-name w))))

(define (world-commands ws)
  (define a-world (kind 'what-if world? #:key world-name #:label world-name #:find (lambda (name _) (findf (lambda (w) (equal? name (world-name w))) (signal-peek (worlds-others ws))))))
  (define (one title) (need a-world title))
  (list
   (command 'what-if "What If…" #:help "Tries something out on the whole file, without changing it. You can see both next to each other, and keep it or not."
            #:takes (list (value-need 'name "What do you want to try? The file stays as it is until you keep it." (text-value #:placeholder "Higher rates") #:done "Try It")) #:run (lambda (name) (try-out! ws name)))
   (command 'show-what-if "Go There" #:help "Shows the file as this one has it." #:takes (list (one "Which one?")) #:run (lambda (w) (show-world! ws w)))
   (command 'compare-what-if "See It Beside the File" #:help "Shows the file and this one next to each other." #:takes (list (one "Which one?")) #:run (lambda (w) (show-world! ws w) (compare! ws #t)))
   (command 'keep-what-if "Keep It" #:help "The file becomes as it is here, in one step." #:takes (list (one "Which one?")) #:run (lambda (w) (keep-world! ws w)))
   (command 'drop-what-if "Throw It Away" #:help "The file stays as it is." #:takes (list (one "Which one?")) #:icon 'delete #:run (lambda (w) (drop-world! ws w)))))

;; ---- what it comes to -------------------------------------------------------------------------------

;; For each field that is worked out and gives numbers: what it adds up to over all records, where the two differ
(define (totals before after)
  (define (sum s table f)
    (define vs (for*/list ([r (in-list (table-records s table))] [v (in-value (how-value (record-how s (thing-id r) f)))] #:unless (eq? v 'empty)) v))
    (and (pair? vs) (andmap rational? vs) (apply + vs)))
  (for*/list ([t (in-list (tables after))] #:when (store-thing before (thing-id t))
              [f (in-list (table-fields after (thing-id t)))] #:when (equal? "formula" (field-type f))
              [g (in-value (findf (lambda (g) (equal? (field-id f) (field-id g))) (table-fields before (thing-id t))))] #:when (and g (equal? "formula" (field-type g)))
              [old (in-value (sum before (thing-id t) g))] [new (in-value (sum after (thing-id t) f))] #:when (and old new (not (= old new))))
    (list (format "~a, all ~a" (field-label f) (string-downcase (thing-field t 'name))) (number->words old) (number->words new))))

;; ---- in the file ------------------------------------------------------------------------------------

(define (worlds->drafts ws)
  (for/list ([w (in-list (signal-ref (worlds-others ws)))])
    (define v (signal-ref (book-value (world-book w))))
    (draft (world-name w) (book-author (world-book w)) (unbox (world-base w)) v)))
(define (set-drafts! ws ds)
  (with-transaction
    (signal-set! (worlds-shown ws) #f) (signal-set! (worlds-beside? ws) #f)
    (signal-set! (worlds-others ws)
                 (for/list ([d (in-list ds)])
                   (define w (make-world ws (draft-name d) (draft-author d) (draft-base d) (draft-value d)))
                   (follow! ws w)
                   w))))
