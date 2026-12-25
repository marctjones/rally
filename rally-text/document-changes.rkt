#lang racket/base
;; The kind of change an editor state's undo records (change.rkt): a text's change set together with the text
;; properties it sets and removes, so that undoing a deletion brings back the link that was on the words, and undoing
;; "make this a link" takes the link away.
;;
;; The value is a document: a text and its property set. A change's property steps are in the positions of the text it
;; gives, after the properties there were are mapped through the change set. No two of one key overlap (tidy), so
;; their order does not matter.
;;
;; Two changes that set one property of the same characters cannot both stand. Rebased, the second's does: undoing one
;; person's link leaves the one that someone put there later.
;;
;; Composing loses a little about properties: where a link's end lay among words that one change deleted and the next
;; put back, one change set cannot say. So a change composed for an undo (change-compose with undone) also keeps the
;; changes it is made of, its stages, and applying it takes the properties through them one by one. Its steps are then
;; only an estimate, used where the stages cannot be followed (past a change whose reverse is not known), and it counts
;; as empty only when no stage can have changed a property: by setting or removing one, or by deleting text that had one, which a later
;; stage may put in again without it (rally #426). The changes that change-apply gives have no stages, and say whether they delete such.
(require racket/list racket/match "rope.rkt" "changes.rkt" "change.rkt" "markers.rkt" "properties.rkt")
(provide (struct-out document) document-change document-change-text document-change-properties document-change?
         (struct-out pstep) change-places)

(struct document (text properties))
;; from..to gets value for key, or, when put? is #f, no value.
(struct pstep (from to key value put?) #:transparent)

(struct dchange (text steps stages sets?)     ; sets?: whether it, or a stage of it, can change what properties text has
  #:transparent
  #:property prop:completed (lambda (c exact) (complete c exact))
  #:property prop:named-as (lambda (c original) (struct-copy dchange c [text (changes-plain (dchange-text original))]))
  #:methods gen:change
  [(define (change-apply c d) (apply-change c d))
   (define (change-rebase a b [back #f]) (rebase a b back))
   (define (change-compose a b [undone #f]) (compose a b undone))
   (define (change-depends? c back) (and (dchange? back) (depends? c back)))
   (define (change-joins? a b) (and (dchange? b) (alike? a b)))
   (define (change-empty? c) (and (not (dchange-sets? c)) (changes-empty? (dchange-text c))))
   (define (change-map-selection c sel) (and sel (selection-map sel (dchange-text c))))])
(define (document-change text [steps '()]) (plain-change text (tidy steps)))
(define (plain-change text steps [sets? (pair? steps)]) (dchange text steps #f sets?))
;; stages: #f, or a pair of what comes first, a change or again such a pair, and what comes after; so that adding to
;; it costs the same however long it is.
(define (stages-of c) (or (dchange-stages c) c))
(define (stage-list stages)
  (let loop ([s stages] [later '()] [acc '()])
    (cond [(pair? s) (loop (car s) (cons (cdr s) later) acc)]
          [(pair? later) (loop (car later) (cdr later) (cons s acc))]
          [else (reverse (cons s acc))])))
(define (apply-stages ps stages)
  (for/fold ([ps ps]) ([s (in-list stages)]) (apply-properties ps (dchange-text s) (dchange-steps s))))
;; The ranges of the text that the stages give in which one of them did something.
(define (touched stages)
  (for/fold ([ranges '()]) ([s (in-list stages)])
    (define cs (dchange-text s))
    (define (here from to) (cons (changes-map-pos cs from #:side 'before) (changes-map-pos cs to #:side 'after)))
    (append (for/list ([r (in-list ranges)]) (here (car r) (cdr r)))
            (for/list ([r (in-list (changes-ranges cs))]) (here (car r) (cadr r)))
            (for/list ([s (in-list (dchange-steps s))]) (cons (pstep-from s) (pstep-to s))))))
;; Where in a text the change c does something to it, first to last, each as (cons from to): what it takes out or sets
;; a property on, and an empty range where it only puts something in. For what undo would do (undo-plan-change), that is
;; where the step's text is now.
(define (change-places c)
  (unless (or (changes? c) (dchange? c)) (raise-argument-error 'change-places "a change of a text" c))
  (define text (if (dchange? c) (dchange-text c) c))
  (define steps (if (dchange? c) (dchange-steps c) '()))
  ;; only its places are used, so what it would put back does not matter
  (define back (and (pair? steps) (changes-invert/slice text (lambda (from to) (make-string (- to from) #\space)))))
  (define ranges
    (append (for/list ([r (in-list (changes-ranges text))]) (cons (first r) (second r)))
            (for/list ([s (in-list steps)])
              (cons (changes-map-pos back (pstep-from s) #:side 'before) (changes-map-pos back (pstep-to s) #:side 'after)))))
  ;; those that meet are one
  (for/fold ([places '()] #:result (reverse places)) ([r (in-list (sort ranges < #:key car))])
    (match places
      [(cons (cons from to) before) #:when (<= (car r) to) (cons (cons from (max to (cdr r))) before)]
      [_ (cons r places)])))
(define (document-change? v) (dchange? v))
(define (document-change-text c) (dchange-text c))
(define (document-change-properties c) (dchange-steps c))

;; steps without what a later one of the same key covers. What the later ones cover is kept as a property set, so many
;; steps, such as those of a column put into a long table, are not each compared with all the others.
(define (tidy steps)
  (if (or (null? steps) (null? (cdr steps)))
      (filter some-text? steps)
      (for/fold ([acc '()] [later empty-property-set] #:result acc) ([s (in-list (reverse steps))] #:when (some-text? s))
        (values (append (outside s later) acc) (cover later s)))))
(define (some-text? s) (< (pstep-from s) (pstep-to s)))
(define (cover ps s) (property-set-put ps (pstep-from s) (pstep-to s) (pstep-key s) #t))
;; What a step says of its range, as a key of a property set.
(define (said s) (list (pstep-key s) (pstep-value s) (pstep-put? s)))
(define (cover-said steps) (for/fold ([ps empty-property-set]) ([s (in-list steps)]) (property-set-put ps (pstep-from s) (pstep-to s) (said s) #t)))
;; Steps that say the same of ranges that meet are one step, as the properties they set are one range (properties.rkt). Typing in
;; styled text sets the style on each character: without this, one step of undo would hold a step for each key, and every key
;; that joins it would go through them all.
(define (joined steps)
  (if (or (null? steps) (null? (cdr steps)))
      steps
      (for/list ([r (in-list (property-set->list (cover-said steps)))])
        (match-define (list key value put?) (third r))
        (pstep (first r) (second r) key value put?))))
;; steps without what one of `there` says too.
(define (without steps there)
  (define same (if (null? steps) empty-property-set (cover-said there)))
  (append* (for/list ([s (in-list steps)]) (outside s same (said s)))))
;; What is left of the step s outside the ranges of key, its own, in covered, first to last.
(define (outside s covered [key (pstep-key s)])
  (define-values (pieces at)
    (for/fold ([pieces '()] [at (pstep-from s)])
              ([r (in-list (property-set-in covered (pstep-from s) (pstep-to s)))] #:when (equal? (third r) key))
      (values (cons (struct-copy pstep s [from at] [to (first r)]) pieces) (second r))))
  (filter some-text? (reverse (cons (struct-copy pstep s [from at]) pieces))))
;; As a property's own range is mapped (properties.rkt): what is typed at its edge is outside it.
(define (map-steps steps c)
  (if (or (null? steps) (changes-empty? c))
      steps
      (for*/list ([s (in-list steps)]
                  [from (in-value (changes-map-pos c (pstep-from s) #:side 'after))]
                  [to (in-value (changes-map-pos c (pstep-to s) #:side 'before))]
                  #:when (< from to))
        (struct-copy pstep s [from from] [to to]))))

;; When c does something in more places than this, looking through all of the text's properties costs less.
(define many-places 50)
(define (apply-change c d)
  (define cs (dchange-text c))
  (define back (changes-invert cs (document-text d)))
  (define before (document-properties d))
  (define stages (stage-list (stages-of c)))
  (define after (apply-stages before stages))
  (define places (for/sum ([s (in-list stages)]) (+ 1 (length (dchange-steps s)) (length (changes-ranges (dchange-text s))))))
  (define (windows)
    (if (> places many-places)
        (list (cons 0 (changes-length cs)))
        (append (for/list ([r (in-list (changes-ranges cs))] #:when (< (car r) (cadr r))) (cons (car r) (cadr r)))
                (for/list ([r (in-list (if (dchange-stages c) (touched stages) (map (lambda (s) (cons (pstep-from s) (pstep-to s))) (dchange-steps c))))])
                  (cons (changes-map-pos back (car r) #:side 'before) (changes-map-pos back (cdr r) #:side 'after))))))
  (define properties? (positive? (+ (property-set-count before) (property-set-count after))))
  (values (document (changes-apply cs (document-text d)) after)
          (let ([steps (if properties? (properties-back before cs after back (windows)) '())])
            (plain-change back steps (or (pair? steps) (and properties? (deletes-styled? back after)))))))
;; Whether cs deletes text that has a property in ps.
(define (deletes-styled? cs ps)
  (for/or ([r (in-list (changes-ranges cs))])
    (and (< (first r) (second r)) (pair? (property-set-in ps (first r) (second r))))))
(define (apply-properties ps cs steps)
  (for/fold ([ps (property-set-map ps cs)]) ([s (in-list steps)])
    (if (pstep-put? s)
        (property-set-put ps (pstep-from s) (pstep-to s) (pstep-key s) (pstep-value s))
        (property-set-remove ps (pstep-from s) (pstep-to s) (pstep-key s)))))

;; The steps that, after back has given the text of old again, give its properties too. Only a property that meets
;; deleted text or a step can differ, so only those in the windows, ranges of the old text, are compared.
(define (properties-back old cs new back windows)
  (define (near ps from to) (property-set-in ps (max 0 (sub1 from)) (add1 to)))
  (define wanted (remove-duplicates (append* (for/list ([w (in-list windows)]) (near old (car w) (cdr w))))))
  (define got
    (remove-duplicates
     (for*/list ([w (in-list windows)]
                 [r (in-list (near new (changes-map-pos cs (car w) #:side 'before) (changes-map-pos cs (cdr w) #:side 'after)))]
                 [from (in-value (changes-map-pos back (car r) #:side 'after))]
                 [to (in-value (changes-map-pos back (cadr r) #:side 'before))]
                 #:when (< from to))
       (list* from to (cddr r)))))
  (define (missing-from l) (let ([h (for/hash ([r (in-list l)]) (values r #t))]) (lambda (r) (not (hash-has-key? h r)))))
  (tidy (append (for/list ([r (in-list (filter (missing-from wanted) got))]) (pstep (first r) (second r) (third r) #f #f))
                (for/list ([r (in-list (filter (missing-from got) wanted))]) (pstep (first r) (second r) (third r) (fourth r) #t)))))

(define (rebase a b back)
  (cond
    [(not (dchange? b)) (values #f #f)]
    [else
     (define-values (a* b*) (changes-rebase (dchange-text a) (dchange-text b)))
     (define b-steps (map-steps (dchange-steps b) a*))
     (define b-after (plain-change b* b-steps))
     (define covered (for/fold ([ps empty-property-set]) ([s (in-list b-steps)]) (cover ps s)))
     (define a-steps (append* (for/list ([s (in-list (map-steps (dchange-steps a) b*))]) (outside s covered))))
     (values (if back      ; as if a had come first: b taken back, a, and b again
                 (dchange a* a-steps (cons (stages-of back) (cons (stages-of a) b-after)) (or (dchange-sets? a) (dchange-sets? b) (dchange-sets? back)))
                 (plain-change a* a-steps))
             b-after)]))

(define (compose a b undone)
  (cond
    [(not (dchange? b)) #f]
    [else
     (define text (if undone
                      (changes-compose-undo (dchange-text a) (dchange-text b) (dchange-text undone))
                      (changes-compose (dchange-text a) (dchange-text b))))
     (define steps (tidy (append (map-steps (dchange-steps a) (dchange-text b)) (dchange-steps b))))
     ;; what undone had set, and is set again, needs no step
     (define there (if undone (map-steps (dchange-steps undone) text) '()))
     (define left (joined (if (null? there) steps (without steps there))))
     (if (and undone (not (alike? a b)))
         (dchange text left (cons (stages-of a) (stages-of b)) (or (dchange-sets? a) (dchange-sets? b)))
         (plain-change text left))]))
;; c, a composed change, with what `exact`, the change between the same two values, says and c does not. Text that went in at an edge
;; which an earlier one of the changes had made may stand inside a range as that was before them all: c then does not say that the
;; text is without that property (rally #425). What c says stays also where the value has it anyway, so that it stands when another's
;; step below it is undone.
(define (complete c exact)
  (define missing (without (dchange-steps exact) (dchange-steps c)))
  (define same-text? (changes-same-shape? (dchange-text c) (dchange-text exact)))
  (if (and same-text? (null? missing))
      c
      ;; the steps of both are of the text after them, and true of it
      (plain-change (dchange-text (if same-text? c exact)) (joined (tidy (append (dchange-steps exact) (dchange-steps c)))))))
;; By the text; and by the properties, when c sets one only on what the earlier change put in, or one that the earlier
;; change set there.
(define (depends? c back)
  (define-values (ct bt) (values (dchange-text c) (dchange-text back)))
  (define steps (dchange-steps c))
  (or (changes-depend? ct bt)
      (and (pair? steps)
           (let*-values ([(ct* bt*) (changes-rebase ct bt)] [(left) (map-steps steps bt*)])
             (or (< (length left) (length steps))
                 (for*/or ([b (in-list (map-steps (dchange-steps back) ct*))] [s (in-list left)])
                   (and (equal? (pstep-key s) (pstep-key b)) (< (max (pstep-from s) (pstep-from b)) (min (pstep-to s) (pstep-to b))))))))))
;; Whether both only insert text or both only delete it, as when typing is taken back: one change set then takes
;; properties where the two do.
(define (alike? a b)
  (define (only-text? c) (and (null? (dchange-steps c)) (not (dchange-stages c))))
  (and (only-text? a) (only-text? b) (changes-alike? (dchange-text a) (dchange-text b))))
