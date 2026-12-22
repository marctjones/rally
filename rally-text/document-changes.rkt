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
;; as empty only when no stage sets a property. The changes that change-apply gives have no stages.
(require racket/list "rope.rkt" "changes.rkt" "change.rkt" "markers.rkt" "properties.rkt")
(provide (struct-out document) document-change document-change-text document-change-properties document-change?
         (struct-out pstep))

(struct document (text properties))
;; from..to gets value for key, or, when put? is #f, no value.
(struct pstep (from to key value put?) #:transparent)

(struct dchange (text steps stages sets?)     ; sets?: whether it, or a stage of it, sets or removes a property
  #:transparent
  #:methods gen:change
  [(define (change-apply c d) (apply-change c d))
   (define (change-rebase a b [back #f]) (rebase a b back))
   (define (change-compose a b [undone #f]) (compose a b undone))
   (define (change-empty? c) (and (not (dchange-sets? c)) (changes-empty? (dchange-text c))))
   (define (change-map-selection c sel) (and sel (selection-map sel (dchange-text c))))])
(define (document-change text [steps '()]) (plain-change text (tidy steps)))
(define (plain-change text steps) (dchange text steps #f (pair? steps)))
;; stages: #f, or a pair of what comes first, a change or again such a pair, and what comes after; so that adding to
;; it costs the same however long it is.
(define (stages-of c) (or (dchange-stages c) c))
(define (apply-stages ps stages)
  (let loop ([ps ps] [s stages] [later '()])
    (cond [(pair? s) (loop ps (car s) (cons (cdr s) later))]
          [else (define ps* (apply-properties ps (dchange-text s) (dchange-steps s)))
                (if (null? later) ps* (loop ps* (car later) (cdr later)))])))
(define (document-change? v) (dchange? v))
(define (document-change-text c) (dchange-text c))
(define (document-change-properties c) (dchange-steps c))

;; steps without what a later one of the same key covers.
(define (tidy steps)
  (let loop ([steps steps] [acc '()])
    (cond [(null? steps) (reverse acc)]
          [else (loop (cdr steps) (append (reverse (outside (car steps) (cdr steps))) acc))])))
;; What is left of the step s outside those of `others` that have its key.
(define (outside s others)
  (for/fold ([left (if (< (pstep-from s) (pstep-to s)) (list s) '())])
            ([o (in-list others)] #:when (equal? (pstep-key o) (pstep-key s)))
    (append* (for/list ([l (in-list left)])
               (filter (lambda (p) (< (pstep-from p) (pstep-to p)))
                       (if (or (<= (pstep-to o) (pstep-from l)) (<= (pstep-to l) (pstep-from o)))
                           (list l)
                           (list (struct-copy pstep l [to (min (pstep-to l) (pstep-from o))])
                                 (struct-copy pstep l [from (max (pstep-from l) (pstep-to o))]))))))))
;; As a property's own range is mapped (properties.rkt): what is typed at its edge is outside it.
(define (map-steps steps c)
  (if (or (null? steps) (changes-empty? c))
      steps
      (for*/list ([s (in-list steps)]
                  [from (in-value (changes-map-pos c (pstep-from s) #:side 'after))]
                  [to (in-value (changes-map-pos c (pstep-to s) #:side 'before))]
                  #:when (< from to))
        (struct-copy pstep s [from from] [to to]))))

(define (apply-change c d)
  (define cs (dchange-text c))
  (define back (changes-invert cs (document-text d)))
  (define before (document-properties d))
  (define after (apply-stages before (stages-of c)))
  (define windows
    (if (dchange-stages c)
        (list (cons 0 (changes-length cs)))
        (append (for/list ([r (in-list (changes-replacements cs))] #:when (< (car r) (cadr r))) (cons (car r) (cadr r)))
                (for/list ([s (in-list (dchange-steps c))])
                  (cons (changes-map-pos back (pstep-from s) #:side 'before) (changes-map-pos back (pstep-to s) #:side 'after))))))
  (values (document (changes-apply cs (document-text d)) after)
          (plain-change back (properties-back before cs after back windows))))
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
     (define a-steps (append* (for/list ([s (in-list (map-steps (dchange-steps a) b*))]) (outside s b-steps))))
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
     (define left (filter (lambda (s) (not (member s there))) steps))
     (if (and undone (not (alike? a b)))
         (dchange text left (cons (stages-of a) (stages-of b)) (or (dchange-sets? a) (dchange-sets? b)))
         (plain-change text left))]))
;; Whether both only insert text or both only delete it, as when typing is taken back: one change set then takes
;; properties where the two do.
(define (alike? a b)
  (define (only? c insert?)
    (and (null? (dchange-steps c)) (not (dchange-stages c))
         (for/and ([r (in-list (changes-replacements (dchange-text c)))]) (if insert? (= (car r) (cadr r)) (string=? (caddr r) "")))))
  (or (and (only? a #f) (only? b #f)) (and (only? a #t) (only? b #t))))
