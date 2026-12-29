#lang racket/base
;; Layer 3 of the text engine: text properties belong to the text.
;; They are stored with it, copied and pasted with it, and saved where the format can hold them
;; ("this range was pasted from Word", "this is a link to that note"). A property set is an interval
;; tree (rangeset.rkt) of (key . value) ranges, mapped through each change.
;;
;; Choices (recorded in §4.3):
;; - A property set is kept beside the text in the editor state, not inside the chunk tree: the
;;   chunks stay plain UTF-8, and a document with no properties pays nothing.
;; - Setting a key over a range replaces that key's value there, as Emacs's put-text-property does:
;;   the parts of older ranges of the same key outside it are kept.
;; - A property is a property of the characters, so two ranges that touch with one key and equal values are one: a set
;;   has one form, however it came about, which an undo that says what to put back relies on.
;; - Mapping: like a mark decoration, the start maps 'after and the end 'before. Text typed at the
;;   edge of a link is not part of the link; text typed inside it is. A range whose text is deleted
;;   is dropped. (Emacs's stickiness, per property, is deferred.)
(require "rangeset.rkt" "changes.rkt")
(provide property-set? empty-property-set property-set-put property-set-remove property-set-at
         property-set-in property-set->list property-set-map property-set-slice property-set-paste
         property-set-count property-set-differences property-set-of-key)

(struct property-set (rs) #:transparent)
(define empty-property-set (property-set empty-rangeset))

(define (check who from to)
  (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to) (<= from to))
    (raise-arguments-error who "the range is not a range" "from" from "to" to)))

;; Removes key from from..to, keeping the parts of its ranges outside it. Only the ranges that change are taken out of the
;; tree and put back, so it costs O((k + 1) log n) for k of them, however many there are elsewhere.
(define (property-set-remove ps from to key)
  (check 'property-set-remove from to)
  (define (keyed? e) (equal? (car (ent-value e)) key))
  (define hit
    (if (= from to)
        '()
        (filter (lambda (e) (and (keyed? e) (< (ent-from e) to) (> (ent-to e) from)))
                (rangeset-overlapping (property-set-rs ps) from to))))
  (if (null? hit)
      ps
      (property-set
       (for/fold ([rs (property-set-rs ps)]) ([e (in-list hit)])
         ;; no two ranges of one key overlap, so of those that start here only e has the key
         (define-values (left taken) (rangeset-remove-starting rs (ent-from e) (add1 (ent-from e))))
         (rangeset-insert*
          left
          (append (filter (lambda (t) (not (keyed? t))) taken)
                  (for/list ([piece (in-list (list (ent (ent-from e) (min (ent-to e) from) (ent-value e))
                                                   (ent (max (ent-from e) to) (ent-to e) (ent-value e))))]
                             #:when (< (ent-from piece) (ent-to piece)))
                    piece)))))))

(define (property-set-put ps from to key value)
  (check 'property-set-put from to)
  (define entry (cons key value))
  ;; the ranges that say the same and meet from..to, if only at an edge
  (define (same ps) (filter (lambda (e) (equal? (ent-value e) entry)) (rangeset-overlapping (property-set-rs ps) from to)))
  (cond
    [(= from to) ps]
    [(for/or ([e (in-list (same ps))]) (<= (ent-from e) from to (ent-to e))) ps]     ; it is so already
    [else
     (define cleared (property-set-remove ps from to key))
     ;; what is left of them ends at from or starts at to, and is taken in
     (define touching (same cleared))
     (define start (apply min from (map ent-from touching)))
     (define end (apply max to (map ent-to touching)))
     (define room (if (null? touching) cleared (property-set-remove cleared start end key)))
     (property-set (rangeset-insert (property-set-rs room) (ent start end entry)))]))

;; The properties of the character at pos, as an immutable hash from key to value.
(define (property-set-at ps pos)
  (for/fold ([h (hash)]) ([e (in-list (rangeset-overlapping (property-set-rs ps) pos pos))]
                          #:when (and (<= (ent-from e) pos) (< pos (ent-to e))))
    (hash-set h (car (ent-value e)) (cdr (ent-value e)))))

;; The ranges that overlap from..to, as (list from to key value).
(define (property-set-in ps from to)
  (for/list ([e (in-list (rangeset-overlapping (property-set-rs ps) from to))]
             #:when (and (< (ent-from e) to) (> (ent-to e) from)))
    (list (ent-from e) (ent-to e) (car (ent-value e)) (cdr (ent-value e)))))

(define (property-set->list ps)
  (for/list ([e (in-list (rangeset->list (property-set-rs ps)))])
    (list (ent-from e) (ent-to e) (car (ent-value e)) (cdr (ent-value e)))))
;; The ranges of one key, as (list from to value). It looks at every range, some millions a second.
(define (property-set-of-key ps key)
  (for/list ([e (in-list (rangeset-with (property-set-rs ps) (lambda (entry) (eq? (car entry) key))))]) (list (ent-from e) (ent-to e) (cdr (ent-value e)))))
(define (property-set-count ps) (rangeset-count (property-set-rs ps)))

;; Where two sets say different things (rangeset-differences); key is given (cons key value).
(define (property-set-differences a b key) (rangeset-differences (property-set-rs a) (property-set-rs b) key))

(define (map-property e map-pos inside?)
  (define from (map-pos (ent-from e) 'after))
  (define to (map-pos (ent-to e) 'before))
  (and (< from to) (ent from to (ent-value e))))

(define (property-set-map ps c)
  (cond
    [(or (changes-empty? c) (eqv? 0 (property-set-count ps))) ps]
    [else
     ;; where text went and none came, two equal ranges may touch now
     (for/fold ([ps (property-set (rangeset-map (property-set-rs ps) c map-property))])
               ([r (in-list (changes-ranges c))] #:when (eqv? (caddr r) 0))
       (join-at ps (changes-map-pos c (car r) #:side 'before)))]))
(define (join-at ps pos)
  (define near (rangeset-overlapping (property-set-rs ps) pos pos))
  (for*/fold ([ps ps]) ([a (in-list near)] #:when (= (ent-to a) pos)
                        [b (in-list near)] #:when (and (= (ent-from b) pos) (equal? (ent-value a) (ent-value b))))
    (property-set-put ps (ent-from a) (ent-to b) (car (ent-value a)) (cdr (ent-value a)))))

;; Copying: the properties of from..to, clipped to it and counted from its start.
(define (property-set-slice ps from to)
  (for/list ([r (in-list (property-set-in ps from to))])
    (list (- (max (car r) from) from) (- (min (cadr r) to) from) (caddr r) (cadddr r))))

;; Pasting: a slice's properties put at offset at (after the text itself was inserted there).
(define (property-set-paste ps at slice)
  (for/fold ([ps ps]) ([r (in-list slice)])
    (property-set-put ps (+ at (car r)) (+ at (cadr r)) (caddr r) (cadddr r))))
