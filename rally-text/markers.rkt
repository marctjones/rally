#lang racket/base
;; Markers and selections (docs/TEXT-ENGINE-DESIGN.md §4.2): positions and ranges that move with the
;; text, by mapping through each change set in turn.
;;
;; A marker is a position with a side: 'before stays before text inserted
;; exactly at it, 'after moves past it; a deletion around it moves it to where the deletion was. A
;; marker set is an immutable table from any key to a marker. Mapping it costs one step per marker
;; per change (recorded as deferred in §8: a tree of relative offsets, as decorations use, when an
;; extension needs tens of thousands).
;;
;; A selection is one or more ranges (an anchor and a head; empty is a caret) and which one is main.
;; Ranges are kept sorted and merged: two that overlap merge, and so do a caret and a range it
;; touches. Mapping, as CodeMirror does it: a caret moves past text inserted at it (it is where the
;; typing goes), a range does not grow when text is inserted at either edge, and a range whose text
;; is deleted becomes a caret.
(require racket/list "changes.rkt")
(provide (struct-out marker) marker-map
         marker-set? empty-marker-set marker-set-add marker-set-remove marker-set-ref
         marker-set-position marker-set-count marker-set->list marker-set-map
         (struct-out sel-range) sel-range-from sel-range-to sel-range-empty? caret
         selection? make-selection selection-ranges selection-main-index selection-main
         selection-cursor selection-single selection-map selection-add selection-length-ok?)

;; ---- markers --------------------------------------------------------------------------------------

(struct marker (pos side) #:transparent)
(define (marker-map m c) (marker (changes-map-pos c (marker-pos m) #:side (marker-side m)) (marker-side m)))

(struct marker-set (table) #:transparent)
(define empty-marker-set (marker-set (hash)))
(define (marker-set-add ms key pos #:side [side 'before])
  (unless (memq side '(before after)) (raise-argument-error 'marker-set-add "(or/c 'before 'after)" side))
  (marker-set (hash-set (marker-set-table ms) key (marker pos side))))
(define (marker-set-remove ms key) (marker-set (hash-remove (marker-set-table ms) key)))
(define (marker-set-ref ms key) (hash-ref (marker-set-table ms) key #f))
(define (marker-set-position ms key) (let ([m (marker-set-ref ms key)]) (and m (marker-pos m))))
(define (marker-set-count ms) (hash-count (marker-set-table ms)))
(define (marker-set->list ms) (hash->list (marker-set-table ms)))
(define (marker-set-map ms c)
  (if (changes-empty? c)
      ms
      (marker-set (for/hash ([(k m) (in-hash (marker-set-table ms))]) (values k (marker-map m c))))))

;; ---- selections -----------------------------------------------------------------------------------

(struct sel-range (anchor head) #:transparent)
(define (sel-range-from r) (min (sel-range-anchor r) (sel-range-head r)))
(define (sel-range-to r) (max (sel-range-anchor r) (sel-range-head r)))
(define (sel-range-empty? r) (= (sel-range-anchor r) (sel-range-head r)))
(define (caret pos) (sel-range pos pos))

;; ranges: sorted by from, merged; main: an index into it.
(struct selection (ranges main-index) #:transparent #:property prop:mapped (lambda (s c) (selection-map s c)))
(define (selection-main s) (list-ref (selection-ranges s) (selection-main-index s)))

;; Sorts and merges; the main range is the one the given main one ends up in.
(define (make-selection ranges [main 0])
  (when (null? ranges) (raise-argument-error 'make-selection "a non-empty list of ranges" ranges))
  (unless (and (exact-nonnegative-integer? main) (< main (length ranges)))
    (raise-argument-error 'make-selection "an index of a range" main))
  (define main-r (list-ref ranges main))
  (define sorted (sort (map (lambda (r i) (cons r (= i main))) ranges (range (length ranges)))
                       < #:key (lambda (p) (sel-range-from (car p)))))
  ;; Each entry: (cons range main?).
  (define merged
    (for/fold ([acc '()] #:result (reverse acc)) ([p (in-list sorted)])
      (define r (car p))
      (cond
        [(and (pair? acc)
              (let ([prev (caar acc)])
                (if (or (sel-range-empty? r) (sel-range-empty? prev))
                    (<= (sel-range-from r) (sel-range-to prev))
                    (< (sel-range-from r) (sel-range-to prev)))))
         (define prev (caar acc))
         (define from (min (sel-range-from prev) (sel-range-from r)))
         (define to (max (sel-range-to prev) (sel-range-to r)))
         ;; The merged range keeps the direction of the later one (where the head was moving).
         (define forward? (>= (sel-range-head r) (sel-range-anchor r)))
         (cons (cons (if forward? (sel-range from to) (sel-range to from)) (or (cdar acc) (cdr p))) (cdr acc))]
        [else (cons p acc)])))
  (selection (map car merged) (or (for/first ([p (in-list merged)] [i (in-naturals)] #:when (cdr p)) i) 0)))

(define (selection-cursor pos) (selection (list (caret pos)) 0))
(define (selection-single anchor [head anchor]) (selection (list (sel-range anchor head)) 0))
;; Another range, which becomes the main one.
(define (selection-add s r)
  (make-selection (append (selection-ranges s) (list r)) (length (selection-ranges s))))

(define (map-range r c)
  (cond
    [(sel-range-empty? r) (caret (changes-map-pos c (sel-range-head r) #:side 'after))]
    [else
     ;; What is typed at either end stays outside. Where a change takes away text that starts or ends with the range, that end
     ;; goes to the same end of what stands there now, so a selection that is replaced is still selected (rally #516).
     (define-values (a b) (values (sel-range-from r) (sel-range-to r)))
     (define from (changes-map-pos c a #:side (if (changes-replaced-from? c a) 'before 'after)))
     (define to (changes-map-pos c b #:side (if (changes-replaced-to? c b) 'after 'before)))
     (cond
       [(>= from to) (caret (changes-map-pos c (sel-range-head r) #:side 'after))]
       [(< (sel-range-head r) (sel-range-anchor r)) (sel-range to from)]
       [else (sel-range from to)])]))

(define (selection-map s c)
  (if (changes-empty? c)
      s
      (make-selection (map (lambda (r) (map-range r c)) (selection-ranges s)) (selection-main-index s))))

;; Whether every range is inside a document of length len.
(define (selection-length-ok? s len)
  (for/and ([r (in-list (selection-ranges s))]) (<= 0 (sel-range-from r) (sel-range-to r) len)))
