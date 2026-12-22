#lang racket/base
;; Several selections as pure operations (the old 2026-12-18 plan, wave 4, SEL-MODEL).
;;
;; What the layers below already gave (markers.rkt, state.rkt, history.rkt), so none of it is here:
;; a selection is already several ranges, sorted and merged by make-selection (a caret merges with a
;; range it touches, two ranges merge only when they overlap), selection-add, selection-map (a caret
;; moves past text typed at it, a range does not grow, a deleted range becomes a caret, and the
;; mapped ranges are merged again: that is "merge overlaps after an edit"); make-transaction takes a
;; multi-replacement change set and an explicit selection; an undo step stores the selection before
;; and after, so undo-transaction already restores every range.
;;
;; What was missing, and is here:
;; - dropping a range, finding the one at a position, choosing the main one, mapping every range
;;   through a function (a motion), reading every range's text;
;; - "one change per range": each range gives an edit; together they are ONE change set, ONE
;;   transaction (so one undo step) and a selection placed after each edit (multi-edit,
;;   multi-transaction, multi-insert-transaction);
;; - "select every match of a string": text-find-all and selection-select-matches.
;;
;; Everything is immutable and has no GUI.
(require racket/list "rope.rkt" "changes.rkt" "markers.rkt" "state.rkt")
(provide selection-count selection-drop selection-range-at selection-set-main selection-update
         selection-strings
         range-edit range-edit? range-edit-from range-edit-to range-edit-ins range-edit-select
         multi-edit multi-transaction multi-insert-transaction
         text-find-all selection-select-matches)

;; ---- selections -----------------------------------------------------------------------------------

(define (selection-count s) (length (selection-ranges s)))

;; The selection without range i. The main range stays main; when i is the main one, the range
;; before it (or the first) becomes main. The last range cannot be dropped: a selection is never empty.
(define (selection-drop s i)
  (define rs (selection-ranges s))
  (unless (and (exact-nonnegative-integer? i) (< i (length rs)))
    (raise-argument-error 'selection-drop "an index of a range" i))
  (when (null? (cdr rs)) (raise-arguments-error 'selection-drop "a selection keeps at least one range"))
  (define main (selection-main-index s))
  (make-selection (append (take rs i) (drop rs (add1 i)))
                  (cond [(< i main) (sub1 main)] [(= i main) (max 0 (sub1 i))] [else main])))

;; The index of the first range that contains pos or has an edge there (so Command-click on a caret or
;; a selection's edge finds it), or #f.
(define (selection-range-at s pos)
  (for/first ([r (in-list (selection-ranges s))] [i (in-naturals)]
              #:when (<= (sel-range-from r) pos (sel-range-to r)))
    i))

(define (selection-set-main s i)
  (unless (and (exact-nonnegative-integer? i) (< i (selection-count s)))
    (raise-argument-error 'selection-set-main "an index of a range" i))
  (make-selection (selection-ranges s) i))

;; Every range through (f range index) -> range, then sorted and merged: a motion, for every caret
;; at once. The main range is the one the old main one becomes.
(define (selection-update s f)
  (make-selection (for/list ([r (in-list (selection-ranges s))] [i (in-naturals)]) (f r i))
                  (selection-main-index s)))

;; The text of every range, in order.
(define (selection-strings t s)
  (for/list ([r (in-list (selection-ranges s))]) (rope-ref-string t (sel-range-from r) (sel-range-to r))))

;; ---- one change per range -------------------------------------------------------------------------

;; What a range does: replace from..to (in the old document) with ins. select says where the
;; selection is after: 'end a caret after the inserted text (typing; deleting), 'start a caret before
;; it, 'select the inserted text itself (a Format command that keeps what it formatted selected).
(struct range-edit (from to ins select) #:transparent #:constructor-name make-range-edit #:omit-define-syntaxes)
(define (range-edit from to ins #:select [select 'end])
  (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to) (<= from to) (string? ins))
    (raise-arguments-error 'range-edit "needs 0 <= from <= to and a string" "from" from "to" to "insert" ins))
  (unless (memq select '(end start select))
    (raise-argument-error 'range-edit "(or/c 'end 'start 'select)" select))
  (make-range-edit from to ins select))
(define (->edit e)
  (cond [(range-edit? e) e]
        [(and (list? e) (= (length e) 3)) (range-edit (car e) (cadr e) (caddr e))]
        [else (raise-argument-error 'multi-edit "a range-edit, (list from to string) or #f" e)]))

;; One change set and the selection after it, for a document of length len, from one edit (or #f:
;; the range just moves with the text) per range of sel, in the order of (selection-ranges sel).
;; Edits that overlap one another (a Backspace from each of two near carets) are coalesced into one
;; replacement of their union, the inserted texts joined in order; edits that only touch stay apart.
;; The selection: each replacement's caret (or selected text) at its place in the new document, a
;; range with no edit mapped through the change set, then sorted and merged, so carets that the edit
;; has brought together are one. The main range stays main, wherever it ends up.
(define (multi-edit len sel edits)
  (define ranges (selection-ranges sel))
  (unless (and (list? edits) (= (length edits) (length ranges)))
    (raise-arguments-error 'multi-edit "needs one edit (or #f) per range of the selection"
                           "ranges" (length ranges) "edits" edits))
  (define main (selection-main-index sel))
  (define items (for/list ([r (in-list ranges)] [e (in-list edits)] [i (in-naturals)])
                  (list (and e (->edit e)) r (= i main))))
  ;; Edited ones sorted by place, an insertion before a deletion that starts where it is. Groups:
  ;; (list from to ins select main?), newest first while folding.
  (define edited
    (sort (filter car items)
          (lambda (a b) (let ([ea (car a)] [eb (car b)])
                          (or (< (range-edit-from ea) (range-edit-from eb))
                              (and (= (range-edit-from ea) (range-edit-from eb))
                                   (< (range-edit-to ea) (range-edit-to eb))))))))
  (define groups
    (reverse
     (for/fold ([acc '()]) ([it (in-list edited)])
       (define e (car it))
       (define g (list (range-edit-from e) (range-edit-to e) (range-edit-ins e) (range-edit-select e) (caddr it)))
       (cond
         [(and (pair? acc) (< (car g) (cadr (car acc))))
          (define p (car acc))
          (cons (list (car p) (max (cadr p) (cadr g)) (string-append (caddr p) (caddr g)) (cadddr g)
                      (or (list-ref p 4) (list-ref g 4)))
                (cdr acc))]
         [else (cons g acc)]))))
  (define cs (changes len (for/list ([g (in-list groups)]) (list (car g) (cadr g) (caddr g)))))
  ;; Where each group's replacement is in the new document.
  (define placed
    (for/fold ([acc '()] [delta 0] #:result (reverse acc)) ([g (in-list groups)])
      (define start (+ (car g) delta))
      (define end (+ start (string-length (caddr g))))
      (values (cons (cons (case (cadddr g)
                            [(end) (caret end)]
                            [(start) (caret start)]
                            [else (sel-range start end)])
                          (list-ref g 4))
                    acc)
              (+ delta (- (string-length (caddr g)) (- (cadr g) (car g)))))))
  (define kept
    (for/list ([it (in-list items)] #:unless (car it))
      (define r (cadr it))
      (cons (selection-main (selection-map (selection-single (sel-range-anchor r) (sel-range-head r)) cs))
            (caddr it))))
  (define all (append placed kept))
  (values cs (make-selection (map car all) (or (index-where all cdr) 0))))

;; A transaction that makes one edit per range, as one change set: one undo step, and undo restores
;; every range as it was. (f range index) -> a range-edit, a (list from to string) or #f. The
;; transaction's annotations are the given ones (a user event, a time for grouping typing).
(define (multi-transaction s f #:effects [effects '()] #:annotations [anns '()])
  (define ranges (selection-ranges (editor-state-selection s)))
  (define-values (cs sel)
    (multi-edit (editor-state-length s) (editor-state-selection s)
                (for/list ([r (in-list ranges)] [i (in-naturals)]) (f r i))))
  (make-transaction s #:changes cs #:selection sel #:effects effects #:annotations anns))

;; Typing: every range replaced by str, or by its own string when given a list with one per range
;; (pasting as many pieces as there are carets). The user event is 'typing unless the
;; annotations have one.
(define (multi-insert-transaction s what #:annotations [anns '()])
  (define n (selection-count (editor-state-selection s)))
  (define strs (cond [(string? what) (make-list n what)]
                     [(and (list? what) (= (length what) n) (andmap string? what)) what]
                     [else (raise-arguments-error 'multi-insert-transaction
                                                  "needs a string or one string per range" "ranges" n "given" what)]))
  (multi-transaction s (lambda (r i) (range-edit (sel-range-from r) (sel-range-to r) (list-ref strs i)))
                     ;; a later annotation wins
                     #:annotations (cons (cons user-event-annotation 'typing) anns)))

;; ---- every match ----------------------------------------------------------------------------------

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))

;; The matches of query in the text, left to right and not overlapping, as (cons from to), in the text's
;; offsets. case-sensitive? #f compares character by character with char-foldcase, so offsets stay
;; exact. whole-word? wants a non-word character (or an edge) on each side. within: (cons from to), to
;; look only there (a match must lie inside it). An empty query has no matches.
(define (text-find-all t query #:case-sensitive? [case-sensitive? #t] #:whole-word? [whole-word? #f] #:within [within #f])
  (define s (rope->string t))
  (define n (string-length s))
  (define m (string-length query))
  (define lo (if within (car within) 0))
  (define hi (if within (cdr within) n))
  (unless (<= 0 lo hi n) (raise-arguments-error 'text-find-all "the range is not inside the text" "within" within "length" n))
  (define q (if case-sensitive? query (list->string (for/list ([c (in-string query)]) (char-foldcase c)))))
  (define (same? a b) (if case-sensitive? (char=? a b) (char=? (char-foldcase a) b)))
  (define (match-at? i)
    (and (for/and ([k (in-range m)]) (same? (string-ref s (+ i k)) (string-ref q k)))
         (or (not whole-word?)
             (and (or (zero? i) (not (word-char? (string-ref s (sub1 i)))))
                  (or (= (+ i m) n) (not (word-char? (string-ref s (+ i m)))))))))
  (if (zero? m)
      '()
      (let loop ([i lo] [acc '()])
        (cond [(> (+ i m) hi) (reverse acc)]
              [(match-at? i) (loop (+ i m) (cons (cons i (+ i m)) acc))]
              [else (loop (add1 i) acc)]))))

;; A selection with a range on every match, or #f when there is none (Find's "Select All Matches").
;; The main range is the first match at or after near, or the first one when none is.
(define (selection-select-matches t query #:near [near 0] #:case-sensitive? [case-sensitive? #t]
                                  #:whole-word? [whole-word? #f] #:within [within #f])
  (define ms (text-find-all t query #:case-sensitive? case-sensitive? #:whole-word? whole-word? #:within within))
  (and (pair? ms)
       (make-selection (for/list ([m (in-list ms)]) (sel-range (car m) (cdr m)))
                       (or (index-where ms (lambda (m) (>= (car m) near))) 0))))
