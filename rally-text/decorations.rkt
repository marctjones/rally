#lang racket/base
;; Layer 3 of the text engine (docs/TEXT-ENGINE-DESIGN.md §4.3): decorations belong to a view of the
;; text. An extension supplies them; they are never saved, never copied, never in undo. A decoration
;; set is a sorted range set (rangeset.rkt) mapped through each change. Four kinds:
;;
;;   mark     style a range (a spec: color, underline, background, as the renderer will define)
;;   replace  show a range as something else, or nothing, without touching the text (a fold)
;;   widget   something at a position that takes no text (an image preview)
;;   line     style a whole line, or mark it in a margin
;;
;; How each kind maps (recorded in §4.3):
;; - mark and replace: the start maps 'after and the end 'before, so text typed at either edge is
;;   outside the range and text typed inside it is inside (so a fold survives an edit to what it
;;   hides). A range whose text is all deleted is dropped.
;; - widget: its position maps with the widget's own side ('before by default: text typed where it
;;   is goes after it, so an image preview stays with the link it follows). Dropped when the text
;;   on both sides of it is deleted (it was strictly inside a deleted range).
;; - line: kept at a position, mapped 'before, and drawn on the line that position is on. Typing at
;;   the start of the line leaves it there; deleting the line break before it moves it to the line
;;   the two became. Dropped like a widget.
(require racket/list "rangeset.rkt" "changes.rkt" "rope.rkt")
(provide (struct-out decoration) decoration-mark decoration-replace decoration-widget decoration-line
         decoration-set? empty-decoration-set decoration-set decoration-set-add decoration-set-map
         decoration-set->list decoration-set-count decorations-in decorations-on-line
         decoration-set-filter decoration-set-remove-starting decoration-set-invariant-errors
         decoration-set-depth decoration-set-differences)

(struct decoration (kind from to spec side) #:transparent)

(define (check-range who from to)
  (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to) (< from to))
    (raise-arguments-error who "a mark or replace decoration needs a range that is not empty" "from" from "to" to)))
(define (decoration-mark from to spec) (check-range 'decoration-mark from to) (decoration 'mark from to spec #f))
(define (decoration-replace from to [spec #f]) (check-range 'decoration-replace from to) (decoration 'replace from to spec #f))
(define (decoration-widget pos spec #:side [side 'before])
  (unless (memq side '(before after)) (raise-argument-error 'decoration-widget "(or/c 'before 'after)" side))
  (decoration 'widget pos pos spec side))
(define (decoration-line pos spec) (decoration 'line pos pos spec 'before))

(struct decoration-set (rs) #:constructor-name make-decoration-set #:omit-define-syntaxes)
(define empty-decoration-set (make-decoration-set empty-rangeset))

(define (->ent d) (ent (decoration-from d) (decoration-to d) d))
;; The tree's positions are the true ones (a shift moves a whole subtree without touching the values
;; in it), so a decoration is read back with them.
(define (ent->decoration e)
  (define d (ent-value e))
  (if (and (= (decoration-from d) (ent-from e)) (= (decoration-to d) (ent-to e)))
      d
      (struct-copy decoration d [from (ent-from e)] [to (ent-to e)])))
(define (decoration-set [ds '()]) (make-decoration-set (list->rangeset (map ->ent ds))))
(define (decoration-set-add s . ds) (make-decoration-set (rangeset-insert* (decoration-set-rs s) (map ->ent ds))))
(define (decoration-set->list s) (map ent->decoration (rangeset->list (decoration-set-rs s))))
(define (decoration-set-count s) (rangeset-count (decoration-set-rs s)))
(define (decoration-set-filter s keep?) (make-decoration-set (rangeset-filter (decoration-set-rs s) (lambda (e) (keep? (ent->decoration e))))))
;; The decorations starting in from..to (to excluded) taken out, in O(log n + k): (values the set
;; left, those decorations in order).
(define (decoration-set-remove-starting s from to)
  (define-values (rs gone) (rangeset-remove-starting (decoration-set-rs s) from to))
  (values (make-decoration-set rs) (map ent->decoration gone)))

(define (map-decoration e map-pos inside?)
  (define d (ent->decoration e))
  (case (decoration-kind d)
    [(mark replace)
     (define from (map-pos (decoration-from d) 'after))
     (define to (map-pos (decoration-to d) 'before))
     (and (< from to) (let ([d2 (struct-copy decoration d [from from] [to to])]) (ent from to d2)))]
    [else
     (define pos (decoration-from d))
     (and (not (inside? pos))
          (let* ([p (map-pos pos (decoration-side d))] [d2 (struct-copy decoration d [from p] [to p])]) (ent p p d2)))]))

(define (decoration-set-map s c)
  (if (changes-empty? c) s (make-decoration-set (rangeset-map (decoration-set-rs s) c map-decoration))))

;; The decorations that meet from..to: ranges that overlap it, and widgets and line decorations at
;; positions from to to inclusive. A range that only touches it at an edge is not included.
(define (decorations-in s from to)
  (for/list ([e (in-list (rangeset-overlapping (decoration-set-rs s) from to))]
             #:when (let ([d (ent-value e)]) ; its kind; positions from e
                      (or (memq (decoration-kind d) '(widget line))
                          (and (< (ent-from e) to) (> (ent-to e) from))
                          (= from to (ent-from e)))))
    (ent->decoration e)))

;; The line decorations drawn on line (from 1) of text t.
(define (decorations-on-line s t line)
  (define from (rope-line->offset t line))
  ;; Every position from the line's start up to its "\n" is on the line.
  (define to (if (= line (rope-line-count t)) (rope-length t) (sub1 (rope-line->offset t (add1 line)))))
  (for/list ([d (in-list (decorations-in s from to))]
             #:when (and (eq? (decoration-kind d) 'line)
                         (= (rope-offset->line t (decoration-from d)) line)))
    d))

;; Where two sets say different things (rangeset-differences); key is given a decoration, whose places are not to be read.
(define (decoration-set-differences a b key) (rangeset-differences (decoration-set-rs a) (decoration-set-rs b) key))

(define (decoration-set-invariant-errors s) (rangeset-invariant-errors (decoration-set-rs s)))
(define (decoration-set-depth s) (rangeset-max-depth (decoration-set-rs s)))
