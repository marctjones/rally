#lang racket/base
;; What the pointer does, and the text view's other events.
(require racket/list "../../base/geom.rkt" "../../base/text-lib.rkt" "../../tree/element.rkt" "../../mechanisms/input.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" (only-in "../../mechanisms/text-editing.rkt" units-selected) "../../runtime/element-services.rkt" "../../paint-kit/scroll-bar.rkt"
         "state.rkt" "document.rkt" "geometry.rkt" "floats.rkt" "bar.rkt" "column.rkt" "completions.rkt" "change.rkt" "scroll.rkt" "drag.rkt" "keys.rkt" "margin.rkt")
(provide on-event cursor)

(define hold-step scroll-hold-step)   ; ms between the steps of a selection held past the edge, as a held bar's
;; What a click of n selects at p: nothing, the word, the line with its break; the last line of a cell without it, for that
;; one ends the cell.
(define (unit-at el p n)
  (define t (editor-state-text (text-view-document el)))
  (case n
    [(1) (values p p)]
    [(2) (word-range t p)]
    [else (define line (rope-offset->line t p)) (define cell (flow-cell-range (flow-of el) p))
          (values (rope-line->offset t line) (min (if cell (cdr cell) (rope-length t)) (add1 (rope-line-end t line))))]))

(define (on-pointer-down el e)
  (cond
    [(and (eq? (pointer-event-button e) 'left) (not (on-bar? el (event-x e))) (press-margin! el (unzoomed el (event-x e)) (unzoomed el (event-y e)) (pointer-event-clicks e)))
     (claim-press! el)]
    [else (unless (on-bar? el (event-x e)) (close-margin! el))
          (cond [(picture-pressed el e) => (lambda (at) (claim-press! el) (text-view-select! el at (add1 at)))]
                [else (press-text! el e)])]))
;; Where the character is that has the picture beside the text that a press is on: that is selected, so that Delete takes the picture away. A press with a key is for the text.
(define (picture-pressed el e)
  (and (not (on-bar? el (event-x e))) (not (or (mod? e 'shift) (mod? e 'alt)))
       (picture-at el (unzoomed el (event-x e)) (unzoomed el (event-y e)))))
(define (press-text! el e)
  (define drags? (and (eq? (pointer-event-button e) 'left) (= (pointer-event-clicks e) 1) (not (mod? e 'shift))
                      (drags-at? el (event-x e) (event-y e))))
  (set-text-state-pressed-on! (state el) drags?)
  (unless drags? (claim-press! el))
  (cond [drags? (void)]
        [(and (eq? (pointer-event-button e) 'left) (on-bar? el (event-x e)))
         (scroll-bar-press! el (bar-of el) (event-y e))]
        [else (text-down! el e)]))
(define (text-down! el e)
  (define x (unzoomed el (event-x e))) (define y (unzoomed el (event-y e)))
  (define-values (p side) (position-at el x y))
  (define column (gutter-column el x))
  (define s (view el))
  (define adds? (and (eq? (pointer-event-button e) 'left) (mod? e 'alt)))
  (cond
    [column
     (define t (editor-state-text (text-view-document el)))
     (run-callback! el 'on-gutter column (rope-offset->line t (flow-row-start (placed-line-line (placement-line-at (placed el) x y)))))]
    [(and adds? (mod? e 'shift))
     (define from (text-view-state-anchor s))
     (define from-side (if (= from (text-view-state-caret s)) (text-view-state-affinity s) 'after))
     (define f (flow-of el))
     (set-text-state-drag! (state el) (selecting 1 from from '() (list from from-side (flow-x-at f from from-side))))
     (drag-on! el x y)]
    [(mod? e 'shift) (let ([a (if (text-view-state-corners s) (car (text-view-state-corners s)) (text-view-state-anchor s))]) (set-text-state-drag! (state el) (selecting 1 a a '() #f))) (drag-to! el p side)]
    ;; the other button keeps a selection it is pressed on, for a context menu about it
    [(and (eq? (pointer-event-button e) 'right) (for/or ([span (in-list (selected-spans s))]) (<= (car span) p (cdr span))))
     (void)]
    [(and adds? (= (pointer-event-clicks e) 1) (not (one-range? s)) (selection-range-at (text-view-state-selection s) p))
     => (lambda (i) (text-view-set-selection! el (selection-drop (text-view-state-selection s) i)))]
    [else
     (define n (min 3 (pointer-event-clicks e)))
     (define-values (from to) (unit-at el p n))
     (set-text-state-drag! (state el) (selecting n from to (if adds? (ranges-of s) '()) #f))
     (drag-to! el p side)]))
;; The state's drag: the clicks it began with, and the unit it began on, from
;; and to; the ranges that stay beside it; and for a rectangle its first corner, (list position side x), else #f.
(struct selecting (clicks from to beside corner))
;; Extends the selection from the unit the drag began on to the one at p.
(define (drag-to! el p side)
  (define d (text-state-drag (state el)))
  (when d
    (define n (selecting-clicks d)) (define a (selecting-from d)) (define b (selecting-to d)) (define beside (selecting-beside d))
    (define-values (from to) (unit-at el p n))
    (define-values (anchor head) (units-selected a b from to))
    (define caret-side (if (= n 1) side 'before))
    (set-view! el (if (null? beside)
                      (view-move (view-move (view el) anchor) head caret-side #:extend? #t)
                      (view-ranges (view el) (append beside (list (sel-range anchor head))) (length beside) caret-side)))))
;; To the point (x, y) of the view, where the pointer is.
(define (drag-on! el x y)
  (define d (text-state-drag (state el)))
  (cond
    [(and d (selecting-corner d) (not (flow-table-at (flow-of el) (car (selecting-corner d))))) (drag-rectangle! el (selecting-corner d) x y)]
    [else (define-values (p side) (position-at el x y)) (drag-to! el p side)]))
;; A range in each row between the corner's and the one at y, from the corner's x to this one. Rows too short to have
;; any of it get none, unless all are: then each has a caret. A table's rows get none: a drag that starts in one selects as
;; without the keys.
(define (drag-rectangle! el corner x y)
  (define f (flow-of el)) (define s (view el))
  (define-values (pos side x0) (apply values corner))
  (define x1 (- x (column-left-at el x y)))
  (define-values (near at) (placed-near el x y))
  (define r0 (flow-row-at f pos side)) (define r1 (placed-row-row (placement-row-at near at)))
  (define up? (< (flow-row-start r1) (flow-row-start r0)))
  (define end (flow-row-start (if up? r0 r1)))
  (define all   ; (cons range side), from the top down
    (let loop ([r (if up? r1 r0)])
      (cond [(and r (<= (flow-row-start r) end) (not (flow-line? r))) (loop (flow-row-after f r))]
            [(and r (<= (flow-row-start r) end))
             (define-values (a _side) (flow-hit f r x0))
             (define-values (b b-side) (flow-hit f r x1))
             (cons (cons (sel-range a b) b-side) (loop (flow-row-after f r)))]
            [else '()])))
  (define wide (filter (lambda (c) (not (sel-range-empty? (car c)))) all))
  (define cells (if (null? wide) all wide))
  (define main (if up? 0 (sub1 (length cells))))
  (set-view! el (view-ranges s (map car cells) main (cdr (list-ref cells main))
                             (for/hasheqv ([c (in-list cells)]) (values (sel-range-head (car c)) (cons (cdr c) #f))))))
;; The selection follows the pointer. Held past the edge, the text goes on scrolling, faster the further out it is.
(define (drag-at! el x y)
  (define h (full-height el))
  (drag-on! el x (max 0 (min y (sub1 h))))
  (set-text-state-held! (state el) (cons x y))
  (define past (cond [(< y 0) y] [(>= y h) (- y h -1)] [else 0]))
  (define sideways? (and (not (wraps? el)) (not (<= 0 x (view-width el)))))
  (cond
    [(and (= past 0) (not sideways?)) (set-text-state-holding?! (state el) #f) (element-wake! el 0 #f)]
    [(not (text-state-holding? (state el))) (set-text-state-holding?! (state el) #t) (element-wake! el hold-step (lambda (now) (hold! el now)))]))
(define (hold! el now)
  (set-text-state-holding?! (state el) #f)
  (when (and (text-state-drag (state el)) (text-state-held (state el)) (element-enabled? el))
    (define-values (x y) (let ([at (text-state-held (state el))]) (values (car at) (cdr at))))
    (define h (full-height el))
    (define past (cond [(< y 0) y] [(>= y h) (- y h -1)] [else 0]))
    (unless (= past 0)
      (define step (min (view-height el) (+ 6 (/ (abs past) 2))))
      (keep-view! el (scrolled el (text-view-state-of el) (if (< past 0) (- step) step))))
    (drag-on! el x (max 0 (min y (sub1 h))))
    (set-text-state-holding?! (state el) #t)
    (element-wake! el hold-step (lambda (now) (hold! el now)) #:from now)))
(define (let-go! el)
  (define st (state el))
  (set-text-state-drag! st #f) (set-text-state-held! st #f) (set-text-state-holding?! st #f) (set-text-state-pressed-on! st #f)
  (scroll-bar-release! el)
  (measure-later! el))

(define (on-event el e)
  ;; a key that an element in the text did not take is not for the text
  (define on? (and (element-enabled? el)
                   (not (and (memq (event-type e) '(key-down key-sequence compose commit copy cut paste select-all undo redo)) (focus-inside? el)))))
  (case (event-type e)
    [(key-down key-sequence) (cond [(and (text-view-margin-view el) (eq? (key-event-key e) 'escape) (focus-inside? el)) (close-margin! el) #t] [else (and on? (on-key el e))])]
    [(compose commit) (and on? (on-text el e))]
    [(copy cut paste select-all undo redo) (and on? (on-edit el (event-type e)))]
    [(pointer-down) (when on? (on-pointer-down el e)) on?]
    [(pointer-move)
     (cond [(not (and on? (has-state? el 'pressed))) #f]
           [(scroll-bar-move! el (bar-of el) (event-y e)) #t]
           [(text-state-pressed-on (state el)) #t]
           [(text-state-drag (state el)) (drag-at! el (unzoomed el (event-x e)) (unzoomed el (event-y e))) #t]
           [else #f])]
    [(pointer-up) (when (scroll-bar-dragged el) (invalidate! el '(paint))) 
     (when (text-state-pressed-on (state el))
       (define-values (p side) (position-at el (unzoomed el (event-x e)) (unzoomed el (event-y e))))
       (set-view! el (view-move (view el) p side)))
     (let-go! el) #f]
    [(pointer-cancel) (when (scroll-bar-dragged el) (invalidate! el '(paint))) (let-go! el) #f]
    [(pinch) (zoom el e)]
    [(wheel) (or (zoom el e) (wheel! el e))]
    [(focus) (invalidate! el '(paint)) #f]
    [(blur)
     (let-go! el)
     (close-completions! el)
     (keep-view! el (struct-copy text-view-state (view el) [preedit #f]))
     (invalidate! el '(arrange paint)) #f]
    [else #f]))

(define (cursor el x y)
  (cond [(text-state-drag (state el)) 'text]            ; a selection being dragged, wherever it has got to
        [(or (scroll-bar-dragged el) (on-bar? el x) (gutter-column el x) (drags-at? el x y) (picture-at el (unzoomed el x) (unzoomed el y))) 'default]
        [else 'text]))
