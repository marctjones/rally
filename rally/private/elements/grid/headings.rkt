#lang racket/base
;; The keyboard on a grid's column headings, where a press sorts (rally #678), as in a list with columns (list/headings.rkt).
(require "../../tree/element.rkt" "../../mechanisms/grid-source.rkt" "../sorting.rkt" "state.rkt" "table.rkt" "scroll.rkt" "selection.rkt")
(provide heading-on set-heading! to-heading! heading-key!)

;; -> the column whose heading the keyboard is on, or #f
(define (heading-on el)
  (define c (grid-state-heading (state el)))
  (and c (property el 'on-sort) (headings? el) (< c (ncols el)) c))
(define (set-heading! el c)
  (unless (eqv? c (grid-state-heading (state el)))
    (set-grid-state-heading! (state el) c)
    (invalidate! el '(paint accessibility))))
(define (to-heading! el c)
  (and (property el 'on-sort) (headings? el)
       (begin (set-heading! el c) #t)))
;; A key while the keyboard is on a heading: #t when it was the headings'
(define (heading-key! el k mods)
  (define on (heading-on el))
  (define (go! c)
    (when (< -1 c (ncols el))
      (set-heading! el c)
      (grid-view-scroll-to! el (grid-selection-end-row (current el)) c)))
  (define (back!)
    (define s (current el))
    (set-heading! el #f)
    (grid-view-scroll-to! el (grid-selection-end-row s) (grid-selection-end-column s)))
  (cond
    [(not (null? mods)) (set-heading! el #f) #f]
    [else
     (case k
       [(left) (go! (sub1 on)) #t]
       [(right) (go! (add1 on)) #t]
       [(#\space space enter) (sort-by! el on) #t]
       [(down escape) (back!) #t]
       [(up) #t]
       [else (set-heading! el #f) #f])]))
