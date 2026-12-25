#lang racket/base
;; The list, the grid and the text view, by the checks they all pass (view-contract.rkt; rally #459).
(require racket/list racket/set racket/string "view-contract.rkt"
         "../rally/private/base/geom.rkt" "../rally/private/tree/element.rkt" "../rally/private/tree/keys.rkt" "../rally/private/mechanisms/input.rkt"
         "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/text-view-state.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/elements/text-view.rkt")

(define (name i) (format "row ~a" i))
(define (middle-of r) (and r (+ (rect-y r) (/ (rect-h r) 2))))
(define mac? (eq? (current-key-os) 'macosx))
(define shortcut (if mac? 'meta 'control))

(define (a-list role)
  (view-kind (lambda (n direction)
               (list-view #:source (list-source (range n) #:label name) #:role role #:selection 'many #:direction direction))
             list-view-top
             (lambda (el) (property el 'selected))
             (lambda (el) (define keys (sort (set->list (property el 'selected-keys)) <)) (cons (first keys) (last keys)))
             (lambda (el i) (middle-of (list-view-row-rect el i)))
             '(home) '(end) #f))
(check-view-contract "list" (a-list 'list))
(check-view-contract "tree" (a-list 'tree))

;; its columns reach the edge, beside the bar when there is one
(check-view-contract "grid"
  (view-kind (lambda (n direction)
               (grid-view #:source (grid-source #:rows (lambda () n) #:columns (lambda () 3) #:cell (lambda (r c) (name r)))
                          #:headings? #f #:column-width (if (< n 10) 140 136) #:direction direction))
             grid-view-top
             (lambda (el) (grid-selection-end-row (grid-view-selection el)))   ; the end that the keyboard moves
             (lambda (el) (define r (grid-view-selected-range el)) (cons (grid-range-top r) (grid-range-bottom r)))
             (lambda (el i) (middle-of (grid-view-cell-rect el i 0)))
             (list 'home shortcut) (list 'end shortcut) #t))

;; every line is as long as another, so a position says which line it is in
(define line-length 9)
(define (line-of position) (quotient position line-length))
(define (four-digits i) (define s (number->string i)) (string-append (make-string (- 4 (string-length s)) #\0) s))
(check-view-contract "text"
  (view-kind (lambda (n direction)
               (text-view (text-document (string-join (for/list ([i n]) (string-append "row " (four-digits i))) "\n")) #:direction direction))
             (lambda (el) (line-of (text-view-state-top (text-view-state-of el))))
             (lambda (el) (define-values (_anchor caret) (text-view-selection el)) (line-of caret))
             (lambda (el) (define-values (a b) (text-view-selection el)) (cons (line-of (min a b)) (line-of (max a b))))
             (lambda (el i) (middle-of (text-view-position-rect el (* i line-length))))
             (if mac? '(up meta) '(home control)) (if mac? '(down meta) '(end control)) #t))
