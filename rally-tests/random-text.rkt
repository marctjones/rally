#lang racket/base
;; Rich texts, edits of them and decorations drawn by lot, and their flows, for the tests that compare what was kept through edits with the text laid
;; out afresh: of heights (rally-text-heights-test.rkt) and of pages (rally-page-layout-test.rkt).
(require racket/list racket/string "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/mechanisms/text-flow.rkt"
         "../rally/private/drawing/font.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt"
         "../rally/private/tree/element.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/text.rkt")
(provide flow-of doc rows words some-text some-words put-property random-edit random-decorations)

(define plain (font #:size 14 #:family 'sans-serif))
(define (flow-of d sources #:width [w 200] #:view-size [view-size (lambda (v) (values 40 30))] #:larger-space? [larger-space? #f] #:floats [floats #f]
                 #:after [after #f] #:cache [cache (make-flow-cache)])
  (make-text-flow (rich-text-rope d) #:theme light-theme #:font plain #:ink "black" #:width w #:properties (rich-text-properties d) #:view-size view-size #:larger-space? larger-space? #:floats floats #:after after #:cache cache
                  #:sources (append (list (styled-text-source (rich-text-properties d)) (paragraph-source (rich-text-properties d))) sources)))
(define (doc s) (rich-text (string->rope s) empty-property-set))
(define (rows f) (let loop ([r (flow-top-row f 0)]) (if r (cons r (loop (flow-row-after f r))) '())))

(define words '#("lorem" "ipsum" "dolor" "sit" "amet" "consectetur" "a" "\u05E9\u05DC\u05D5\u05DD" "e\u0301t"))
(define (some-text)
  (string-append* (for/list ([_ (random 14)]) (if (zero? (random 5)) (list-ref '("\n" "\n\n" "\r\n" "\t") (random 4)) (string-append (vector-ref words (random (vector-length words))) " ")))))
(define (applied d change) (if change (let-values ([(d* _back) (change-apply change d)]) (values d* #f)) (values d #f)))
(define (put-property d from to key value)
  (rich-text (rich-text-rope d) (if value (property-set-put (rich-text-properties d) from to key value) (property-set-remove (rich-text-properties d) from to key))))
;; What a break may say of its paragraph, wrong values too: a name, and what is drawn from
(define paragraph-says
  '((space-before #f 7 30 1) (space-after #f 7 30) (indent-start #f 7 30 1) (list-level #f 1 1 2 3 7) (align #f 7 center end)
    (list-marker #f decimal decimal lower-letter upper-roman none) (list-format #f "%1.%2" "a long format of %3") (list-start #f 4 998 continue)
    (line-spacing #f 1.5 3) (tab-stops #f ((60 start #f)) ((40 center dots) (150 decimal #f)))
    (border-top #f 1 (3 "red")) (border-start #f 5) (border-bottom #f 1) (background #f "yellow" "yellow")))
(define (first-of proc . args) (call-with-values (lambda () (apply proc args)) (lambda l (car l))))
;; -> the document after some edit, and the change set that says so, or #f where the next flow has to find it out
(define (random-edit d)
  (define t (rich-text-rope d)) (define n (rope-length t))
  (define at (random (add1 n)))
  (define table (text-table-at d at))
  (define (plain-edit from to s)
    (define c (changes n (list (list from to s))))
    (values (rich-text (changes-apply c t) (property-set-map (rich-text-properties d) c)) (and (zero? (random 2)) c)))
  (define (by proc . args) (applied d (with-handlers ([exn:fail:contract? (lambda (e) #f)]) (apply first-of proc args))))
  (case (random 13)
    [(12) (values (if (< at n) (put-property d at (add1 at) 'page-break (= 0 (random 2))) d) #f)]
    [(0 1 2) (plain-edit at at (some-text))]
    [(3) (plain-edit at (min n (+ at (random 25))) (some-text))]
    [(4) (plain-edit at (min n (+ at (random 60))) "")]
    [(5) (define end (rope-line-end t (rope-offset->line t at)))      ; what a line break says, of a paragraph
         (if (< end n)
             (let ([said (list-ref paragraph-says (random (length paragraph-says)))])
               (values (put-property d end (add1 end) (car said) (list-ref (cdr said) (random (length (cdr said))))) #f))
             (values d #f))]
    [(6) (define to (min n (+ at (random 80)))) (values (if (< at to) (put-property d at to (list-ref '(bold heading link italic) (random 4)) (list-ref '(1 #f 2) (random 3))) d) #f)]
    [(7) (if table (by insert-table-row d at (list-ref '(above below) (random 2)))
             (by insert-table d at (table-text (for/list ([_ (add1 (random 3))]) (for/list ([_ 2]) (some-words))) #:column-widths (and (zero? (random 2)) '(60 #f)) #:heading-rows (random 2))))]
    [(8) (if table (by delete-table-row d at) (plain-edit at at "\n"))]
    [(9) (if table (by (if (zero? (random 2)) insert-table-column delete-table-column) d at 'after) (plain-edit at at "x"))]
    [(10) (if table
              (let* ([cells (append-map text-table-row-cells (text-table-rows table))] [c (list-ref cells (random (length cells)))])
                (by merge-table-cells d at (text-table-cell-from c)))
              (values d #f))]
    [else ;; what a break says, whatever comes of it: a table that is torn, or two that become one
     (define end (rope-line-end t (rope-offset->line t at)))
     (if (< end n) (values (put-property d end (add1 end) 'ends (list-ref '(#f cell row table) (random 4))) #f) (values d #f))]))
(define (some-words) (string-trim (string-replace (string-replace (some-text) "\n" " ") "\r" "")))
(define (random-decorations n)
  (decoration-set
   (filter values
           (for/list ([_ (random 6)])
             (define a (random (add1 n))) (define b (min n (+ a (random 60))))
             (case (random 6)
               [(0) (and (< a b) (hide-range a b))] [(1) (and (< a b) (replace-range a b "[...]"))] [(2) (virtual-text a "a hint")]
               [(3) (and (< a b) (style-range a b (list-ref '(heading link) (random 2))))]
               [(4) (virtual-text a (inline-view (inputs button-type #:key (random 3) (inputs text-type "ok"))))]
               [else (line-decoration a #:prefix "> " #:wrap-prefix (if (= 0 (modulo a 3)) (wrap-under (modulo a 7)) 12) #:space-before (random 3) #:gutter (list (gutter-mark 'numbers "1")))])))))
