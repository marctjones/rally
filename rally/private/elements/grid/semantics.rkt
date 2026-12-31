#lang racket/base
;; What assistive technology is told of the rows and the cells in view.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/grid-source.rkt"
         "../../base/row-scroll.rkt" (only-in "../../mechanisms/accessibility.rkt" vnode) "state.rkt" "table.rkt" "merges.rkt" "geometry.rkt" "selection.rkt"
         "editing.rkt" "../sorting.rkt" "heading-menu.rkt" "copy.rkt" "styled.rkt" (only-in "scroll.rkt" grid-view-scroll-to! show-row! show-column!))
(provide a11y-rows)

(define (a11y-rows el)
  (define s (src el))
  (define sel (grid-view-selection el))
  (define range (and sel (selected-range el sel)))
  (define left (view-x el))
  (define cols (for/list ([p (in-list (shown-columns el))]) (cons (car p) (+ left (cdr p)))))
  (define gw (gutter-w el)) (define w (view-w el))
  (define shown (rows-shown el))
  (define-values (before after) (rows-beside el))
  (define merges (merges-shown el (append (filter (lambda (r) (< r (frozen el))) (shown-rows el)) (map placed-row-index before)
                                          (filter (lambda (r) (>= r (frozen el))) (shown-rows el)) (map placed-row-index after))))
  (define told (make-hasheq))                 ; a merged cell is one node, in the first row in view that has a part of it
  (define (cell-nodes placed beside?)
    (define r (placed-row-index placed))
    (for*/list ([p (in-list cols)]
                [m (in-value (merge-of (hash-ref merges r '()) r (car p)))]
                #:unless (and m (hash-ref told m #f)))
      (cond
        [m (hash-set! told m #t)
           (define b (merge-rect el m r (car p)))
           (cell-node (grid-range-top m) (grid-range-left m) (rect-translate b left 0)
                      (add1 (- (grid-range-bottom m) (grid-range-top m))) (add1 (- (grid-range-right m) (grid-range-left m))) beside?)]
        [else (cell-node r (car p) (rect (cdr p) (placed-row-y placed) (col-w el (car p)) (placed-row-height placed)) #f #f beside?)])))
  (define (cell-node r c bounds row-span column-span beside?)
    (define key (list 'cell r c))
    (define t (grid-view-text-at el r c))
    (define kind (kind-at el r c))
    (define new? (new-row? el r))
    (define mark (let ([st (style-at el r c)]) (and st (cell-style-mark st))))
    (define wrong (let ([e (edit el)]) (and e (eqv? (draft-row e) r) (eqv? (draft-column e) c) (draft-problem e))))
    (vnode key (if (eq? kind 'header) 'column-header (if (eq? kind 'row-header) 'row-header 'cell))
           t #:value t
           #:bounds bounds #:row-span row-span #:column-span column-span #:description (or wrong (and mark (cell-mark-text mark)))
           #:states (append (if (and range (grid-range-contains? range r c)) '(selected) '()) (if wrong '(invalid) '())
                            (if (and (not new?) (grid-source-loading? s r c)) '(busy) '()))
           #:row-index r #:column-index c #:out-of-view? beside?
           #:presents (and (not new?) (grid-source-presents s r c)) #:text (lambda () (grid-view-text-at el r c))
           #:actions (let ([a (hasheq 'select (lambda (arg) (when (and (< r (nrows el)) (< c (ncols el))) (select! el (cell-selection r c)))) 'scroll-into-view (lambda (arg) (grid-view-scroll-to! el r c)))])
                       (if (editable-at? el r c)
                           (hash-set a 'set-value
                                     (lambda (v)
                                       (when (and (string? v) (not (if new? (string=? v "") (covered? el r c))))
                                         (hand-in! el (grid-range r c r c) v new?))))
                           a))))
  (define (row-node placed beside?)
     (define r (placed-row-index placed)) (define y (placed-row-y placed)) (define rh (placed-row-height placed))
     (vnode (list 'row r) 'row (row-name el r) #:bounds (rect left y w rh) #:row-index r
            #:text (lambda () (row-text el r)) #:out-of-view? beside?
            #:actions (hasheq 'scroll-into-view (lambda (arg) (show-row! el r)))
            #:states (if (and range (<= (grid-range-left range) 0) (>= (grid-range-right range) (sub1 (ncols el)))
                              (<= (grid-range-top range) r (grid-range-bottom range)))
                         '(selected) '())
            #:children (append
                        (if (headings? el)
                            (list (vnode (list 'row-label r) 'row-header (row-name el r)
                                         #:bounds (rect left y gw rh) #:row-index r #:actions (hasheq 'scroll-into-view (lambda (arg) (show-row! el r)))))
                            '())
                        (cell-nodes placed beside?))))
  (append
   (if (headings? el)
       (list (vnode '(headings) 'row #f #:bounds (rect left 0 w (heading-h el)) #:actions (hasheq 'scroll-into-view void)        ; it is always in view
                    #:children (for/list ([p (in-list cols)])
                                 (vnode (list 'heading (car p)) 'column-header (grid-source-column-label s (car p))
                                        #:bounds (rect (cdr p) 0 (col-w el (car p)) (heading-h el))
                                        #:column-index (car p)
                                        #:states (sorted-states el (car p))
                                        #:actions (for/fold ([h (hasheq 'scroll-into-view (lambda (arg) (show-column! el (car p))))]) ([a '(show-menu press)] [wanted '(column-menu on-sort)] [do! (list open-column-menu! sort-by!)]
                                                               #:when (property el wanted))
                                                    (hash-set h a (lambda (arg) (when (< (car p) (ncols el)) (do! el (car p))))))))))
       '())
   (if (and (zero? (nrows el)) (property el 'empty)) (list (vnode '(nothing) 'label (property el 'empty) #:bounds (rect (+ left gw) (heading-h el) (- w gw) (row-h el)))) '())
   ;; what is wrong with the text in the editor is said as it comes
   (let ([wrong (let ([e (edit el)]) (and e (draft-problem e)))]) (if wrong (list (vnode '(problem) 'label wrong #:live 'polite)) '()))
   ;; those in view first, so that a merged cell which goes on out of view is told of where it is seen
   (let* ([seen (map (lambda (placed) (row-node placed #f)) shown)] [above (map (lambda (placed) (row-node placed #t)) before)]
          [below (map (lambda (placed) (row-node placed #t)) after)])
     (append above seen below))))
