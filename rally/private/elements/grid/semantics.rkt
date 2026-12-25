#lang racket/base
;; What assistive technology is told of the rows and the cells in view.
(require racket/string "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/grid-source.rkt"
         "../../base/row-scroll.rkt" (only-in "../../mechanisms/accessibility.rkt" vnode) "table.rkt" "merges.rkt" "geometry.rkt" "selection.rkt"
         "editing.rkt" "heading-menu.rkt")
(provide a11y-rows)

;; A row's cells as text, a tab between them: how a table's row is copied.
(define (row-text el r)
  (define merges (row-merges el r))
  (define (text c)
    (define m (merge-of merges r c))
    (if (and m (not (and (= r (grid-range-top m)) (= c (grid-range-left m))))) "" (grid-view-text-at el r c)))
  (string-join (for/list ([c (in-range (ncols el))]) (text c)) "\t"))

(define (a11y-rows el)
  (define s (src el))
  (define sel (grid-view-selection el))
  (define range (and sel (selected-range el sel)))
  (define left (view-x el))
  (define cols (for/list ([p (in-list (shown-columns el))]) (cons (car p) (+ left (cdr p)))))
  (define gw (gutter-w el)) (define w (view-w el))
  (define merges (merges-shown el))
  (define told (make-hasheq))                 ; a merged cell is one node, in the first row in view that has a part of it
  (define (cell-nodes placed)
    (define r (placed-row-index placed))
    (for*/list ([p (in-list cols)]
                [m (in-value (merge-of (hash-ref merges r '()) r (car p)))]
                #:unless (and m (hash-ref told m #f)))
      (cond
        [m (hash-set! told m #t)
           (define b (merge-rect el m (< r (frozen el))))
           (cell-node (grid-range-top m) (grid-range-left m) (rect-translate b left 0)
                      (add1 (- (grid-range-bottom m) (grid-range-top m))) (add1 (- (grid-range-right m) (grid-range-left m))))]
        [else (cell-node r (car p) (rect (cdr p) (placed-row-y placed) (col-w el (car p)) (placed-row-height placed)) #f #f)])))
  (define (cell-node r c bounds row-span column-span)
    (define key (list 'cell r c))
    (define t (grid-view-text-at el r c))
    (define kind (kind-at el r c))
    (define new? (new-row? el r))
    (vnode key (if (eq? kind 'header) 'column-header (if (eq? kind 'row-header) 'row-header 'cell))
           t #:value t
           #:bounds bounds #:row-span row-span #:column-span column-span
           #:states (append (if (and range (grid-range-contains? range r c)) '(selected) '())
                            (if (and (not new?) (grid-source-loading? s r c)) '(busy) '()))
           #:row-index r #:column-index c
           #:presents (and (not new?) (grid-source-presents s r c)) #:text (lambda () (grid-view-text-at el r c))
           #:actions (let ([a (hasheq 'select (lambda (arg) (when (and (< r (nrows el)) (< c (ncols el))) (select! el (cell-selection r c)))))])
                       (if (editable-at? el r c)
                           (hash-set a 'set-value
                                     (lambda (v)
                                       (define f (property el 'on-edit))
                                       (cond
                                         [new? (when (and (string? v) (not (string=? v ""))) (run-callback! el 'on-row-add c v))]
                                         [(and f (string? v) (not (covered? el r c))) (perform #:element el #:name 'on-edit f (cell-edit (grid-range r c r c) v))])))
                           a))))
  (append
   (if (headings? el)
       (list (vnode '(headings) 'row #f #:bounds (rect left 0 w (heading-h el))
                    #:children (for/list ([p (in-list cols)])
                                 (vnode (list 'heading (car p)) 'column-header (grid-source-column-label s (car p))
                                        #:bounds (rect (cdr p) 0 (col-w el (car p)) (heading-h el))
                                        #:column-index (car p)
                                        #:actions (if (property el 'column-menu)
                                                      (hasheq 'show-menu (lambda (arg) (when (< (car p) (ncols el)) (open-column-menu! el (car p)))))
                                                      (hasheq))))))
       '())
   (for/list ([placed (in-list (rows-shown el))])
     (define r (placed-row-index placed)) (define y (placed-row-y placed)) (define rh (placed-row-height placed))
     (vnode (list 'row r) 'row (row-name el r) #:bounds (rect left y w rh) #:row-index r
            #:text (lambda () (row-text el r))
            #:states (if (and range (<= (grid-range-left range) 0) (>= (grid-range-right range) (sub1 (ncols el)))
                              (<= (grid-range-top range) r (grid-range-bottom range)))
                         '(selected) '())
            #:children (append
                        (if (headings? el)
                            (list (vnode (list 'row-label r) 'row-header (row-name el r)
                                         #:bounds (rect left y gw rh) #:row-index r))
                            '())
                        (cell-nodes placed))))))
