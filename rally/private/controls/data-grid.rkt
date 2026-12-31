#lang racket/base
;; The data grid (layer 4; design §12 M7, the Tables design §5.1): a grid-view with a cell bar above
;; it, a function over the primitives. The cell bar names the active cell ("B3") and shows its whole
;; text, which a cell is often too narrow for, or what it is edited from where the source says that is another, and edits it: typing there edits the cell, with the
;; cell showing the text as it is typed; Return commits it and gives the focus back to the grid,
;; Mod-Return commits it to every selected cell, Escape puts the cell's text back.
;;
;;   (data-grid #:source src #:on-edit (lambda (edit) ...) #:frozen-rows 1)
;;   (data-grid-view dg)                 the grid-view inside, for grid-view-... calls
;;
;; It accepts every keyword of grid-view, plus #:cell-bar? (#t: #f leaves only the grid). Those that place it, and
;; those for a whole subtree, are the data grid's own (base.rkt's #:wraps?); the rest are the grid-view's. The bar follows
;; the grid's source and selection, whoever changes them, and the source's data: the source's #:revision
;; says that the data changed (grid-source.rkt). It keeps line breaks (they show as symbols), so editing a cell there never changes text it did not touch.
(require "../base/contract.rkt" (only-in "../tree/signal.rkt" signal-observe!) "../tree/element.rkt" "../mechanisms/layout.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt" (only-in "../base/words.rkt" word)
         "../mechanisms/grid-source.rkt" "../elements/grid-view.rkt" (only-in "../elements/grid/table.rkt" choices-at) "../elements/text-field.rkt" "../elements/text.rkt"
         "../paint-kit/base.rkt")
(provide data-grid
         (contract-out [data-grid? (-> any/c boolean?)]
                       [data-grid-view (-> data-grid? grid-view?)]
                       [data-grid-cell-bar (-> data-grid? (or/c #f text-field?))]))

(define (data-grid? v) (and (element? v) (hash-ref (element-data v) 'data-grid #f) #t))
(define (data-grid-view dg) (vector-ref (hash-ref (element-data dg) 'data-grid) 0))
(define (data-grid-cell-bar dg) (vector-ref (hash-ref (element-data dg) 'data-grid) 1))
(define (data-grid-name dg) (vector-ref (hash-ref (element-data dg) 'data-grid) 2))


;; The bar shows the draft while there is one, else what an edit of the active cell would begin with: typing in the bar begins one.
(define (sync-bar! dg)
  (define gv (data-grid-view dg)) (define bar (data-grid-cell-bar dg))
  (when bar
    (define a (grid-view-active-cell gv))
    (define src (property gv 'source))
    (define name (and a (string-append (grid-source-column-label src (cdr a)) (grid-view-row-label gv (car a)))))
    (set-property! (data-grid-name dg) 'text (or name ""))
    (define v (or (grid-view-draft gv) (and a (grid-view-edit-text-at gv (car a) (cdr a))) ""))
    (unless (equal? v (text-field-value bar)) (set-text-field-value! bar v))
    (set-property! bar 'words (property gv 'words))
    (set-property! bar 'enabled? (and a (grid-view-takes-text? gv (car a) (cdr a)) (not (choices-at gv (car a) (cdr a)))))))

(define-control data-grid grid-view-type #:wraps? #t
  (properties [cell-bar? #t #:contract boolean?] [on-draft #f #:contract (or/c #f (takes/c (-> (or/c #f string?) any)))])
  (lambda (opts pass place . kids)
    (define on-draft (hash-ref opts '#:on-draft #f))
    (define dg-box (box #f))
    (define (dg) (unbox dg-box))
    (define gv
      (pass grid-view #:grow 1
            #:on-draft (lambda (t) (when (dg) (sync-bar! (dg))) (when on-draft (on-draft t)))))
    (define (back-to-grid!) (let ([r (element-root-of gv)]) (when r (root-focus! r gv))))
    (define bar?
      (hash-ref opts '#:cell-bar? #t))
    (define name (text "" #:width 56 #:style-class 'secondary))
    (define bar
      (and bar?
           (text-field "" #:grow 1 #:line-breaks 'keep #:name (word 'cell-contents)
                       #:on-change (lambda (t) (grid-view-set-draft! gv t))
                       #:on-enter (lambda (t)
                                    (when (or (not (grid-view-set-draft! gv t)) (grid-view-commit! gv)) (back-to-grid!)))
                       #:keys (hash '(meta enter)
                                    (lambda ()
                                      (when (or (not (grid-view-set-draft! gv (text-field-value (data-grid-cell-bar (dg))))) (grid-view-commit! gv #:all? #t))
                                        (back-to-grid!)))
                                    'escape
                                    (lambda () (grid-view-cancel-edit! gv) (sync-bar! (dg)) (back-to-grid!))))))
    (define el
      (if bar
          (place column #:gap 4 (row #:gap 6 #:align 'center name bar) gv)
          (place column gv)))
    (hash-set! (element-data el) 'data-grid (vector gv bar name))
    (set-box! dg-box el)
    ;; The bar follows the source's data too (its revision, grid-source.rkt) while the data grid is in a window,
    ;; and catches up as it joins one; a new source is followed in place of the old.
    (define (follow-source!)
      (define revision (grid-source-revision (property gv 'source)))
      (link! el 'cell-bar
             (lambda ()
               (sync-bar! el)
               (define stop (and revision (signal-observe! revision (lambda (_) (sync-bar! el)))))
               (lambda () (when stop (stop))))))
    (watch-properties! gv '(source) follow-source!)
    (watch-properties! gv '(source selection on-edit on-row-add words) (lambda () (sync-bar! el)))
    (follow-source!)
    (sync-bar! el)
    el))
