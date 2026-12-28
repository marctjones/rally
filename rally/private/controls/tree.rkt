#lang racket/base
;; The tree (layer 4): a function over items and a tree source (item-source.rkt). Rows are the open
;; branches' items, made as they come into view; Right opens a branch then enters it, Left closes it
;; then climbs, a double click or Return activates.
;;
;;   (tree (list root-dir) directory-children #:label path-name #:icon (lambda (p) 'folder)
;;         #:on-activate (lambda (p) (open-file p)))
;;
;; The roots are a list, or a signal of one: the tree then shows what the signal holds, and keeps what is
;; chosen and open by the items' keys. children is (item -> list of items); #:leaf? says which items have none without asking for them.
;; #:label, #:icon, #:item-key, #:enabled?, #:detail and #:cells are the source's; every other keyword is the
;; items element's (#:selected, #:expanded, #:on-select, #:on-expand, #:columns, #:name ...).
;; A tree with #:columns shows the label in the first column and #:cells in the rest (rally #587).
(require "../base/contract.rkt" racket/function (only-in racket/format ~a) "../tree/element.rkt" "../mechanisms/item-source.rkt"
         "../tree/signal.rkt"
         "../elements/list-view.rkt" "../paint-kit/base.rkt")
(provide tree (contract-out [tree? (-> any/c boolean?)]))

(define-control tree list-view-type
  (properties [label ~a #:contract (takes/c (-> any/c any/c))]
              [icon (const #f) #:contract (takes/c (-> any/c any/c))]
              [leaf? #f #:contract (or/c #f (takes/c (-> any/c any/c)))]
              [item-key values #:contract (takes/c (-> any/c any/c))]
              [enabled? (const #t) #:contract (takes/c (-> any/c any/c))]
              [detail (const #f) #:contract (takes/c (-> any/c any/c))]
              [cells (const '()) #:contract (takes/c (-> any/c (listof string?)))])
  (lambda (opts pass roots children)
    (define (opt k) (hash-ref opts k))
    (define (source-of roots)
      (tree-source roots children
                   #:label (opt '#:label)
                   #:icon (opt '#:icon)
                   #:key (opt '#:item-key)
                   #:leaf? (opt '#:leaf?)
                   #:enabled? (opt '#:enabled?)
                   #:detail (opt '#:detail)
                   #:cells (opt '#:cells)))
    (pass list-view #:style 'list-view #:role 'tree
          #:source (if (signal? roots) (signal-map source-of roots #:equal? eq?) (source-of roots)))))
(define (tree? v) (and (list-view? v) (eq? (list-view-role v) 'tree)))
