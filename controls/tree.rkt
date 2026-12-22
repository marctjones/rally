#lang racket/base
;; The tree (layer 4): a function over items and a tree source (item-source.rkt). Rows are the open
;; branches' items, made as they come into view; Right opens a branch then enters it, Left closes it
;; then climbs, a double click or Return activates.
;;
;;   (tree (list root-dir) directory-children #:label path-name #:icon (lambda (p) 'folder)
;;         #:on-activate (lambda (p) (open-file p)))
;;
;; children is (item -> list of items); #:leaf? says which items have none without asking for them.
;; #:label, #:icon, #:item-key, #:enabled? and #:detail are the source's; every other keyword is the
;; items element's (#:selected, #:expanded, #:on-select, #:on-expand, #:name ...).
(require racket/contract/base racket/function (only-in racket/format ~a) "../private/element.rkt" "../item-source.rkt"
         "../elements/list-view.rkt" "base.rkt")
(provide tree (contract-out [tree? (-> any/c boolean?)]))

(define tree
  (control-procedure 'tree list-view-type
    (properties [label ~a #:contract (takes/c (-> any/c any/c))]
                [icon (const #f) #:contract (takes/c (-> any/c any/c))]
                [leaf? #f #:contract (or/c #f (takes/c (-> any/c any/c)))]
                [item-key values #:contract (takes/c (-> any/c any/c))]
                [enabled? (const #t) #:contract (takes/c (-> any/c any/c))]
                [detail (const #f) #:contract (takes/c (-> any/c any/c))])
    (lambda (opts pass roots children)
      (define (opt k) (hash-ref opts k))
      (pass list-view #:style 'list-view #:role 'tree
            #:source (tree-source roots children
                                  #:label (opt '#:label)
                                  #:icon (opt '#:icon)
                                  #:key (opt '#:item-key)
                                  #:leaf? (opt '#:leaf?)
                                  #:enabled? (opt '#:enabled?)
                                  #:detail (opt '#:detail))))))
(define (tree? v) (and (list-view? v) (eq? (list-view-role v) 'tree)))
