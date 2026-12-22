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
;; #:label, #:icon, #:item-key, #:enabled? and #:detail are the source's; every other keyword is the
;; items element's (#:selected, #:expanded, #:on-select, #:on-expand, #:name ...).
(require racket/contract/base racket/function "../private/element.rkt" "../item-source.rkt" "../signal.rkt"
         "../elements/list-view.rkt" "base.rkt")
(provide tree (contract-out [tree? (-> any/c boolean?)]))

(define tree
  (control-procedure 'tree list-view-type '(#:label #:icon #:leaf? #:item-key #:enabled? #:detail)
    (lambda (opts pass roots children)
      (define (opt k d) (hash-ref opts k (lambda () d)))   ; d may be a procedure, which hash-ref would call
      (define (source-of roots)
        (tree-source roots children
                     #:label (opt '#:label (lambda (v) (format "~a" v)))
                     #:icon (opt '#:icon (const #f))
                     #:key (opt '#:item-key values)
                     #:leaf? (opt '#:leaf? #f)
                     #:enabled? (opt '#:enabled? (const #t))
                     #:detail (opt '#:detail (const #f))))
      (pass list-view #:style 'list-view #:role 'tree
            #:source (if (signal? roots) (signal-map source-of roots #:equal? eq?) (source-of roots))))))
(define (tree? v) (and (list-view? v) (eq? (list-view-role v) 'tree)))
