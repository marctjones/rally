#lang racket/base
;; An element's children put in, taken out and replaced.
(require (only-in "../../base/site.rkt" placed) racket/list "../invoker.rkt" "../change-hooks.rkt" "node.rkt" "reading.rkt" "marks.rkt" "attached.rkt" "carrying.rkt")
(provide check-free! insert-child! append-child! add-child! remove-child! set-children! replace-children!)

;; An element is in one container, and goes into another once it is taken out of the first: taken
;; silently, it would vanish from a tree whose code still counts on it (rally #63). who: what is
;; asked to hold it.
(define (check-free! who child [container #f])
  (define (refuse why . fields) (placed (apply raise-arguments-error who why "element" child fields)))
  (define into (if container (list "new container" container) '()))
  (cond
    [(element-parent child)
     => (lambda (p) (apply refuse "the element is already in a container; take it out first, with remove-child!" "its container" p into))]
    [(element-host child) (apply refuse "the element is already the top of a root or an overlay" into)]
    [(and container (eq? child (element-root container))) (apply refuse "the element would be inside itself" into)]))

;; child, with its subtree, is now parent's: every element of the subtree is marked as new, in one
;; walk that climbs nowhere, and the tree's host hears of the subtree once.
(define (adopt! parent child)
  (set-element-parent! child parent)
  (context-changed!)
  (mark-subtree! child all-kinds)
  (define host (element-host (element-root parent)))
  (when host
    ((tree-host-subtree host) child all-kinds)
    (join! child host)))
(define (orphan! child)
  (define host (element-host (element-root child)))
  (when host ((tree-host-leaving host) child))
  (damage! child)                     ; where it was
  (set-element-parent! child #f)
  (context-changed!)
  (when host (leave! child host)))

(define (insert-child! parent child i)
  (unbroken
    (check-thread! 'insert-child! parent)
    (check-free! 'insert-child! child parent)
    (define-values (before after) (split-at (element-children parent) i))
    (set-element-children! parent (append before (cons child after)))
    (adopt! parent child)
    (invalidate! parent '(measure accessibility))))
(define (append-child! parent child) (add-child! 'append-child! parent child))
(define (add-child! who parent child)
  (unbroken
    (check-thread! who parent)
    (check-free! who child parent)
    (set-element-appended! parent (cons child (element-appended parent)))
    (adopt! parent child)
    (invalidate! parent '(measure accessibility))))
(define (remove-child! parent child)
  (unbroken
    (check-thread! 'remove-child! parent)
    (unless (eq? (element-parent child) parent)
      (raise-arguments-error 'remove-child! "the element is not in that container" "element" child "container" parent))
    (orphan! child)
    (set-element-children! parent (remq child (element-children parent)))
    (invalidate! parent '(measure accessibility))))
;; parent's children become exactly `children`, in one pass: those that leave are let go, those that
;; arrive are adopted, and those that stay keep everything, wherever they now stand (the parent is
;; laid out again and places them).
(define (set-children! parent children)
  (replace-children! parent children)
  ;; children that are made only when they are laid out, of an element that carry-state! found without any
  (define from (and (pair? children) (element-datum parent 'carry-from #f)))
  (when from
    (hash-remove! (element-data parent) 'carry-from)
    (carry-children! (car from) children (cdr from))))
;; The same for a layout that is still gathering its children, since it has to have them to know which it wants: what
;; carry-state! has for them waits until it has them all, and says so with set-children!.
(define (replace-children! parent children)
  (unbroken
    (check-thread! 'set-children! parent)
    (define old (element-children parent))
    (unless (and (= (length old) (length children)) (andmap eq? old children))
      (define staying (for/hasheq ([c (in-list children)]) (values c #t)))
      (unless (= (hash-count staying) (length children))
        (raise-arguments-error 'set-children! "an element is given twice" "children" children))
      (define arriving (filter (lambda (c) (not (eq? (element-parent c) parent))) children))
      (for ([c (in-list arriving)]) (check-free! 'set-children! c parent))
      (for ([c (in-list old)] #:unless (hash-ref staying c #f)) (orphan! c))
      (set-element-children! parent children)
      (note-element! parent 'children)
      (for ([c (in-list arriving)]) (adopt! parent c))
      (invalidate! parent '(measure accessibility)))))
