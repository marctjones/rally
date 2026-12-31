#lang racket/base
;; An element's children put in, taken out and replaced.
(require (only-in "../../base/site.rkt" placed) racket/list "../invoker.rkt" "../change-hooks.rkt" "node.rkt" "reading.rkt" "marks.rkt" "attached.rkt" "carrying.rkt" "base.rkt" "type.rkt" "../property.rkt")
(provide check-free! insert-child! append-child! add-child! remove-child! move-child! set-children! replace-children!)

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
;; ---- from one container into another (rally #1015) --------------------------------------------------
;;
;; child, which is in a container, goes into new-parent, as its child at index: the place it has among new-parent's children
;; once it is out of where it was, so 0 is the first and their number, or no index, the last, also within one container.
;; It is not taken out and put in: it stays the element it is, with its children, its state and what is kept of it, its
;; links go on, nothing that while-attached! began ends, and what it drew is kept. So what a person did to it, and the focus
;; in the same root, stay. It happens at once, in a handler and during a layout alike, as set-children! does.
;;
;; What changes is where it is: both containers are laid out again, it is laid out where the new one's constraints
;; differ, where it showed is damaged, and it and what is in it take the new place's context (theme, direction, enabled?)
;; as when that changes. In another root (a pane torn off into a window) all of it is styled and painted anew, and the
;; root it left lets go of it (the host's `moved`, root/open.rkt).
(define (move-child! child new-parent [index #f])
  (unbroken
    (define (refuse why . fields) (placed (apply raise-arguments-error 'move-child! why "element" child fields)))
    (define old-parent (element-parent child))
    (check-thread! 'move-child! child)
    (check-thread! 'move-child! new-parent)
    (unless old-parent
      (refuse (if (element-host child)
                  "the element is the top of a root or an overlay, which stays where it is"
                  "the element is in no container; put it into one with append-child! or insert-child!")
              "new container" new-parent))
    (when (or (eq? child new-parent) (memq child (element-ancestors new-parent)))
      (refuse "the element would be inside itself" "new container" new-parent))
    (define others (remq child (element-children new-parent)))
    (define i (or index (length others)))
    (unless (<= i (length others))
      (refuse "the index is past the end of the new container's children, counted without the element"
              "index" i "new container" new-parent "children" (length others)))
    (define-values (before after) (split-at others i))
    (define children (append before (cons child after)))
    (cond
      [(not (eq? old-parent new-parent))
       (define from (tree-host-of child)) (define to (tree-host-of new-parent))
       (define context (context-of child))
       ;; a tree that shows nowhere is left as by remove-child!: what the element's style says of leaving shows
       (when (and from (not to)) ((tree-host-leaving from) child))
       (damage! child)                    ; where it was
       (set-element-children! old-parent (remq child (element-children old-parent)))
       (set-element-children! new-parent children)
       (set-element-parent! child new-parent)
       (context-changed!)
       (note-element! old-parent 'children)
       (note-element! new-parent 'children)
       (cond
         [(eq? from to)
          (when to ((tree-host-moved to) child from))
          (define kinds (context-difference context (context-of child)))
          (unless (null? kinds) (invalidate-subtree! child kinds))
          ;; it draws with the look of what it is in
          (when (property child 'look-from) (invalidate! child '(style paint)))
          ;; where it is now, if the new container's layout leaves its bounds as they are; and assistive technology
          ;; hears where all of it is
          (damage! child)
          (when to ((tree-host-subtree to) child '(accessibility)))]
         [else
          ;; it shows for the first time, or on another root's surface, under another theme and scale
          (when to
            (mark-subtree! child all-kinds)
            ((tree-host-subtree to) child all-kinds))
          (rehost! child from to)])
       (invalidate! old-parent '(measure accessibility))
       (invalidate! new-parent '(measure accessibility))]
      [(not (andmap eq? children (element-children new-parent)))
       (set-element-children! new-parent children)
       (note-element! new-parent 'children)
       (invalidate! new-parent '(measure accessibility))])))
;; What el has of where it is: whether it is enabled and shown, and the inherited properties, in the order of context-names.
(define (context-of el)
  (list* (element-enabled? el) (element-shown? el) (for/list ([name (in-list inherited-names)]) (property el name))))
;; What a subtree is marked for when its context was `before` and is `after`: what each property that differs affects.
(define (context-difference before after)
  (for/fold ([kinds '()]) ([name (in-list context-names)] [b (in-list before)] [a (in-list after)] #:unless (equal? a b))
    (for/fold ([kinds kinds]) ([k (in-list (property-spec-affects (hash-ref (element-type-props base-type) name)))])
      (if (memq k kinds) kinds (cons k kinds)))))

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
