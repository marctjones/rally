#lang racket/base
;; The accessibility tree (layer 2; design §9): what an accessibility bridge is handed (AccessKit through
;; the optional rally-accessibility package, after the MVP), and what snapshot tests compare. This module
;; is platform-free: it builds nodes, and accessibility.rkt (layer 3) diffs them frame to frame
;; and runs the actions a bridge asks for.
;;
;; Each visible element is a node: its id (the element's, stable for its life), its class's role, a
;; name, a value, its states, its bounds in surface coordinates, the actions it supports, a few
;; extra properties (level, position in set, set size, shortcut) and its children. Plain containers
;; with no name are flattened into their parent. A virtualized view (a tree, a menu) has no element
;; per row, so its class gives the rows in view as virtual nodes, each with an id of its own that
;; stays the same for the same row key.
;;
;; A class adds to its node through define-element's #:accessibility hash, each entry a procedure:
;;   'role     (el -> symbol)         the role when it depends on the element (a list or a tree)
;;   'name     (el -> string or #f)   the name when it has no 'name or 'text (a button: its labels)
;;   'presentational-children?  #t: its element children are not nodes (a button's label and icon)
;;   'value    (el -> any)            the node's value (a text field's text, a slider's number)
;;   'states   (el -> list)           more states: 'selected 'expanded 'collapsed 'checked 'busy ...
;;   'actions  (el -> hash)           action -> (el arg -> any): 'press 'toggle 'set-value 'expand
;;                                    'collapse 'select 'show-menu ...; 'focus is added for anything
;;                                    focusable, and accessibility.rkt runs it
;;   'children (el -> list of vnode)  virtual children (below)
;;   'active   (el -> key or #f)      the virtual child that has the focus when the element has it
;;   'extras   (el -> alist)          extra properties of the element's own node: a grid's
;;                                    (row-count . n) and (column-count . n)
;;
;;   (vnode key role name #:value #:states #:bounds #:actions #:level #:position #:set-size #:shortcut
;;          #:row-index #:column-index #:children)
;;     bounds in the element's coordinates; actions: action -> (arg -> any); children: more vnodes
;;     (a grid's row holds its cells), each key unique within the element
;;
;;   (accessibility-tree el)       -> (list role name value states children)   for snapshot tests
;;   (accessibility-tree* el)      -> (list role name value states actions extras children), extras an
;;                               association list of the extra properties that are set
;;   (accessibility-node-ids el)   ids of the nodes, in tree order
;;   (accessibility-nodes el)      the accessibility-node structs for el (a list: el flattened is its children)
;;   (accessibility-root el)       el's node, kept even when it is a plain container
;;   (accessibility-focus-id el)   the node id that has the focus, given the focused element el
(require racket/list "element.rkt" "geom.rkt")
(provide (struct-out accessibility-node) vnode (rename-out [virtual-node? vnode?])
         accessibility-tree accessibility-tree* accessibility-node-ids accessibility-nodes accessibility-root accessibility-focus-id
         accessibility-node-action-names)

(struct accessibility-node (id role name value states bounds actions extras children) #:transparent)
(struct virtual-node (key role name value states bounds actions extras children))

(define (vnode key role name #:value [value #f] #:states [states '()] #:bounds [bounds (rect 0 0 0 0)]
               #:actions [actions (hasheq)] #:level [level #f] #:position [position #f]
               #:set-size [set-size #f] #:shortcut [shortcut #f]
               #:row-index [row-index #f] #:column-index [column-index #f] #:children [children '()])
  (virtual-node key role name value states bounds actions
         (filter cdr `((level . ,level) (position . ,position) (set-size . ,set-size) (shortcut . ,shortcut)
                       (row-index . ,row-index) (column-index . ,column-index)))
         children))

(define (hook el k) (hash-ref (element-type-accessibility (element-type el)) k #f))
(define (prop-or el name default) (if (type-property (element-type el) name) (property el name) default))
(define style-states '(focused checked disabled pressed))

;; A virtual child's id: the same for the same key while el lives.
(define (virtual-id el key)
  (define ids (hash-ref! (element-data el) 'a11y-ids make-hash))
  (hash-ref! ids key fresh-element-id))

(define (node-of el)
  (define role (or (property el 'role)
                   (let ([f (hook el 'role)]) (if f (f el) (element-type-role (element-type el))))))
  (define name (or (property el 'name)
                   (let ([t (prop-or el 'text #f)]) (and (string? t) (not (string=? t "")) t))
                   (let ([f (hook el 'name)]) (and f (f el)))))
  (define value
    (cond [(hook el 'value) => (lambda (f) (f el))]
          [(eq? role 'text-input) (prop-or el 'value #f)]
          [else #f]))
  (define states
    (sort (remove-duplicates
           (append (filter (lambda (s) (memq s style-states)) (element-style-states el))
                   (let ([f (hook el 'states)]) (if f (f el) '()))))
          symbol<?))
  (define actions
    (let ([own (let ([f (hook el 'actions)]) (if f (f el) (hasheq)))])
      (for/hasheq ([(k f) (in-hash own)]) (values k (lambda (arg) (f el arg))))))
  (define bounds (element-absolute-bounds el))
  ;; virtual children first: a tab strip's tabs come before the page it shows
  (define kids (append (let ([f (hook el 'children)]) (if f (map (lambda (v) (virtual el bounds v)) (f el)) '()))
                       (if (hook el 'presentational-children?) '() (append-map nodes-of (element-children el)))))
  (accessibility-node (element-id el) role name value states bounds
             (if (element-focusable? el) (hash-set actions 'focus #f) actions)
             (append (filter cdr (list (cons 'shortcut (prop-or el 'shortcut #f))))
                     (let ([f (hook el 'extras)]) (if f (f el) '())))
             kids))

(define (virtual el origin v)
  (define b (virtual-node-bounds v))
  (accessibility-node (virtual-id el (virtual-node-key v)) (virtual-node-role v) (virtual-node-name v) (virtual-node-value v)
             (sort (remove-duplicates (virtual-node-states v)) symbol<?)
             (rect (+ (rect-x origin) (rect-x b)) (+ (rect-y origin) (rect-y b)) (rect-w b) (rect-h b))
             (virtual-node-actions v) (virtual-node-extras v)
             (for/list ([c (in-list (virtual-node-children v))]) (virtual el origin c))))

;; A node for el, or its children's nodes when el is a plain container with no name.
(define (nodes-of el)
  (cond
    [(not (element-visible? el)) '()]
    [else
     (define n (node-of el))
     (if (and (memq (accessibility-node-role n) '(group generic-container)) (not (accessibility-node-name n)))
         (accessibility-node-children n)
         (list n))]))

(define (accessibility-nodes el) (nodes-of el))
(define (accessibility-root el) (node-of el))
(define (accessibility-node-action-names n) (sort (hash-keys (accessibility-node-actions n)) symbol<?))

(define (strip n)
  (list (accessibility-node-role n) (accessibility-node-name n) (accessibility-node-value n) (accessibility-node-states n)
        (map strip (accessibility-node-children n))))
(define (strip* n)
  (list (accessibility-node-role n) (accessibility-node-name n) (accessibility-node-value n) (accessibility-node-states n)
        (accessibility-node-action-names n) (accessibility-node-extras n) (map strip* (accessibility-node-children n))))
;; The root's node: the root itself is kept even when it is a plain container.
(define (accessibility-tree el) (strip (node-of el)))
(define (accessibility-tree* el) (strip* (node-of el)))
(define (accessibility-node-ids el)
  (let loop ([ns (list (node-of el))])
    (append* (for/list ([n (in-list ns)]) (cons (accessibility-node-id n) (loop (accessibility-node-children n)))))))

(define (accessibility-focus-id el)
  (and el
       (let* ([f (hook el 'active)] [k (and f (f el))])
         (if k (virtual-id el k) (element-id el)))))
