#lang racket/base
;; The semantic tree (layer 2; design §9): what an accessibility bridge (AccessKit, M2's optional
;; rally-a11y package) is handed, and what snapshot tests compare. Each visible element is a node
;; with its id (stable for the element's life), its class's role, a name, a value, its states,
;; and its children; plain containers with no name are flattened into their parent.
;;
;;   (semantic-tree el)       -> (list role name value states children)  for the snapshot tests
;;   (semantic-node-ids el)   ids of the nodes, in tree order
(require racket/list "element.rkt")
(provide semantic-tree semantic-node-ids semantic-nodes)

(struct node (id role name value states children) #:transparent)

(define (prop-or el name default) (if (class-prop (element-class el) name) (prop-ref el name) default))

(define (node-of el)
  (define role (eclass-role (element-class el)))
  (define name (or (prop-ref el 'name)
                   (let ([t (prop-or el 'text #f)]) (and (string? t) (not (string=? t "")) t))))
  (define value
    (case role
      [(text-input) (prop-or el 'value #f)]
      [(list) (prop-or el 'selected #f)]
      [else #f]))
  (define states
    (sort (filter (lambda (s) (memq s '(focused checked disabled pressed)))
                  (remove-duplicates (element-style-states el)))
          symbol<?))
  (define kids (append-map nodes-of (element-children el)))
  (node (element-id el) role name value states kids))

;; A node for el, or its children's nodes when el is a plain container with no name.
(define (nodes-of el)
  (cond
    [(not (element-visible? el)) '()]
    [else
     (define n (node-of el))
     (if (and (memq (node-role n) '(group generic-container)) (not (node-name n)))
         (node-children n)
         (list n))]))

(define (semantic-nodes el) (nodes-of el))
(define (strip n) (list (node-role n) (node-name n) (node-value n) (node-states n) (map strip (node-children n))))
;; The root's node: the root itself is kept even when it is a plain container.
(define (semantic-tree el)
  (define n (node-of el))
  (strip n))
(define (semantic-node-ids el)
  (let loop ([ns (list (node-of el))])
    (append* (for/list ([n (in-list ns)]) (cons (node-id n) (loop (node-children n)))))))
