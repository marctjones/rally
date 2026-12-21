#lang racket/base
;; Accessibility sessions (layer 3; design §9): the seam a platform bridge attaches to. A bridge
;; (AccessKit for VoiceOver, NVDA and Orca, after the MVP) is an adapter: a procedure that takes
;; tree updates. Attaching one sends the whole accessibility tree; after each frame in which anything the
;; tree shows may have changed, the session diffs the new tree against the last one and sends only
;; the nodes that changed, the ids that went away, and the focus. That is AccessKit's TreeUpdate
;; shape, so the bridge is a translation, and controls never know a bridge exists.
;;
;;   (attach-accessibility! r adapter) -> session      adapter: (accessibility-update -> any)
;;   (detach-accessibility! s)
;;   (accessibility-action! s id action [arg]) -> #t when the node supports it, else #f
;;       runs it as input would: a press fires the click, 'focus moves the focus
;;   (accessibility-session-node s id)  the node as last sent, or #f
;;
;;   a11y-update: nodes (flat a11y-nodes whose children are ids), removed (ids), focus (an id or
;;   #f), root (the window node's id). The window node is the root element's node with the open
;;   overlays (menus, tooltips) after its own children.
(require racket/list "element.rkt" "accessibility.rkt" "root.rkt")
(provide attach-accessibility! detach-accessibility! accessibility-action! accessibility-session-node
         (struct-out accessibility-update) accessibility-session?)

(struct accessibility-update (nodes removed focus root) #:transparent)
(struct accessibility-session (root adapter [hook #:mutable] [last #:mutable] [focus #:mutable] [procs #:mutable]))

;; The window's tree: the root element's node with the overlays' nodes after its children.
(define (window-node r)
  (define n (accessibility-root (root-element r)))
  (struct-copy accessibility-node n
               [children (append (accessibility-node-children n)
                                 (append-map accessibility-nodes (reverse (root-overlays r))))]))

;; id -> node with children as ids; and id -> action procedures, kept apart so nodes compare.
(define (flatten n)
  (define nodes (make-hasheqv)) (define procs (make-hasheqv))
  (let loop ([n n])
    (hash-set! procs (accessibility-node-id n) (accessibility-node-actions n))
    (hash-set! nodes (accessibility-node-id n)
               (struct-copy accessibility-node n
                            [actions (accessibility-node-action-names n)]
                            [children (map accessibility-node-id (accessibility-node-children n))]))
    (for-each loop (accessibility-node-children n)))
  (values nodes procs))

(define (focus-of r) (accessibility-focus-id (root-focused r)))

(define (attach-accessibility! r adapter)
  (define s (accessibility-session r adapter #f (hasheqv) #f (hasheqv)))
  (define (hook r) (when (root-accessibility-dirty? r) (send-update! s)))
  (set-accessibility-session-hook! s hook)
  (root-add-frame-hook! r hook)
  (send-update! s)
  s)

(define (detach-accessibility! s) (root-remove-frame-hook! (accessibility-session-root s) (accessibility-session-hook s)))

(define (send-update! s)
  (define r (accessibility-session-root s))
  (set-root-accessibility-dirty?! r #f)
  (define top (window-node r))
  (define-values (nodes procs) (flatten top))
  (define old (accessibility-session-last s))
  (define changed
    (for/list ([(id n) (in-hash nodes)] #:unless (equal? n (hash-ref old id #f))) n))
  (define removed (for/list ([id (in-hash-keys old)] #:unless (hash-ref nodes id #f)) id))
  (define focus (focus-of r))
  (set-accessibility-session-last! s nodes)
  (set-accessibility-session-procs! s procs)
  (unless (and (null? changed) (null? removed) (equal? focus (accessibility-session-focus s)))
    (set-accessibility-session-focus! s focus)
    ((accessibility-session-adapter s)
     (accessibility-update (sort changed < #:key accessibility-node-id) (sort removed <) focus (accessibility-node-id top)))))

(define (accessibility-session-node s id) (hash-ref (accessibility-session-last s) id #f))

;; A node's action, as the platform's assistive technology asks for it. The element's own actions
;; run as its class says; 'focus moves the focus to the element (or, for a virtual child, to the
;; element that holds it, and then runs the child's own 'focus when it has one).
(define (accessibility-action! s id action [arg #f])
  (define r (accessibility-session-root s))
  (define acts (hash-ref (accessibility-session-procs s) id #f))
  (cond
    [(not (and acts (hash-has-key? acts action))) #f]
    [else
     (define f (hash-ref acts action))
     (cond
       [(and (eq? action 'focus) (not f))
        (define el (find-element r id))
        (when el (root-focus! r el))]
       [else (f arg)])
     #t]))

(define (find-element r id)
  (for/or ([top (in-list (cons (root-element r) (root-overlays r)))])
    (for/first ([e (in-list (cons top (element-descendants top)))] #:when (= (element-id e) id)) e)))
