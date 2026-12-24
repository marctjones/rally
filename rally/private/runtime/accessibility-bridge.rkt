#lang racket/base
;; Accessibility sessions (layer 3; design §9): the seam a platform bridge attaches to. A bridge
;; (AccessKit for VoiceOver, NVDA and Orca, after the MVP) is an adapter: a procedure that takes
;; tree updates. Attaching one sends the whole accessibility tree; after each frame in which anything the
;; tree shows may have changed, the session diffs the new tree against the last one and sends only
;; the nodes that changed, the ids that went away, and the focus. That is AccessKit's TreeUpdate
;; shape, so the bridge is a translation, and controls never know a bridge exists.
;;
;;   (attach-accessibility! r adapter #:start? [#t]) -> session      adapter: (accessibility-update -> any)
;;   (accessibility-session-start! s)   the whole tree now, if it was attached with #:start? #f and not started since. Till
;;       then no tree is made: that walks every element, after each frame, for nobody (#399)
;;   (detach-accessibility! s)
;;   (accessibility-action! s id action [arg]) -> #t when the node supports it, else #f
;;       runs it as input would: a press fires the click, 'focus moves the focus
;;   (accessibility-session-node s id)  the node as last sent, or #f
;;   (window-node r)   the whole tree now, open overlays included: what a session sends first, and what
;;       rally/test finds in
;;
;;   accessibility-update: nodes (flat accessibility-nodes whose children are ids and whose actions are
;;   names; content is the text-content itself; text and presents are left out, since a thunk or an
;;   opaque value says nothing about whether the node changed), removed (ids), focus (an id or #f),
;;   root (the window node's id), announcements (what live nodes' changes say: (cons 'polite text)
;;   or (cons 'assertive text), for a platform that speaks them itself), live (id -> the node as it was
;;   built, or #f: its whole text and its text-bounds can be read from it, for a platform that is asked
;;   for more than the update says; good until the next update, and the newest tree's even when no
;;   update was sent for it). The window node is the root
;;   element's node with the open overlays (menus, tooltips) after its own children.
(require racket/contract/base racket/list "../tree/element.rkt" "../mechanisms/accessibility.rkt" "root.rkt")
(define id/c exact-positive-integer?)
(provide
 (contract-out
  [attach-accessibility! (->* (root? (-> accessibility-update? any)) (#:start? boolean?) accessibility-session?)]
  [accessibility-session-start! (-> accessibility-session? void?)]
  [detach-accessibility! (-> accessibility-session? void?)]
  [accessibility-action! (->* (accessibility-session? id/c symbol?) (any/c) boolean?)]
  [accessibility-session-node (-> accessibility-session? id/c (or/c #f accessibility-node?))]
  [accessibility-session? (-> any/c boolean?)]
  [window-node (-> root? accessibility-node?)]
  [struct accessibility-update
    ([nodes (listof accessibility-node?)] [removed (listof id/c)] [focus (or/c #f id/c)] [root id/c]
     [announcements (listof (cons/c (or/c 'polite 'assertive) string?))]
     [live (-> id/c (or/c #f accessibility-node?))])]))

(struct accessibility-update (nodes removed focus root announcements live) #:transparent)
(struct accessibility-session (root adapter [hook #:mutable] [last #:mutable] [focus #:mutable] [live #:mutable] [started? #:mutable]))

;; The window's tree: the root element's node with the overlays' nodes after its children; under a modal overlay, only its
;; nodes and those of what is above it.
(define (window-node r)
  (define n (accessibility-root (root-element r)))
  (define overlays (reverse (root-overlays r)))
  (define modal (root-modal r))
  (struct-copy accessibility-node n
               [children (append (if modal '() (accessibility-node-children n))
                                 (append-map accessibility-nodes (if modal (memq modal overlays) overlays)))]))

;; id -> node with children as ids, without what does not compare; and id -> the node itself.
(define (flatten n)
  (define nodes (make-hasheqv)) (define live (make-hasheqv))
  (let loop ([n n])
    (hash-set! live (accessibility-node-id n) n)
    (hash-set! nodes (accessibility-node-id n)
               (struct-copy accessibility-node n
                            [actions (accessibility-node-action-names n)]
                            [presents #f] [text #f] [text-bounds #f] [content (accessibility-node-read-content n)]
                            [children (map accessibility-node-id (accessibility-node-children n))]))
    (for-each loop (accessibility-node-children n)))
  (values nodes live))

(define (focus-of r) (accessibility-focus-id (root-focused r)))

(define (attach-accessibility! r adapter #:start? [start? #t])
  (define s (accessibility-session r adapter #f (hasheqv) #f (hasheqv) #f))
  (define (hook r)
    (when (root-accessibility-dirty? r)
      (if (accessibility-session-started? s)
          (send-update! s)
          (set-root-accessibility-dirty?! r #f))))   ; the start tells it all, and a root that stays dirty asks for frames
  (set-accessibility-session-hook! s hook)
  (root-add-frame-hook! r hook)
  (when start? (accessibility-session-start! s))
  s)
(define (accessibility-session-start! s)
  (unless (accessibility-session-started? s)
    (set-accessibility-session-started?! s #t)
    (send-update! s)))

(define (detach-accessibility! s)
  (root-remove-frame-hook! (accessibility-session-root s) (accessibility-session-hook s)))

(define (send-update! s)
  (define r (accessibility-session-root s))
  (set-root-accessibility-dirty?! r #f)
  (define top (window-node r))
  (define-values (nodes live) (flatten top))
  (define old (accessibility-session-last s))
  (define changed
    (for/list ([(id n) (in-hash nodes)] #:unless (equal? n (hash-ref old id #f))) n))
  (define removed (for/list ([id (in-hash-keys old)] #:unless (hash-ref nodes id #f)) id))
  (define ordered (sort changed < #:key accessibility-node-id))
  ;; the first update is the tree as it stands: nothing in it has just happened
  (define announcements (if (hash-empty? old) '() (filter-map (lambda (n) (announcement old n)) ordered)))
  (define focus (focus-of r))
  (set-accessibility-session-last! s nodes)
  (set-accessibility-session-live! s live)
  (unless (and (null? changed) (null? removed) (equal? focus (accessibility-session-focus s)))
    (set-accessibility-session-focus! s focus)
    ((accessibility-session-adapter s)
     (accessibility-update ordered (sort removed <) focus (accessibility-node-id top) announcements
                           (lambda (id) (hash-ref (accessibility-session-live s) id #f)))))
  (void))

;; What a live node's change says: its new value or name, when that differs from the last one sent.
(define (announcement old n)
  (define live (accessibility-node-live n))
  (define (says n)
    (define v (accessibility-node-value n))
    (cond [(assq 'value-text (accessibility-node-extras n)) => cdr]   ; "40 percent", not 40
          [(string? v) v] [v (format "~a" v)] [else (accessibility-node-name n)]))
  (define before (hash-ref old (accessibility-node-id n) #f))
  (define now (and live (says n)))
  (and now (not (string=? now "")) (not (equal? now (and before (says before))))
       (cons live now)))

(define (accessibility-session-node s id) (hash-ref (accessibility-session-last s) id #f))

;; A node's action, as the platform's assistive technology asks for it. The element's own actions
;; run as its class says; 'focus moves the focus to the element (or, for a virtual child, to the
;; element that holds it, and then runs the child's own 'focus when it has one).
(define (accessibility-action! s id action [arg #f])
  (define r (accessibility-session-root s))
  (define n (hash-ref (accessibility-session-live s) id #f))
  (define acts (and n (accessibility-node-actions n)))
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
