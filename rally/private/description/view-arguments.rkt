#lang racket/base
;; A description's properties as the arguments of its element, a procedure for each kind of view (rally #605).
(require racket/set "../tree/action.rkt" "../mechanisms/item-source.rkt" "../tree/property.rkt" "../mechanisms/grid-source.rkt"
         "../tree/element.rkt" "../tree/view-values.rkt" "view-kinds.rkt" "view-editor.rkt" "view-grid.rkt" "view-node.rkt" "view-drag.rkt")
(provide arguments-of)

;; What the arguments of one element are made from: the description, the node for the last one, or #f, and what lives as long as the element.
;; now, before: the properties that the description has, and those that the last one had. report: (id value), sends an event.
(struct making (view was self now before report))
(define (now-of m name [default #f]) (hash-ref (making-now m) name default))
(define (element-of m) (live-element (making-self m)))
(define (part-of m) (live-part (making-self m)))

;; name -> value. An argument that is not itself data (a callback, a source) is the one made last time
;; while the properties it is made from are equal, so the skip check sees it is the same.
(define (arguments-of was v self on-event)
  (define key (description-key v))
  (define m (making v was self (description-properties v) (if was (description-properties (node-description was)) (hasheq))
                    (lambda (id value) (on-event (view-event id key value)))))
  (case (description-kind v)
    [(editor) (editor-arguments m)]
    [(grid) (grid-arguments m)]
    [(list table) (list-arguments m)]
    [(field) (field-arguments m)]
    [(button) (button-arguments m)]
    [else (with-keys m (own-arguments m))]))      ; a text, a row, a column, a form

;; ---- what the kinds share --------------------------------------------------------------------------------
;; The argument name, made by make unless it was made last time of the same: names are the properties it is made from.
(define (made-from m names name make)
  (define was (making-was m))
  (define last (and was (hash-ref (node-arguments was) name #f)))
  (if (and last (for/and ([n (in-list names)]) (equal? (now-of m n) (hash-ref (making-before m) n #f)))) last (make)))
;; The argument for the property name, which a person can change too.
(define (shared m name argument make)
  (define was (making-was m))
  (case (if (and was (hash-has-key? (node-arguments was) argument)) (asks was (making-view m) (making-self m) name) 'set)
    [(same) (hash-ref (node-arguments was) argument)]
    [(echo) (property (element-of m) argument)]
    [(set) (make)]))
;; The callback for an event: it sends what the property's table says the event carries (tree/property.rkt), as read makes it; #f is no news.
(define (callback m p id [read #f])
  (define form (property-spec-described p))
  (define of (event-form-of form))
  (lambda arguments
    (define el (element-of m))
    (define told (apply (event-form-value form) el arguments))
    (define value (if read (read told) told))
    (when (or value (not read))
      (when of (reported! (making-self m) of (reported-as el of value)))
      ((making-report m) id value))))
;; what a description would give for the property el has now
(define (reported-as el name value)
  (case name
    [(value selection) value]
    [else (property el name)]))

;; The arguments that the properties become, one by one, added to args. apart: the properties that the kind makes something of by itself, and
;; those that say nothing to the element. special: (name x) -> the argument for one that this kind takes in its own way, or not-special.
;; read: as callback has it.
(define not-special (string->uninterned-symbol "not special"))
(define (own-arguments m [args (hasheq)] #:apart [apart '()] #:special [special (lambda (name x) not-special)] #:read [read #f])
  (for/fold ([args args]) ([p (in-list (kind-properties (description-kind (making-view m))))]
                           #:when (hash-has-key? (making-now m) (property-spec-name p))
                           #:unless (memq (property-spec-name p) apart))
    (define name (property-spec-name p))
    (define x (now-of m name))
    (cond
      [(callback-property? p) (if x (hash-set args name (made-from m (list name 'kind) name (lambda () (callback m p x read)))) args)]
      [(eq? name 'keys) args]                 ; with-keys
      [else
       (define own (special name x))
       (hash-set args name (if (eq? own not-special) (usual-argument m name x) own))])))
(define (usual-argument m name x)
  (define report (making-report m))
  (case name
    [(drag) (and x (made-from m '(drag) name (lambda () (drag-made x report))))]
    [(drop) (and x (made-from m '(drop) name (lambda () (drop-made x report))))]
    [(checked? selected expanded column-widths) (shared m name name (lambda () x))]
    [else x]))

;; args with the key bindings that the description gives, and those of its actions, which are in the menu that args has. chosen: gives what an action
;; or a key is about.
(define (with-keys m args [chosen (lambda () #f)])
  (define keys (now-of m 'keys (hash))) (define actions (now-of m 'actions '()))
  (define (bindings)
    (for/fold ([h (for/hash ([(k id) (in-hash keys)]) (values k (lambda () ((making-report m) id (chosen)))))])
              ([a (in-list (hash-ref args 'context-menu '()))])
      (for/fold ([h h]) ([k (in-list (action-keys-now a))]) (hash-set h k a))))
  (if (and (hash-empty? keys) (andmap (lambda (a) (null? (action-data-keys a))) actions))
      args
      (hash-set args 'keys (made-from m '(keys actions) 'keys bindings))))

;; ---- each kind --------------------------------------------------------------------------------------------

;; A button with text is as wide as the button constructor has it.
(define (button-arguments m)
  (define own (own-arguments m #:apart '(label icon)))
  (with-keys m (if (and (now-of m 'label) (not (hash-has-key? (making-now m) 'min-width))) (hash-set own 'min-width 64) own)))

(define (field-arguments m)
  (define kind (now-of m 'kind))
  (define number? (eq? kind 'number))
  (define value                 ; of a 'choice its selection, in render-control
    (case kind
      [(check) (hasheq 'checked? (shared m 'value 'checked? (lambda () (now-of m 'value))))]
      [(choice) (hasheq)]
      [else (hasheq 'value (shared m 'value 'value (lambda () (define x (now-of m 'value)) (cond [(not x) ""] [number? (number->string x)] [else x]))))]))
  (define own
    (own-arguments m (if (hash-has-key? (making-now m) 'value) value (hasheq)) #:apart '(value label kind choices)
                   #:read (and number? read-number)))         ; a number half typed is no news
  (with-keys m (if (and (now-of m 'label) (not (now-of m 'name))) (hash-set own 'name (now-of m 'label)) own)))

(define (list-arguments m)
  (define report (making-report m))
  (define own
    (own-arguments m #:apart '(items actions)
                   #:special
                   (lambda (name x)
                     (case name
                       [(columns) (for/list ([c (in-list x)]) (if (string? c) (list c #f) c))]
                       [(selected-keys) (shared m name name (lambda () (list->set x)))]
                       [(drag-row) (and x (made-from m '(drag-row items) name
                                                     (lambda () (row-drag-made x (now-of m 'items '()) (lambda () (element-of m)) report))))]
                       [(drop-row) (and x (made-from m '(drop-row) name (lambda () (row-drop-made x report))))]
                       [else not-special]))))
  ;; the selected row, or the rows chosen where several can be
  (define (chosen)
    (define el (element-of m))
    (if (eq? (property el 'selection) 'many) (set->list (property el 'selected-keys)) (property el 'selected)))
  (define source (made-from m '(items role) 'source (lambda () (items-source (now-of m 'items '()) (now-of m 'role)))))
  (define actions (now-of m 'actions '()))
  (define with-source (hash-set own 'source source))
  (with-keys m
             (if (null? actions)
                 with-source
                 (hash-set with-source 'context-menu
                           (made-from m '(actions) 'context-menu (lambda () (map (lambda (a) (action-of a (lambda () (report (action-data-id a) (chosen))))) actions)))))
             chosen))
(define (action-of a run)
  (action (action-data-id a) (action-data-title a) #:keys (action-data-keys a)
          #:enabled? (action-data-enabled? a)
          #:checked? (action-data-checked? a) #:icon (action-data-icon a)
          #:run run))

(define (editor-arguments m)
  (define was (making-was m))
  (with-keys m (own-arguments m (editing-arguments (part-of m) (element-of m) (making-now m) (making-before m) (and was (node-arguments was)) (making-report m))
                              #:apart editing-properties)))

(define (grid-arguments m)
  (define report (making-report m)) (define part (part-of m))
  (table-take! part (making-now m) (and (making-was m) (making-before m)) report)
  (define own
    (own-arguments m (table-arguments part (making-now m)) #:apart grid-properties
                   #:special
                   (lambda (name x)
                     (case name
                       [(selection) (shared m name name (lambda () (and x (apply grid-selection x))))]
                       [(drag-cells) (and x (made-from m '(drag-cells) name (lambda () (cells-drag-made x part report))))]
                       [(drop-cells) (and x (made-from m '(drop-cells) name (lambda () (cells-drop-made x part report))))]
                       [else not-special]))))
  (with-keys m own (lambda () (selection->list (property (element-of m) 'selection)))))

(define (selection->list s)
  (and s (list (grid-selection-row s) (grid-selection-column s) (grid-selection-end-row s) (grid-selection-end-column s))))

;; Digits with a sign and a point: what is still being typed ("-", "3e") is not reported.
(define (read-number s)
  (and (regexp-match? #px"^\\s*[-+]?([0-9]+[.]?[0-9]*|[.][0-9]+)\\s*$" s)
       (string->number (regexp-replace* #px"\\s" s "") 10)))

(define (items-source items role)
  (if (or (eq? role 'tree) (ormap (lambda (i) (pair? (item-children i))) items))
      (tree-source items item-children #:label item-label #:icon item-icon #:key item-key #:enabled? item-enabled?
                   #:detail item-detail #:cells item-cells #:presents item-presents #:text item-copy)
      (list-source items #:label item-label #:icon item-icon #:key item-key #:enabled? item-enabled?
                   #:detail item-detail #:cells item-cells #:presents item-presents #:text item-copy)))
