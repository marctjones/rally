#lang racket/base
;; The accessibility tree (layer 2; docs/DESIGN.md §7 and §11): every element's semantics read in one
;; place, as a tree of nodes. An accessibility bridge is handed it (accessibility-bridge.rkt, layer 3,
;; diffs it frame to frame and runs the actions a bridge asks for), Copy and Find read its text, and
;; tests compare it and find elements in it by role and name. Platform-free.
;;
;; Each visible element is a node: its id (the element's, stable for its life), role, name, value,
;; states, bounds in surface coordinates, actions, a few extra properties (level, position in set, set
;; size, shortcut) and children. Plain containers with no name are flattened into their parent. A
;; virtualised view (a list, a tree, a grid, a menu) has no element per row, so its type's #:rows hook
;; gives the rows in view as virtual nodes, each with an id that stays the same for the same row key.
;;
;;   (element-semantics el)   the one reading: the type's #:semantics with the element's own properties
;;       over it (#:role, #:name, #:labelled-by, #:described-by, #:live, #:presents), its style states
;;       added ('focused 'checked 'pressed 'disabled), and the names and actions of merged children
;;       folded in. A name comes from the first of: #:name, the semantics, the labelling elements, the
;;       merged children.
;;
;;   (vnode key role name #:value #:min #:max #:states #:bounds #:actions #:presents #:text #:level #:position
;;          #:set-size #:shortcut #:row-index #:column-index #:row-span #:column-span #:live #:children)
;;     a row: bounds in the element's coordinates; actions: name -> (arg -> any); presents and text as
;;     semantics have them; children: more vnodes (a grid's row holds its cells), each key unique
;;     within the element. text-range: for what is shown in a text and is not in it, (cons from to), the
;;     range of the text it stands for, both ends the same when it only stands at a place
;;     description: what assistive technology says after its name, as a mark in a cell's corner in words
;;     out-of-view?: a row that is not in view, beside those that are, so that a reader can go on to it. Its node's bounds are
;;     the edge of the view that it is beyond. What asks what a window shows passes it over (accessibility-node-out-of-view?)
;;     row-span and column-span: how many rows and columns a merged cell of a grid covers. They are sent
;;     to AccessKit, whose adapters (0.25) do not pass them on, so the node's description says them too (rally #419)
;;   (set-element-text-range! el r)   the same for an element shown in a text: the text's view, which lays
;;     it out, says where it is. It comes back as el's extra property text-range
;;   (element-text-range el)          where that is, for el or what it is in
;;   (door-read-only el)   el, of which a door's client may from then on only read what it is and has in it (windows/door-operations.rkt): el's
;;     extra property door-read-only, and theirs. Assistive technology is told nothing of it. (within-door-read-only? el)
;;     An overlay is in what it was opened for: the root keeps that in its element's data as 'opened-for (#526)
;;   (call-for-door thunk)     runs what a door's client asked for; -> whether something in it was held back, because
;;     (held-from-door? el) was asked then of an el that a client may only read
;;
;;   (accessibility-tree el)       -> (list role name value states children)   for snapshot tests
;;   (accessibility-tree* el)      -> (list role name value states actions extras children), extras an
;;                               association list of the extra properties that are set. Both have only the rows that are in view
;;   (accessibility-node-ids el)   ids of the nodes, in tree order
;;   (accessibility-nodes el)      the accessibility-node structs for el (a list: el flattened is its children)
;;   (accessibility-element el id)   the element of a node under el, for a row the one that shows it, or #f
;;   (accessibility-root el)       el's node, kept even when it is a plain container
;;   (accessibility-window el n)   the window's node, given that of its root element
;;   (node-of el #:semantics #:bounds #:below)   el's node from what is known already, for runtime/kept-tree.rkt: below gives
;;                               the nodes of an element in it. (node-or-children n)   n, or its children when it is a plain container
;;   (accessibility-focus-id el)   the node id that has the focus, given the focused element el
;;
;; A node's control names what an element is as a program makes it: the control's name ('tabs), or its type's; #f for a row.
;; A node's text and text-content are what the semantics gave, thunks when they gave thunks, so making
;; the tree reads no text:
;;   (accessibility-node-read-text n)     n's text now: its own, else its value, else its children's,
;;                                        a line each, else its name: what Copy of a region gives
;;   (accessibility-node-read-content n)  its text-content now, or #f
;;   (accessibility-node-out-of-view? n)  whether n is a row beside those in view, which only assistive technology is told of: Rally's own
;;                                        readers of a tree (the window's text, a test's find, a program's things) leave it out
;;   (accessibility-node-text-bounds n)   its semantics' text-bounds, in surface coordinates, or #f
(require "../base/contract.rkt" racket/list racket/string "../tree/element.rkt" "../base/geom.rkt" "../tree/semantics.rkt" "../tree/scrolling.rkt" "revealing.rkt" (only-in "../tree/action.rkt" perform off-because-why off-because-offer) (only-in "../base/words.rkt" word) "command-hints.rkt")
(define index/c (or/c #f exact-nonnegative-integer?))
(define span/c (or/c #f exact-positive-integer?))
(define text-range/c (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))
(provide
 vnode-in-writing
 (contract-out
  [struct accessibility-node
    ([id exact-positive-integer?] [role symbol?] [name (or/c #f string?)] [value any/c] [states (listof symbol?)]
     [bounds rect?] [actions any/c] [extras (listof pair?)] [children list?]
     [relations hash?] [live live/c] [presents any/c] [text semantic-text/c] [content any/c] [text-bounds any/c]
     [control (or/c #f symbol?)])]
  [vnode (->* (any/c role/c (or/c #f string?))
              (#:value (or/c #f string? real?) #:states (listof state/c) #:bounds rect?
               #:actions semantic-actions/c #:presents any/c #:text semantic-text/c
               #:level index/c #:position index/c #:set-size index/c #:shortcut (or/c #f string?)
               #:min (or/c #f real?) #:max (or/c #f real?)
               #:row-index index/c #:column-index index/c #:row-span span/c #:column-span span/c #:text-range text-range/c #:description (or/c #f string?) #:live live/c #:children (listof vnode?)
               #:element (or/c #f element?) #:out-of-view? boolean?)
              vnode?)]
  [vnode? (-> any/c boolean?)]
  [set-element-text-range! (-> element? text-range/c any)]
  [element-text-range (-> element? text-range/c)]
  [door-read-only (-> element? element?)]
  [within-door-read-only? (-> element? boolean?)]
  [call-for-door (-> (-> any) boolean?)]
  [held-from-door? (-> element? boolean?)]
  [element-semantics (-> element? semantics?)]
  [accessibility-tree (-> element? list?)]
  [accessibility-tree* (-> element? list?)]
  [accessibility-node-ids (-> element? (listof exact-positive-integer?))]
  [accessibility-nodes (-> element? (listof accessibility-node?))]
  [accessibility-root (-> element? accessibility-node?)]
  [accessibility-window (-> element? accessibility-node? accessibility-node?)]
  [node-of (->* (element?) (#:semantics semantics? #:bounds rect? #:below (-> element? list?)) accessibility-node?)]
  [all-objects? (parameter/c boolean?)]
  [node-or-children (-> accessibility-node? list?)]
  [shown-bounds (-> element? rect?)]
  [accessibility-element (-> element? exact-positive-integer? (or/c #f element?))]
  [accessibility-focus-id (-> (or/c #f element?) (or/c #f exact-positive-integer?))]
  [accessibility-node-action-names (-> accessibility-node? (listof symbol?))]
  [accessibility-node-out-of-view? (-> accessibility-node? boolean?)]
  [accessibility-node-read-text (-> accessibility-node? string?)]
  [accessibility-node-read-content (-> accessibility-node? (or/c #f text-content?))]))

(struct accessibility-node (id role name value states bounds actions extras children relations live presents text content text-bounds control)
  #:transparent)
(struct virtual-node (key semantics bounds children element))
(define vnode? virtual-node?)

(define (vnode key role name #:value [value #f] #:states [states '()] #:bounds [bounds (rect 0 0 0 0)]
               #:actions [actions (hasheq)] #:presents [presents #f] #:text [text #f]
               #:level [level #f] #:position [position #f]
               #:set-size [set-size #f] #:shortcut [shortcut #f]
               #:min [least #f] #:max [most #f]
               #:row-index [row-index #f] #:column-index [column-index #f]
               #:row-span [row-span #f] #:column-span [column-span #f]
               #:text-range [text-range #f] #:description [description #f] #:live [live #f] #:children [children '()] #:element [element #f]
               #:out-of-view? [out-of-view? #f])
  (define merged (let ([rows (or row-span 1)] [columns (or column-span 1)]) (and (or (> rows 1) (> columns 1)) (word 'merged-cell rows columns))))
  (virtual-node key
                (semantics #:role role #:name name #:value value #:states states #:actions actions
                           #:presents presents #:text text #:live live
                           #:extras (filter cdr `((level . ,(or level (and (eq? role 'heading) plain-heading))) (position . ,position) (set-size . ,set-size)
                                                  (shortcut . ,shortcut) (min . ,least) (max . ,most) (row-index . ,row-index)
                                                  (column-index . ,column-index)
                                                  (row-span . ,row-span) (column-span . ,column-span)
                                                  (text-range . ,text-range) (out-of-view . ,out-of-view?) (description . ,(if (and merged description) (string-append merged ". " description) (or merged description))))))
                bounds children element))
(define plain-heading 2)      ; the level of a heading that says none: the first is the page's title

;; A node for a name in a text that can be edited: runtime/root/objects.rkt leaves what the text itself hears to the text (rally #698)
(define (vnode-in-writing v) (struct-copy virtual-node v [semantics (let ([s (virtual-node-semantics v)]) (semantics-with-extras s (cons '(written . #t) (semantics-extras s))))]))

;; ---- the one reading ------------------------------------------------------------------------------

(define style-states '(focused checked disabled pressed invalid))
(define (sorted-states ss) (sort (remove-duplicates ss) symbol<?))

(define (own-semantics el)
  (define t (element-type el))
  (define (plain) (semantics #:role (element-type-role t)))
  (if (element-type-semantics t) (call-hook el semantics semantics element-type-semantics (plain) #:check semantics?) (plain)))
(define (element-semantics el)
  (define t (element-type el))
  (define own (own-semantics el))
  (define merge? (element-type-merge-children? t))
  (define relations
    (for/fold ([h (semantics-relations own)])
              ([(rel name) (in-hash (hasheq 'labelled-by 'labelled-by 'described-by 'described-by))])
      (define targets (property el name))
      (if (null? targets) h (hash-set h rel targets))))
  (define name
    (or (property el 'name) (semantics-name own)
        (joined (for*/list ([t (in-list (hash-ref relations 'labelled-by '()))]
                            [l (in-value (relation-target el t))]
                            #:when (and l (not (eq? l el))))
                  (own-name l)))
        (and merge? (joined (child-names el)))))
  (define role (or (property el 'role) (semantics-role own)))
  (define said
   (semantics #:role role
             #:name name
             #:value (semantics-value own)
             #:states (said-states el (append (property el 'states) (semantics-states own)))
             #:presents (or (property el 'presents) (semantics-presents own))
             #:text (or (semantics-text-source own) (and merge? name))
             #:relations relations
             #:live (or (semantics-live own) (property el 'live))
             #:text-runs (semantics-text-runs own)
             #:text-bounds (semantics-text-bounds own)
             #:extras (let ([r (element-datum el 'text-range #f)] [extras (levelled el role (semantics-extras own))])
                        (describe el relations
                                  (let* ([extras (off-extras el extras)] [extras (if (and any-door-read-only? (within-door-read-only? el)) (cons '(door-read-only . #t) extras) extras)])
                                    (if r (cons (cons 'text-range r) extras) extras))))))
  ;; nothing runs on a disabled element, whoever asks (#68)
  (semantics-with-actions said (cond [(not (element-enabled? el)) (offered el)]
                                     [merge? (merged-actions el (semantics-actions own))]
                                     [else (semantics-actions own)])))
(define (said-states el own)
  (define shown (filter (lambda (s) (memq s style-states)) (element-style-states el)))
  ;; what is mixed looks like what is on, and is not
  (define all (append (if (memq 'mixed own) (remq 'checked shown) shown) own))
  (sorted-states (if (property el 'required?) (cons 'required all) all)))
(define (hidden? el) (memq 'hidden (property el 'states)))
;; With the level that the program gave the element; a heading always has one.
(define (levelled el role extras)
  (define level (or (property el 'level) (and (eq? role 'heading) (not (assq 'level extras)) plain-heading)))
  (if level (cons (cons 'level level) (remf (lambda (x) (eq? (car x) 'level)) extras)) extras))
;; What is off says why before anything else that describes it (rally #697). What is only in something that is off says that one's reason where a
;; person could act on it, and not on each of its labels.
(define (off-extras el extras)
  (define why (and (not (element-enabled? el))
                   (or (not (element-on-itself? el)) (element-type-focusable? (element-type el)))
                   (element-off-because el)))
  (define was (assq 'description extras))
  (if why
      (cons (cons 'description (if was (string-append (off-because-why why) ". " (cdr was)) (off-because-why why))) (remq was extras))
      extras))
;; The step that it offers is all that can be done to it: by its own reason, not by that of what it is in
(define (offered el)
  (define why (and (not (element-on-itself? el)) (element-off-because el)))
  (define offer (and why (off-because-offer why)))
  (normalize-actions (if offer (list offer) '())))
;; A node's 'description is what assistive technology says after its name. Without one of its own it is
;; what the elements that describe it say, for the systems that do not follow the relation (AT-SPI, #167).
(define (describe el relations extras)
  (define said
    (and (not (assq 'description extras))
         (joined (for*/list ([rel (in-list '(described-by error-message))]
                             [t (in-list (hash-ref relations rel '()))]
                             [e (in-value (relation-target el t))]
                             #:when (and e (not (eq? e el))))
                   (own-name e)))))
  (if said (cons (cons 'description said) extras) extras))
(define (set-element-text-range! el r)
  (unless (equal? r (element-datum el 'text-range #f))
    (hash-set! (element-data el) 'text-range r)
    (invalidate! el '(accessibility))))
;; That of the nearest around el that has one, el itself first, or #f: what is in an inline view stands where the view does.
;; One that a view keeps while it is scrolled away has no parent, and says where it was.
(define (element-text-range el)
  (let up ([e el]) (define around (and e (element-parent e))) (and around (or (element-datum e 'text-range #f) (up around)))))
;; Whether el was marked so, or something it is in; no other program looks up from each element that it reads
(define any-door-read-only? #f)
(define (within-door-read-only? el) (let up ([e el]) (and e (or (element-datum e 'door-read-only #f) (up (or (element-parent e) (element-datum e 'opened-for #f)))))))
;; Of the interface thread, and no parameter: callbacks run in the parameterization of the code that gave them
(define for-door? #f)
(define held? #f)
(define (call-for-door thunk)
  (set! held? #f)
  (dynamic-wind (lambda () (set! for-door? #t)) thunk (lambda () (set! for-door? #f)))
  held?)
(define (held-from-door? el)
  (define hold? (and for-door? (within-door-read-only? el)))
  (when hold? (set! held? #t))
  hold?)
;; Public here and not from the door's module, so that what marks its elements brings no door into a program (#527)
(define (door-read-only el)
  (set! any-door-read-only? #t)
  (hash-set! (element-data el) 'door-read-only #t)
  (invalidate! el '(accessibility))
  el)

(define (joined names)
  (define ns (filter (lambda (n) (and n (not (string=? n "")))) names))
  (and (pair? ns) (string-join ns " ")))

;; A labelling element's name, without following its own labels: two that label each other end here.
(define (own-name el)
  (or (property el 'name) (semantics-name (own-semantics el)) (joined (child-names el))))

;; The names under el: a named child's, or those under it when it has none.
(define (child-names el)
  (append* (for/list ([k (in-list (element-children el))] #:when (and (element-in-flow? k) (not (hidden? k))))
             (define n (and (not (element-type-exclude-children? (element-type el))) (own-name k)))
             (if n (list n) '()))))

(define (merged-actions el own)
  (for*/fold ([h own]) ([k (in-list (element-children el))] #:when (element-in-flow? k)
                        [(name f) (in-hash (semantics-actions (element-semantics k)))])
    (if (hash-has-key? h name) h (hash-set h name f))))

;; What a relation's target names, from el: an element is itself; a key is the nearest element that
;; has it, looking under el's parent, then under each ancestor. An owner's view has keys of its own: from inside one nothing
;; beyond its edge is found, and nothing inside one from outside.
(define (relation-target el t)
  (define (below a)
    (for/or ([k (in-list (element-children a))])
      (cond [(equal? (element-key k) t) k] [(element-edge? k) #f] [else (below k)])))
  (if (element? t)
      t
      (let up ([a (element-parent el)])
        (and a (or (below a) (and (not (element-edge? a)) (up (element-parent a))))))))

;; ---- nodes ----------------------------------------------------------------------------------------

;; A virtual child's id: the same for the same key while el lives.
(define (virtual-id el key)
  (define ids (hash-ref! (element-data el) 'a11y-ids make-hash))
  (hash-ref! ids key fresh-element-id))

(define (accessibility-element top id)
  (for/first ([el (in-list (cons top (element-descendants top)))]
              #:when (or (eqv? (element-id el) id)
                         (for/or ([row (in-hash-values (element-datum el 'a11y-ids (hash)))]) (eqv? row id))))
    el))

;; Where el shows: its root knows of the filters that move it (element-services.rkt's element-shown-bounds).
(define (shown-bounds el)
  (define host (element-host (element-root el)))
  (if host ((tree-host-shown-bounds host) el) (element-absolute-bounds el)))
;; Whether a text gives nodes for the things it shows too. A reader hears their names in the text, so only a look for the things asks.
(define all-objects? (make-parameter #f))
(define (marks-of el give)
  (perform #:default '() #:kind 'semantics #:name 'objects #:element el
           (lambda ()
             (define marks (give el))
             (unless (and (list? marks) (andmap object-mark? marks))
               (raise-arguments-error 'objects "an element's #:objects has to give a list of object-marks" "gave" marks))
             marks)))
;; below: gives the nodes of a child, or of the element that shows a row; runtime/kept-tree.rkt has those of last time.
(define (node-of el #:semantics [s (element-semantics el)] #:bounds [bounds (shown-bounds el)] #:below [below nodes-of])
  (define t (element-type el))
  (define own-rows (if (element-type-rows t) (call-hook el semantics rows element-type-rows '() #:check list?) '()))
  (define marks (and (or (all-objects?) (not (or (semantics-text-source s) (semantics-text-runs s)))) (property el 'objects)))
  (define vnodes
    (if marks
        (append own-rows (for/list ([m (in-list (marks-of el marks))] [i (in-naturals)])
                           (vnode (list 'object i) 'label (object-mark-name m) #:bounds (object-mark-bounds m) #:presents (object-mark-value m))))
        own-rows))
  (define on? (element-enabled? el))
  (define focused? (memq 'focused (element-style-states el)))
  (define active (and focused? (element-type-active-row t) (call-hook el semantics active-row element-type-active-row #f)))
  (define own-scrolling (element-scrolling el))
  (define reveal (row-revealer el own-scrolling on?))
  (define rows (map (lambda (v) (virtual el bounds reveal (if (and active (equal? active (virtual-node-key v))) (hinted v el) v) on? below)) vnodes))
  ;; a child that shows a row (a vnode's #:element) is under its row's node, and not a node beside the rows
  (define in-rows (filter values (map virtual-node-element vnodes)))
  (define kids
    (if (or (element-type-merge-children? t) (element-type-exclude-children? t))
        '()
        (append-map below (filter (lambda (k) (not (memq k in-rows))) (element-children el)))))
  (accessibility-node
   (element-id el) (semantics-role s) (semantics-name s) (semantics-value s) (semantics-states s) bounds
   (let* ([actions (if (element-focusable? el) (hash-set (semantics-actions s) 'focus #f) (semantics-actions s))]
          [actions (if (scrolled-by? el) (hash-set actions 'scroll-into-view (lambda (_arg) (bring-into-view! el))) actions)])
     (if (and own-scrolling on?) (scroll-actions actions el own-scrolling) actions))
   (append (if own-scrolling (scroll-extras own-scrolling) '())
           (if focused? (hint-in (semantics-extras s) el (semantics-presents s)) (semantics-extras s)))
   ;; rows first: a tab strip's tabs come before the page it shows. A scroll bar comes after what it moves
   (let-values ([(bars others) (partition (lambda (n) (eq? (accessibility-node-role n) 'scroll-bar)) rows)]) (append others kids bars))
   (for*/hasheq ([(rel targets) (in-hash (semantics-relations s))]
                 [ids (in-value (for*/list ([t (in-list targets)] [e (in-value (relation-target el t))] #:when e)
                                  (element-id e)))]
                 #:unless (null? ids))
     (values rel ids))
   (semantics-live s) (semantics-presents s) (semantics-text-source s) (semantics-text-runs s)
   (let ([f (semantics-text-bounds s)])
     (and f (lambda (from to) (for/list ([b (in-list (f from to))]) (rect-translate b (rect-x bounds) (rect-y bounds))))))
   (or (element-control el) (element-type-name t))))

;; the row or cell that the keyboard is on says what can be done there
(define (hinted v el)
  (define s (virtual-node-semantics v))
  (struct-copy virtual-node v [semantics (semantics-with-extras s (hint-in (semantics-extras s) el (semantics-presents s)))]))
;; extras with what the declared commands do on the thing (command-hints.rkt), after what the node says of itself
(define (hint-in extras el thing)
  (define hint (and thing (command-hints el thing)))
  (cond [hint (define was (assq 'description extras))
              (cons (cons 'description (if was (string-append (cdr was) ". " hint) hint)) (remq was extras))]
        [else extras]))


;; ---- scrolling ----

;; What scrolls an element: a page each way that it scrolls, and to a place. They read how it stands when they are run.
(define (scroll-actions actions el s)
  (define-values (across? down?) (values (positive? (scrolling-x-max s)) (positive? (scrolling-y-max s))))
  (define (now do!) (define s (element-scrolling el)) (when s (do! s)))
  (define pages (append (if down? '((scroll-up . up) (scroll-down . down)) '()) (if across? '((scroll-left . left) (scroll-right . right)) '())))
  (define paged (for/fold ([h actions]) ([p (in-list pages)]) (hash-set h (car p) (lambda (_arg) (now (lambda (s) ((scrolling-page! s) (cdr p))))))))
  (if (or across? down?)
      (hash-set paged 'set-scroll-offset
                (lambda (to) (when (and (pair? to) (real? (car to)) (real? (cdr to))) (now (lambda (s) ((scrolling-to! s) (car to) (cdr to)))))))
      paged))
(define (scroll-extras s)
  (append (if (positive? (scrolling-x-max s)) `((scroll-x . ,(scrolling-x s)) (scroll-x-max . ,(scrolling-x-max s))) '())
          (if (positive? (scrolling-y-max s)) `((scroll-y . ,(scrolling-y s)) (scroll-y-max . ,(scrolling-y-max s))) '())))
;; vnode -> what brings it into view, or #f: first in the element that has it, by the vnode's own action where it has one, then around that.
;; What is off doesn't scroll. A column's heading stays where it is, unless the element knows better.
(define (row-revealer el scrolls on?)
  (define own (and on? scrolls))
  (define around? (scrolled-by? el))
  (lambda (v)
    (define b (virtual-node-bounds v))
    (define its-own (and on? (hash-ref (semantics-actions (virtual-node-semantics v)) 'scroll-into-view #f)))
    (define role (semantics-role (virtual-node-semantics v)))
    (define by-bounds? (and own (not (eq? role 'column-header))))
    (cond
      [(or (not (or by-bounds? around?)) (eq? role 'scroll-bar) (rect-empty? b)) its-own]
      [else
       (lambda (arg)
         (cond [its-own (its-own arg)]
               [by-bounds? (define s (element-scrolling el)) (when s ((scrolling-reveal! s) b))])
         (when around?
           ;; it is in el's view now, at the edge that it was beyond
           (define whole (element-bounds el))
           (define (within at length room) (max 0 (min at (- room length))))
           (bring-into-view! el (rect (within (rect-x b) (rect-w b) (rect-w whole)) (within (rect-y b) (rect-h b) (rect-h whole))
                                      (min (rect-w b) (rect-w whole)) (min (rect-h b) (rect-h whole))))))])))

;; Where a row that is out of view is told to be: at the edge of the view that it is beyond, with no size that way. So nothing at a point of the
;; window is taken for it, and it stays as it was told while the view scrolls.
(define (at-edge b view)
  (define (within v lo hi) (max lo (min hi v)))
  (define-values (x y) (values (within (rect-x b) (rect-x view) (rect-right view)) (within (rect-y b) (rect-y view) (rect-bottom view))))
  (rect x y (- (within (rect-right b) x (rect-right view)) x) (- (within (rect-bottom b) y (rect-bottom view)) y)))
(define (virtual el origin reveal v on? below)
  (define b (virtual-node-bounds v))
  (define s (virtual-node-semantics v))
  (accessibility-node
   (virtual-id el (virtual-node-key v)) (semantics-role s) (semantics-name s) (semantics-value s)
   (sorted-states (semantics-states s))
   (let ([at (rect-translate b (rect-x origin) (rect-y origin))]) (if (assq 'out-of-view (semantics-extras s)) (at-edge at origin) at))
   ;; what is off can still be looked at
   (let ([actions (if on? (semantics-actions s) (hasheq))] [show! (reveal v)]) (if show! (hash-set actions 'scroll-into-view show!) actions))
   (semantics-extras s)
   (append (for/list ([c (in-list (virtual-node-children v))]) (virtual el origin reveal c on? below))
           (let ([shown (virtual-node-element v)]) (if shown (beyond-text (below shown)) '())))
   (hasheq) (semantics-live s) (semantics-presents s) (semantics-text-source s) #f #f #f))

;; The nodes under a row that its name does not already say: plain text is the row's name (the view gives it),
;; so only what can be acted on or has a meaning of its own is a node under the row.
(define (beyond-text nodes)
  (for/list ([n (in-list nodes)]
             #:unless (and (eq? (accessibility-node-role n) 'label) (null? (accessibility-node-children n))))
    (struct-copy accessibility-node n [children (beyond-text (accessibility-node-children n))])))

;; A node for el, or its children's nodes when el is a plain container with no name.
(define (nodes-of el)
  (cond
    [(not (element-visible? el)) '()]
    [else (node-or-children (node-of el))]))
(define (node-or-children n)
  (if (and (memq (accessibility-node-role n) '(group generic-container)) (not (accessibility-node-name n)))
      (accessibility-node-children n)
      (list n)))

;; The window's node, given that of its root element el: n itself where that only holds things, else a node round it, so that a window
;; whose content is a document, an application or a control is still a window to assistive technology.
(define (accessibility-window el n)
  (if (memq (accessibility-node-role n) '(window group generic-container))
      n
      (accessibility-node (virtual-id el 'window) 'window #f #f '() (accessibility-node-bounds n) (hasheq) '() (list n) (hasheq) #f #f #f #f #f #f)))

(define (accessibility-node-out-of-view? n) (and (assq 'out-of-view (accessibility-node-extras n)) #t))
(define (accessibility-nodes el) (nodes-of el))
(define (accessibility-root el) (node-of el))
(define (accessibility-node-action-names n) (sort (hash-keys (accessibility-node-actions n)) symbol<?))

(define (accessibility-node-read-text n)
  (or (read-text (accessibility-node-text n))
      (let ([v (accessibility-node-value n)]) (and (string? v) v))
      (let ([lines (filter (lambda (s) (not (string=? s "")))
                           (map accessibility-node-read-text (filter-not accessibility-node-out-of-view? (accessibility-node-children n))))])
        (and (pair? lines) (string-join lines "\n")))
      (accessibility-node-name n)
      ""))
(define (accessibility-node-read-content n)
  (define f (accessibility-node-content n))
  (and f (f)))

(define (in-view ns) (filter-not accessibility-node-out-of-view? ns))
(define (strip n)
  (list (accessibility-node-role n) (accessibility-node-name n) (accessibility-node-value n) (accessibility-node-states n)
        (map strip (in-view (accessibility-node-children n)))))
(define (strip* n)
  (list (accessibility-node-role n) (accessibility-node-name n) (accessibility-node-value n) (accessibility-node-states n)
        (accessibility-node-action-names n) (accessibility-node-extras n) (map strip* (in-view (accessibility-node-children n)))))
;; The root's node: the root itself is kept even when it is a plain container.
(define (accessibility-tree el) (strip (node-of el)))
(define (accessibility-tree* el) (strip* (node-of el)))
(define (accessibility-node-ids el)
  (let loop ([ns (list (node-of el))])
    (append* (for/list ([n (in-list ns)]) (cons (accessibility-node-id n) (loop (accessibility-node-children n)))))))

(define (accessibility-focus-id el)
  (and el
       (let* ([f (element-type-active-row (element-type el))] [k (and f (call-hook el semantics active-row element-type-active-row #f))])
         (cond [(focus-in? k) (accessibility-focus-id (focus-in-element k))]
               [k (virtual-id el k)]
               [else (element-id el)]))))
