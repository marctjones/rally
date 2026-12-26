#lang racket/base
;; What a door does for its clients (layer 8; docs/DESIGN.md §13.6, rally #366, #463): a table of operations, which knows nothing
;; of how a request came or how its answer goes. windows/door.rkt has the connections and the format's lines.
;;
;;   door-operations                    the table: a name, as a request's "op" says it, -> an operation
;;   (operation capability thread run)
;;       capability  'read or 'act: what the door must allow
;;       thread      'interface: run is called at one of the interface thread's turns, so it sees a tree that is whole.
;;                   'session: it is called on the client's own thread, for what takes long and needs no window
;;       run         (visitor request) -> the reply's fields, a hash for JSON; or a thunk that gives them, which runs on the
;;                   client's thread: to turn a large tree into JSON holds up no window
;;   (make-served windows act?)         what a door serves, for all its clients: windows, a thunk; act?, whether they may act
;;   (visit s tell! [act?]) -> a visitor   one client; act?: whether this one may act, as the door says unless given. (tell! key event): how it is told of what it asked to watch, called on the
;;                                      interface thread or another, and must not hold it up. A second event under the key of one that
;;                                      has not gone out yet says nothing new
;;   (allowed-operations v [table])     the names of the operations that a visitor, or any client of a served, may use, sorted
;;   (answer v request [table])         the whole reply to a request, a failure's too. On the client's thread
;;   (request-window v request) (request-node v request) (request-element v request)   what a request's "window" and "node" name, for
;;                                      an operation of another module (door-development.rkt); a refusal when there is no such thing
;;   (read-only-to-doors! el)           a client may read el and what is in it, and is offered no action there
;;   (visitor-leave! v)                 the client went: it watches nothing, and no tree is kept for it
;;
;; What is said of a protected node (a password's field) is decided here, in node->json, node-text and shows-as: nothing of its value,
;; its text, its selection or its length, and not that they changed.
(require racket/contract/base racket/string json
         "../base/door-wire.rkt"
         (only-in "../base/geom.rkt" rect-x rect-y rect-w rect-h)
         (only-in "../tree/semantics.rkt" read-text text-content-anchor text-content-caret text-content-length)
         "../mechanisms/accessibility.rkt" "../runtime/kept-tree.rkt" (only-in "../tree/element.rkt" element?)
         (only-in "../runtime/root.rkt" root? root-element root-overlays root-focus! root-focused root-needs-frame?)
         (only-in "../runtime/root/state.rkt" root-element-overlay overlay-return-focus overlay-from)
         (only-in "../runtime/element-services.rkt" root-add-frame-hook! root-remove-frame-hook!)
         (only-in "../tree/action.rkt" action? action-edit)
         (only-in "../controls/menu.rkt" menu? menu-entries menu-separator menu-item? menu-item-action)
         (only-in "window.rkt" window? window-closed? window-root window-run-frame! window-active? window-width
                  window-height root-window-title call-now call-soon))
(define table/c (hash/c string? (lambda (v) (operation? v)) #:immutable #t #:flat? #t))
(provide
 (contract-out
  [struct operation ([capability (or/c 'read 'act)] [thread (or/c 'interface 'session)] [run (-> any/c hash? (or/c hash? (-> hash?)))])]
  [door-operations table/c]
  [make-served (-> (-> any) boolean? served?)]
  [served? (-> any/c boolean?)]
  [visit (->* (served? (-> any/c hash? any)) (boolean?) visitor?)]
  [visitor? (-> any/c boolean?)]
  [visitor-leave! (-> visitor? void?)]
  [allowed-operations (->* ((or/c served? visitor?)) (table/c) (listof string?))]
  [request-window (-> visitor? hash? window?)]
  [request-node (-> visitor? hash? accessibility-node?)]
  [request-element (-> visitor? hash? element?)]
  [read-only-to-doors! (-> element? void?)]
  [answer (->* (visitor? hash?) (table/c) hash?)]
  [failure (-> any/c string? string? hash?)]))

(struct operation (capability thread run))
;; ids: window -> its number, held weakly
(struct served (windows act? ids [next-id #:mutable]))
(define (make-served windows act?) (served windows act? (make-weak-hasheq) 1))
;; watching: window -> a thunk that ends it. read: the roots whose trees it had read
(struct visitor (served tell! act? watching read))
(define (visit s tell! [act? (served-act? s)]) (visitor s tell! (and act? (served-act? s)) (make-hasheq) (make-weak-hasheq)))

(struct exn:door exn:fail (code))
(define (refuse code message . vs)
  (raise (exn:door (apply format message vs) (current-continuation-marks) code)))
(define (failure id code message)
  (hasheq 'id id 'ok #f 'error (hasheq 'code code 'message message)))

(define (allowed? act? o) (or act? (not (eq? (operation-capability o) 'act))))
(define (allowed-operations s [table door-operations])
  (define act? (if (visitor? s) (visitor-act? s) (served-act? s)))
  (sort (for/list ([(name o) (in-hash table)] #:when (allowed? act? o)) name) string<?))

(define (answer v m [table door-operations])
  (define id (hash-ref m 'id (json-null)))
  (with-handlers ([exn:door? (lambda (e) (failure id (exn:door-code e) (exn-message e)))]
                  [exn:fail? (lambda (e) (failure id "failed" (exn-message e)))])
    (define o (or (hash-ref table (hash-ref m 'op #f) #f)
                  (refuse "unknown-op" "there is no such request; there are: ~a" (string-join (sort (hash-keys table) string<?) ", "))))
    (unless (allowed? (visitor-act? v) o) (refuse "not-allowed" "this door lets a client read, and do nothing"))
    (define (run) ((operation-run o) v m))
    (define said (case (operation-thread o) [(interface) (call-now run)] [else (run)]))
    (hash-set* (if (procedure? said) (said) said) 'id id 'ok #t)))

(define (visitor-leave! v)
  (call-soon
   (lambda ()
     (for ([stop! (in-list (hash-values (visitor-watching v)))]) (stop!))
     (hash-clear! (visitor-watching v))
     ;; another client that reads one again has it made anew; one that is watched stays
     (for ([r (in-list (hash-keys (visitor-read v)))]) (forget-window-tree! r))))
  (void))

;; ---- the operations -------------------------------------------------------------------------------

(define (windows-op v m)
  (define s (visitor-served v))
  (hasheq 'windows (for/list ([w (in-list (open-windows s))]) (window->json s w))))

(define (tree-op v m)
  (define s (visitor-served v))
  (define w (window-of s m))
  (define k (tree-of v w))
  (define top (if (hash-has-key? m 'node) (node-of k m) (kept-top k)))
  (define said (hasheq 'version door-version 'window (window-id s w) 'focus (or (kept-focus k) (json-null))))
  (define act? (visitor-act? v))
  ;; nodes do not change, so the rest needs no turn
  (lambda () (hash-set said 'root (node->json top act?))))

(define (text-op v m)
  (define n (node-of (tree-of v (window-of (visitor-served v) m)) m))
  (define content (and (not (protected? n)) (accessibility-node-read-content n)))
  (define said (hasheq 'text (or (node-text n) (json-null)) 'protected (protected? n)))
  (if content
      (hash-set* said
                 'selection (list (text-content-anchor content) (text-content-caret content))
                 'length (text-content-length content))
      said))

(define (act-op v m)
  (define w (window-of (visitor-served v) m))
  (define n (node-of (tree-of v w) m))
  (define wanted (field m 'action string? "the name of an action"))
  (define el (or (element-of w (accessibility-node-id n)) (refuse "no-such-node" "the node is no longer there")))
  (when (or (within-door-read-only? el) (edit-on-read-only? w n el))
    (refuse "not-allowed" "the program lets a client read this, and do nothing in it"))
  (define actions (accessibility-node-actions n))
  ;; found among the node's own, so a client's words never become symbols
  (define action (for/first ([name (in-hash-keys actions)] #:when (string=? (symbol->string name) wanted)) name))
  (unless action
    (refuse "no-such-action" "the node has no action ~a; it has: ~a" wanted
            (string-join (map symbol->string (accessibility-node-action-names n)) ", ")))
  (define run (hash-ref actions action))
  (define arg (argument (hash-ref m 'arg (json-null))))
  (if run (run arg) (focus-node! w n))
  (hasheq))

;; {"on":false} ends it. An event says that the window changed and not how: a client that wants to know reads the tree.
(define (watch-op v m)
  (define s (visitor-served v))
  (define w (window-of s m))
  (define on? (field m 'on boolean? "true or false" #t))
  (define watching (visitor-watching v))
  (define stop! (hash-ref watching w #f))
  (cond
    [(and on? (not stop!)) (hash-set! watching w (watch! v w))]
    [(and stop! (not on?)) (stop!) (hash-remove! watching w)])
  (hasheq))

(define door-operations
  (hash "windows" (operation 'read 'interface windows-op)
        "tree" (operation 'read 'interface tree-op)
        "text" (operation 'read 'interface text-op)
        "watch" (operation 'read 'interface watch-op)
        "act" (operation 'act 'interface act-op)))

(define (field m name ok? what [default #f])
  (define v (hash-ref m name default))
  (unless (ok? v) (refuse "bad-request" "~a: expected ~a" name what))
  v)
;; What an action is given: nothing, a string, a number, a boolean, or two positions (a selection's ends).
(define (argument v)
  (cond [(eq? v (json-null)) #f]
        [(or (string? v) (boolean? v) (real? v)) v]
        [(and (list? v) (= (length v) 2) (andmap exact-integer? v)) (cons (car v) (cadr v))]
        [else (refuse "bad-request" "arg: expected a string, a number, true, false, null or two whole numbers")]))

;; ---- windows and nodes ----------------------------------------------------------------------------

(define (open-windows s)
  (define ws ((served-windows s)))
  (unless (and (list? ws) (andmap window? ws))
    (refuse "failed" "the program's list of windows is not one"))
  (filter (lambda (w) (not (window-closed? w))) ws))
(define (window-id s w)
  (or (hash-ref (served-ids s) w #f)
      (let ([n (served-next-id s)])
        (set-served-next-id! s (add1 n))
        (hash-set! (served-ids s) w n)
        n)))
(define (window-of s m)
  (define id (field m 'window exact-positive-integer? "a window's number"))
  (or (for/first ([w (in-list (open-windows s))] #:when (eqv? (window-id s w) id)) w)
      (refuse "no-such-window" "there is no window ~a" id)))
(define (window->json s w)
  (hasheq 'window (window-id s w)
          'title (or (root-window-title (window-root w)) "")
          'active (and (window-active? w) #t)
          'width (window-width w)
          'height (window-height w)))

;; The window's tree as a person would see it now: what changed since the last frame is laid out first.
(define (tree-of v w)
  (define r (window-root w))
  (when (root-needs-frame? r) (window-run-frame! w))
  (hash-set! (visitor-read v) r #t)
  (window-tree r))
(define (node-of k m)
  (define id (field m 'node exact-positive-integer? "a node's id"))
  (or (kept-node k id) (refuse "no-such-node" "there is no node ~a in the window now" id)))

;; The focus is the one action with no procedure of its own (accessibility.rkt): the root gives it.
(define (focus-node! w n)
  (define r (window-root w))
  (define el (element-of w (accessibility-node-id n)))
  (unless el (refuse "no-such-node" "the node is no longer there"))
  (root-focus! r el)
  (void))

;; The element that a node's id is of: for a row's, the list.
(define (element-of w id)
  (define r (window-root w))
  (for/or ([top (in-list (cons (root-element r) (root-overlays r)))]) (accessibility-element top id)))

(define (request-window v m) (window-of (visitor-served v) m))
(define (request-node v m) (node-of (tree-of v (request-window v m)) m))
(define (request-element v m)
  (or (element-of (request-window v m) (accessibility-node-id (request-node v m))) (refuse "no-such-node" "the node is no longer there")))

;; ---- what a client may only read ------------------------------------------------------------------

;; The mark is in the element's semantics (accessibility.rkt's extras), so that the tree says it without a look at the element; an action
;; looks at the elements themselves, as they are when it is asked for.
(define (read-only-to-doors! el) (set-element-door-read-only! el) (void))
;; A menu's row is a virtual node: its element is the menu. An editing command of the window's Edit menu acts on the
;; focus, or on the element a menu returns the focus to, so a part marked door-read-only stays unread for writing
;; when that menu is open over it (rally #526).
(define (edit-on-read-only? w n el)
  (and (menu? el)
       (memq (accessibility-node-role n) '(menu-item menu-item-checkbox))
       (let ([e (menu-entry-at el n)])
         (and (menu-item? e)
              (let ([a (menu-item-action e)])
                (and (action? a) (action-edit a)
                     (let ([to (menu-edit-target w el)])
                       (and to (within-door-read-only? to)))))))))
(define (menu-entry-at el n)
  (define pos (cond [(assq 'position (accessibility-node-extras n)) => cdr] [else #f]))
  (and pos
       (let loop ([es (menu-entries el)] [k 1])
         (cond [(null? es) #f]
               [(eq? (car es) menu-separator) (loop (cdr es) k)]
               [(= k pos) (car es)]
               [else (loop (cdr es) (add1 k))]))))
(define (menu-edit-target w el)
  (define r (window-root w))
  (let up ([el el])
    (define o (root-element-overlay r el))
    (cond
      [(not o) (root-focused r)]
      [(overlay-return-focus o)
       => (lambda (f) (if (root-element-overlay r f) (up f) f))]
      [else (overlay-from o)])))

;; ---- watching -------------------------------------------------------------------------------------

;; Tells v of each frame of w that changed what a door says of it, and of w's end. -> a thunk that ends it
(define (watch! v w)
  (define r (window-root w))
  (define id (window-id (visitor-served v) w))
  (define tell! (visitor-tell! v))
  (define k (tree-of v w))
  (define focus (kept-focus k))
  (define unwatch!
    (kept-watch! k
      (lambda (changed removed now-focus old)
        (when (or (pair? removed) (not (equal? focus now-focus))
                  (for/or ([n (in-list changed)])
                    (define was (old (accessibility-node-id n)))
                    (not (and was (equal? (shows-as was) (shows-as n))))))
          (tell! (cons 'changed id) (hasheq 'event "changed" 'window id)))
        (set! focus now-focus))))
  (define (read r) (read-changes! r))      ; a hook of its own: a root knows them by eq?
  (root-add-frame-hook! r read)
  (define (stop!)
    (unwatch!)
    (root-remove-frame-hook! r read))
  (define end-of-window
    (thread (lambda ()
              (sync w)
              (tell! (cons 'closed id) (hasheq 'event "closed" 'window id))
              (call-soon (lambda () (stop!) (hash-remove! (visitor-watching v) w))))))
  (lambda ()
    (kill-thread end-of-window)
    (stop!)))

;; What a door may say of a flat node, for telling whether it changed. That a password's field changed while it says the same
;; would count the keys that were pressed.
(define (shows-as n)
  (if (protected? n)
      (struct-copy accessibility-node n [value #f] [content #f] [extras (told-extras n)])
      n))

;; ---- what is said of a node -----------------------------------------------------------------------

;; A password's field. Nothing that follows from its characters leaves: not the dots it shows, which say how many.
(define (protected? n) (and (memq 'protected (accessibility-node-states n)) #t))
(define (told-extras n)
  (define all (accessibility-node-extras n))
  (if (protected? n) (filter (lambda (p) (eq? (car p) 'description)) all) all))

(define (node->json n act?)
  (define b (accessibility-node-bounds n))
  (hasheq 'id (accessibility-node-id n)
          'role (symbol->string (accessibility-node-role n))
          'control (let ([c (accessibility-node-control n)]) (if c (symbol->string c) (json-null)))
          'name (or (accessibility-node-name n) (json-null))
          'value (let ([v (accessibility-node-value n)])
                   (cond [(protected? n) (json-null)] [(string? v) v] [(real? v) (number v)] [else (json-null)]))
          'states (map symbol->string (accessibility-node-states n))
          'actions (if (and act? (not (assq 'door-read-only (accessibility-node-extras n)))) (map symbol->string (accessibility-node-action-names n)) '())
          'bounds (list (number (rect-x b)) (number (rect-y b)) (number (rect-w b)) (number (rect-h b)))
          'extras (for*/hasheq ([p (in-list (told-extras n))]
                                [v (in-value (plain (cdr p)))]
                                #:unless (void? v))
                    (values (car p) v))
          'children (for/list ([k (in-list (accessibility-node-children n))]) (node->json k act?))))

;; A number JSON can say: a fraction as a decimal, and what is no number (an infinity) as null.
(define (number v)
  (cond [(exact-integer? v) v] [(rational? v) (exact->inexact v)] [else (json-null)]))
;; An extra's value as plain JSON, or void for one that has no such form.
(define (plain v)
  (cond [(or (string? v) (boolean? v)) v]
        [(real? v) (number v)]
        [(symbol? v) (symbol->string v)]
        [(and (pair? v) (exact-integer? (car v)) (exact-integer? (cdr v))) (list (car v) (cdr v))]
        [else (void)]))

;; A node's text now: its own, else its value, else its children's, a line each, else its name; as
;; accessibility-node-read-text, but nothing of a protected node, also under another.
(define (node-text n)
  (and (not (protected? n))
       (or (read-text (accessibility-node-text n))
           (let ([v (accessibility-node-value n)]) (and (string? v) v))
           (let ([lines (filter (lambda (s) (and s (not (string=? s ""))))
                                (map node-text (accessibility-node-children n)))])
             (and (pair? lines) (string-join lines "\n")))
           (accessibility-node-name n)
           "")))
