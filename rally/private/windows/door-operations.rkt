#lang racket/base
;; What a door does for its clients (layer 8; docs/DESIGN.md §13.6, rally #366, #463): a table of operations, which knows nothing
;; of how a request came or how its answer goes. windows/door.rkt has the connections and the format's lines.
;;
;;   door-operations                    the table: a name, as a request's "op" says it, -> an operation
;;   (operation capability thread run)
;;       capability  what the client must be let in for: 'read, 'ask (it puts something to the person and waits, on the client's thread) or
;;                   'act. One that may act may ask and read, one that may ask may read
;;       thread      'interface: run is called at one of the interface thread's turns, so it sees a tree that is whole.
;;                   'session: it is called on the client's own thread, for what takes long and needs no window
;;       run         (visitor request) -> the reply's fields, a hash for JSON; or a thunk that gives them, which runs on the
;;                   client's thread: to turn a large tree into JSON holds up no window
;;   (make-served windows presses?)   what a door serves, for all its clients: windows, a thunk; presses?, whether there is the request that
;;                                      runs what is in them: without it a tree names no actions
;;   (visit s tell! #:may #:gone #:name #:question) -> a visitor   one client. #:may: 'read, 'ask or 'act. #:gone: an event that is ready once it has gone. #:name: what it calls itself, cleaned.
;;                                      #:question: a semaphore of 1 that all connections of one client share, held while it has a question
;;                                      open. (tell! key event): how it is told of what it asked to watch, called on the
;;                                      interface thread or another, and must not hold it up. A second event under the key of one that
;;                                      has not gone out yet says nothing new
;;                                      #:kind: 'extension for one of the application's extensions. What it has done is known as done by it (tree/request.rkt)
;;   (visitor-gone v)                 an event that is ready once the client has gone, also while a request of its runs: for an operation of
;;                                      the 'session thread that waits for the person, (sync answer (visitor-gone v)), so that it can take its question away (rally #650)
;;   (door-operation tool run #:thread)   a request of the program's own (base/door-own.rkt says what it is), rally #649.
;;       run: (input caller) -> a string, or what JSON can say. input: a hash that has the form the tool says, or its record. An exn:fail is told
;;            to the client with its message. #:thread: as an operation's; 'interface unless given, and 'session for one that asks
;;       (door-caller name gone)   who asked. The name is what the client calls itself, and proves nothing. gone: ready once it has gone, or the
;;            door was closed: then a question to the person is to be taken away
;;       Or run is a command: the tool asks for the keys and values that it takes (tree/command-data.rkt), and #:place is asked where it is run from.
;;            One that is off is refused with the reason, under the code "off". A thing that it #:gives is told by its key and label
;;       It is {"op":NAME,"input":{...}} -> {"ok":true,"result":V}
;;   (command-door-tool c #:kind #:name #:description #:needs)   the tool that a command makes of itself
;;   (operations-with own access)       the table: a program's own operations, and those of Rally's that access lets clients have (rally #736):
;;                                      none for #f, those that read the windows for 'read, and "act" too for 'act
;;   (allowed-operations v [table])     the names of the operations that a visitor may use, sorted
;;   (answer v request [table])         the whole reply to a request, a failure's too. On the client's thread
;;   (request-window v request) (request-node v request) (request-element v request)   what a request's "window" and "node" name, for
;;                                      an operation of another module (door-development.rkt); a refusal when there is no such thing
;;   (visitor-leave! v)                 the client went: it watches nothing, and no tree is kept for it
;;
;; What is said of a protected node (a password's field) is decided here, in node->json, node-text and shows-as: nothing of its value,
;; its text, its selection or its length, and not that they changed.
(require racket/contract/base racket/list racket/string json
         (only-in "../tree/command.rkt" command? command-id command-title command-help) "../tree/command-data.rkt" (only-in "../tree/action.rkt" off-because? off-because-why)
         (only-in "../tree/request.rkt" author call-as-author) (only-in "../mechanisms/menu-bar.rkt" menu-label-text) "../base/door-wire.rkt" "../base/door-own.rkt"
         (only-in "../base/geom.rkt" rect-x rect-y rect-w rect-h)
         (only-in "../tree/semantics.rkt" read-text text-content-anchor text-content-caret text-content-length)
         "../mechanisms/accessibility.rkt" "../runtime/kept-tree.rkt" (only-in "../tree/element.rkt" element?)
         (only-in "../runtime/root.rkt" root? root-element root-overlays root-focus! root-needs-frame?)
         (only-in "../runtime/element-services.rkt" root-add-frame-hook! root-remove-frame-hook!)
         (only-in "window.rkt" window? window-closed? window-root window-run-frame! window-active? window-width
                  window-height root-window-title call-now call-soon))
(define may/c (or/c 'read 'ask 'act))
(define table/c (hash/c string? (lambda (v) (operation? v)) #:immutable #t #:flat? #t))
(provide
 (contract-out
  [struct operation ([capability may/c] [thread (or/c 'interface 'session)] [run (-> any/c hash? (or/c hash? (-> hash?)))])]
  [door-operations table/c]
  [make-served (-> (-> any) boolean? served?)]
  [served? (-> any/c boolean?)]
  [visit (->* (served? (-> any/c hash? any)) (#:may may/c #:gone evt? #:name string? #:kind (or/c 'client 'extension) #:question semaphore?) visitor?)]
  [visitor-gone (-> visitor? evt?)]
  [visitor? (-> any/c boolean?)]
  [visitor-leave! (-> visitor? void?)]
  [door-operation (->i ([tool door-tool?] [run (or/c command? (-> any/c door-caller? any))])
                      (#:thread [thread (or/c 'interface 'session)] #:place [place (-> any/c)])
                      #:pre/name (tool run) "a command runs with all it takes, and asks the person nothing, so its tool is not of the kind 'ask" (not (and (command? run) (eq? (door-tool-kind tool) 'ask)))
                      #:pre/name (run thread) "a command runs on the interface thread" (not (and (command? run) (eq? thread 'session)))
                      #:pre/name (tool thread) "one that asks the person runs on the client's thread" (not (and (eq? thread 'interface) (eq? (door-tool-kind tool) 'ask)))
                      [_ door-operation?])]
  [command-door-tool (->* (command? #:kind (or/c 'read 'act)) (#:name string? #:description string? #:needs (or/c 'read 'ask 'act)) door-tool?)]
  [door-operation? (-> any/c boolean?)]
  [door-operation-tool (-> door-operation? door-tool?)]
  [operations-with (-> (listof door-operation?) window-access/c table/c)]
  [door-caller? (-> any/c boolean?)]
  [door-caller-name (-> door-caller? string?)]
  [door-caller-gone (-> door-caller? evt?)]
  [allowed-operations (->* (visitor?) (table/c) (listof string?))]
  [request-window (-> visitor? hash? window?)]
  [request-node (-> visitor? hash? accessibility-node?)]
  [request-element (-> visitor? hash? element?)]
  [answer (->* (visitor? hash?) (table/c) hash?)]
  [failure (-> any/c string? string? hash?)]))

(struct operation (capability thread run))
;; ids: window -> its number, held weakly
; outside: the custodian of whoever opened the door, which the door's end leaves alone
(struct served (windows presses? outside ids [next-id #:mutable]))
(define (make-served windows presses?) (served windows presses? (current-custodian) (make-weak-hasheq) 1))
;; watching: window -> a thunk that ends it. read: the roots whose trees it had read
(struct visitor (served tell! may gone name author question watching read))
(define (visit s tell! #:may [may 'act] #:gone [gone never-evt] #:name [name ""] #:kind [kind 'client] #:question [question (make-semaphore 1)])
  (visitor s tell! may gone name (author kind name) question (make-hasheq) (make-weak-hasheq)))
;; Whether it may use the windows as a person does
(define (visitor-presses? v) (and (eq? (visitor-may v) 'act) (served-presses? (visitor-served v))))

(struct exn:door exn:fail (code))
(define (refuse code message . vs)
  (raise (exn:door (apply format message vs) (current-continuation-marks) code)))
(define (failure id code message)
  (hasheq 'id id 'ok #f 'error (hasheq 'code code 'message message)))

(define (allowed? may o) (enough? may (operation-capability o)))
(define (allowed-operations v [table door-operations])
  (sort (for/list ([(name o) (in-hash table)] #:when (allowed? (visitor-may v) o)) name) string<?))

(define (answer v m [table door-operations])
  (define id (hash-ref m 'id (json-null)))
  (with-handlers ([exn:door? (lambda (e) (failure id (exn:door-code e) (exn-message e)))]
                  [exn:fail? (lambda (e) (failure id "failed" (exn-message e)))]
                  ;; what else the program raised is its own; a break is for who runs this
                  [(lambda (e) (not (exn:break? e))) (lambda (_) (failure id "failed" "it ended without an answer"))])
    (define op (hash-ref m 'op #f))
    (define o (or (hash-ref table op #f)
                  (refuse "unknown-op" "~a; there are: ~a"
                          (cond [(equal? op "act") "this program does not let other programs use what is in its windows"]
                                [(hash-has-key? door-operations op) "this program does not let other programs read its windows"]
                                [else "there is no such request"])
                          (string-join (sort (hash-keys table) string<?) ", "))))
    (unless (allowed? (visitor-may v) o)
      (refuse "not-allowed" (if (eq? (visitor-may v) 'read) "this door lets a client read, and do nothing" "this door lets a client read and ask the person, and do nothing by itself")))
    (define (run) (call-as-author (visitor-author v) (lambda () ((operation-run o) v m))))
    (define said (case (operation-thread o) [(interface) (call-now run)] [else (run)]))
    (hash-set* (if (procedure? said) (said) said) 'id id 'ok #t)))

;; ---- a program's own ------------------------------------------------------------------------------

(struct own (tool op))
(define door-operation? own?)
(define door-operation-tool own-tool)
(struct door-caller (name gone))
(define (door-operation tool run #:thread [thread (if (eq? (door-tool-kind tool) 'ask) 'session 'interface)] #:place [place void])
  (if (command? run) (command-operation tool run place) (procedure-operation tool run thread)))
(define (procedure-operation tool run thread)
  (define (checked m)
    (define input (door-tool-input tool (hash-ref m 'input (hasheq))))
    (when (wrong-input? input) (refuse "bad-request" "~a" (wrong-input-what input)))
    input)
  (define (called v m [input (checked m)])
    (define said (run input (door-caller (visitor-name v) (visitor-gone v))))
    (unless (jsexpr? said) (refuse "failed" "~a gave something that JSON cannot say" (door-tool-name tool)))
    (hasheq 'result said))
  ;; not on the client's thread, which ends with the door: what runs must hear of that, take its question away or come to an end of its own
  (define (called-apart v m [input (checked m)])
    (outlasting (served-outside (visitor-served v)) (lambda () (called v m input))))
  (define (asked v m)
    (define input (checked m))
    (define question (visitor-question v))
    (unless (semaphore-try-wait? question) (refuse "busy" "the person has not answered what you asked before"))
    (dynamic-wind void (lambda () (called-apart v m input)) (lambda () (semaphore-post question))))
  (own tool (operation (door-tool-needs tool) thread (cond [(eq? (door-tool-kind tool) 'ask) asked] [(eq? thread 'session) called-apart] [else called]))))

;; A command by what a client can say: keys and values. The tool may have been written apart from it, for a model's host that loads no window, so the
;; two are held together here
(define (command-operation tool c place)
  (define-values (names needed) (inputs-of (door-tool-schema tool)))
  (define-values (taken taken-needed) (inputs-of (command-schema c)))
  (unless (and (equal? names taken) (andmap (lambda (n) (member n needed)) taken-needed))
    (raise-arguments-error 'door-operation "the tool does not ask for what the command takes" "tool" (door-tool-name tool) "asks for" names "requires" needed
                           "command" (command-id c) "takes" taken "needs" taken-needed))
  (define (run v m)
    (define h (hash-ref m 'input (hasheq)))
    (define problem (door-tool-input tool h))
    (when (wrong-input? problem) (refuse "bad-request" "~a" (wrong-input-what problem)))
    (define gave (with-handlers ([exn:fail:command-input? (lambda (e) (refuse "bad-request" "~a" (exn-message e)))]) (command-run-with c (place) h)))
    (when (off-because? gave) (refuse "off" "~a" (off-because-why gave)))
    (define said (given->json (command-gave c gave)))
    (unless (jsexpr? said) (refuse "failed" "~a gave something that JSON cannot say" (door-tool-name tool)))
    (hasheq 'result said))
  (own tool (operation (door-tool-needs tool) 'interface run)))
(define (inputs-of schema)
  (values (sort (map symbol->string (hash-keys (hash-ref schema 'properties (hasheq)))) string<?) (sort (hash-ref schema 'required '()) string<?)))
(define (given->json v)
  (cond [(command-thing? v) (hasheq 'key (key->json (command-thing-key v)) 'label (command-thing-label v))]
        [(void? v) (json-null)] [(list? v) (map given->json v)] [else v]))
(define (key->json key) (cond [(symbol? key) (symbol->string key)] [(list? key) (map key->json key)] [else key]))
(define (command-door-tool c #:kind kind #:name [name (regexp-replace* #px"[^A-Za-z0-9_-]" (symbol->string (command-id c)) "_")] #:description [description (command-help c)] #:needs [needs kind])
  (door-tool name kind #:title (menu-label-text (command-title c)) #:description description #:inputs (command-schema c) #:needs needs))

;; What thunk gives, on a thread that the door's end does not stop
(define (outlasting custodian thunk)
  (define said #f)
  (sync (parameterize ([current-custodian custodian])
          (thread (lambda () (set! said (with-handlers ([exn:fail? values] [(lambda (_) #t) void]) (box (thunk))))))))
  (cond [(box? said) (unbox said)] [(exn? said) (raise said)] [else (refuse "failed" "it ended without an answer")]))

(define (operations-with own access)
  (define names (map (lambda (o) (door-tool-name (own-tool o))) own))
  (define twice (check-duplicates names))
  (when twice (raise-arguments-error 'open-door "two of the program's operations have the same name" "name" twice))
  (define of-windows
    (case access
      [(act) door-operations]
      [(read) (for/hash ([(name o) (in-hash door-operations)] #:when (eq? (operation-capability o) 'read)) (values name o))]
      [else (hash)]))
  (for/fold ([t of-windows])
            ([o (in-list own)] [name (in-list names)])
    (hash-set t name (own-op o))))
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
  (define act? (and (visitor-presses? v) (not (and (hash-has-key? m 'node) (read-only? w (accessibility-node-id top))))))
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
  (define (only-read) (refuse "not-allowed" "the program lets a client read this, and do nothing in it"))
  (define el (or (element-of w (accessibility-node-id n)) (refuse "no-such-node" "the node is no longer there")))
  (when (within-door-read-only? el) (only-read))
  (define actions (accessibility-node-actions n))
  ;; found among the node's own, so a client's words never become symbols
  (define action (for/first ([name (in-hash-keys actions)] #:when (string=? (symbol->string name) wanted)) name))
  (unless action
    ;; what is off has none to press, and may say why (rally #697)
    (define why (and (memq 'disabled (accessibility-node-states n)) (assq 'description (accessibility-node-extras n))))
    (refuse "no-such-action" "~athe node has no action ~a; it has: ~a" (if (and why (string? (cdr why))) (format "it is off: ~a; " (cdr why)) "") wanted
            (string-join (map symbol->string (accessibility-node-action-names n)) ", ")))
  (define run (hash-ref actions action))
  (define arg (argument (hash-ref m 'arg (json-null))))
  (when (call-for-door (lambda () (if run (run arg) (focus-node! w n)))) (only-read))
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
(define (read-only? w id)
  (define el (element-of w id))
  (or (not el) (within-door-read-only? el)))      ; one that is not found could be anything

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

(define (node->json n may?)
  ;; what is in it too, such as a list's rows, which are no elements of their own
  (define act? (and may? (not (assq 'door-read-only (accessibility-node-extras n)))))
  (define b (accessibility-node-bounds n))
  (hasheq 'id (accessibility-node-id n)
          'role (symbol->string (accessibility-node-role n))
          'control (let ([c (accessibility-node-control n)]) (if c (symbol->string c) (json-null)))
          'name (or (accessibility-node-name n) (json-null))
          'value (let ([v (accessibility-node-value n)])
                   (cond [(protected? n) (json-null)] [(string? v) v] [(real? v) (number v)] [else (json-null)]))
          'states (map symbol->string (accessibility-node-states n))
          'actions (if act? (map symbol->string (accessibility-node-action-names n)) '())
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
                                (map node-text (filter-not accessibility-node-out-of-view? (accessibility-node-children n))))])
             (and (pair? lines) (string-join lines "\n")))
           (accessibility-node-name n)
           "")))
