#lang racket/base
;; The door (layer 8; docs/DESIGN.md §13.6, rally #366): one documented way for a program outside the process, a script
;; or a model, to read what a window means and to do what a person could do in it. It serves the tree assistive
;; technology is given (accessibility-bridge.rkt's window-node) and runs the actions that tree offers, so a client can
;; see and do what a screen reader's user can, and nothing else.
;;
;;   (open-door windows #:name #:act? #:directory) -> a door
;;       windows: the windows it shows, a list, or a thunk that gives the list now (it runs on the interface thread).
;;       #:name: what the program is called in the door's file. #:act? #f: a client reads and can do nothing.
;;       #:directory: where the door's file goes, (door-directory) unless given
;;   (door-close! d)   (door? v)   (door-file d)   (door-port d)   door-version
;;
;; There is no door until a program opens one: requiring this module listens to nothing, and nothing in the
;; environment opens one.
;;
;; Who can come in. The door listens on the loopback address only, so nothing reaches it from another machine. Its
;; first line must carry the door's token, 256 random bits kept in a file only the person who runs the program can
;; read (base/door-wire.rkt). So a client is a program of the same person on the same machine. A connection that
;; has not said the token within `hello-seconds` is closed.
;;
;; What a client gets. For each window: its title and size, and the tree of its nodes with role, name, value, states,
;; bounds, the names of the actions and the plain extras. On request a node's text and its selection. It can run an
;; action a node offers, with a string, a number, a boolean, nothing, or two positions as the argument.
;; What it never gets: the value, text, selection or length of a node whose states have 'protected (a password's
;; field: elements/text-field.rkt with #:obscured?), though it may set one; what a node presents (semantics' #:presents,
;; the application's own value); the clipboard; pixels; anything of a window the program did not name.
;;
;; The format (door-version 1). Lines of JSON, a request and then its reply; "id" is given back as it came.
;;   {"op":"hello","version":1,"token":T}        -> {"ok":true,"version":1,"application":NAME,"can":["read","act"]}
;;   {"op":"windows"}                            -> {"ok":true,"windows":[{"window":N,"title":S,"active":B,"width":W,"height":H}]}
;;   {"op":"tree","window":N[,"node":ID]}        -> {"ok":true,"version":1,"window":N,"focus":ID or null,"root":NODE}
;;       NODE: {"id":ID,"role":S,"name":S or null,"value":S, a number or null,"states":[S],"actions":[S],
;;              "bounds":[x,y,w,h],"extras":{...},"children":[NODE]}
;;   {"op":"text","window":N,"node":ID}          -> {"ok":true,"text":S or null,"protected":B[,"selection":[a,c],"length":L]}
;;   {"op":"act","window":N,"node":ID,"action":S[,"arg":V]}   -> {"ok":true}
;;   a failure: {"ok":false,"error":{"code":S,"message":S}}, code one of refused, version, bad-request, unknown-op,
;;       no-such-window, no-such-node, no-such-action, not-allowed, failed
;; A node's id stays the same for as long as the node is there.
;;
;; Every request runs on the interface thread, at one of its turns (call-now), so it sees a tree that is whole. An
;; action that waits for an answer (a dialog of the system's) answers the client only once it has returned.
(require racket/contract/base racket/string racket/tcp json (only-in racket/os getpid)
         "../base/door-wire.rkt"
         (only-in "../base/geom.rkt" rect-x rect-y rect-w rect-h)
         (only-in "../tree/semantics.rkt" read-text text-content-anchor text-content-caret text-content-length)
         (only-in "../mechanisms/accessibility.rkt" accessibility-node-id accessibility-node-role accessibility-node-name
                  accessibility-node-value accessibility-node-states accessibility-node-bounds accessibility-node-actions
                  accessibility-node-extras accessibility-node-children accessibility-node-text
                  accessibility-node-action-names accessibility-node-read-content accessibility-element
                  accessibility-focus-id)
         (only-in "../runtime/accessibility-bridge.rkt" window-node)
         (only-in "../runtime/root.rkt" root-element root-overlays root-focused root-focus! root-needs-frame?)
         (only-in "window.rkt" window? window-closed? window-root window-run-frame! window-active? window-width
                  window-height root-window-title call-now)
         (only-in "../tree/owner.rkt" check-program))
(define windows/c (or/c (listof window?) (-> (listof window?))))
(provide
 door-version
 (contract-out
  [open-door (->* (windows/c) (#:name string? #:act? boolean? #:directory path-string?) door?)]
  [door? (-> any/c boolean?)]
  [door-close! (-> door? void?)]
  [door-file (-> door? path?)]
  [door-port (-> door? exact-positive-integer?)]))

(define hello-seconds 5)
(define most-connections 16)

;; ids: window -> its number, held weakly. The token is never printed.
(struct door (name file port token windows act? custodian ids [next-id #:mutable] [flush #:mutable] [closed? #:mutable])
  #:property prop:custom-write
  (lambda (d out mode)
    (fprintf out "#<door: ~a on port ~a~a>" (door-name d) (door-port d) (if (door-closed? d) ", closed" ""))))

(struct exn:door exn:fail (code))
(define (refuse code message . vs)
  (raise (exn:door (apply format message vs) (current-continuation-marks) code)))
(define (failure id code message)
  (hasheq 'id id 'ok #f 'error (hasheq 'code code 'message message)))

;; ---- opening and closing --------------------------------------------------------------------------

(define doors-opened 0)

(define (open-door windows #:name [name "rally"] #:act? [act? #t] #:directory [directory (door-directory)])
  (check-program 'open-door)
  (define cust (make-custodian))
  (define listener (parameterize ([current-custodian cust]) (tcp-listen 0 8 #f "127.0.0.1")))
  (define port (let-values ([(_here port _there _port) (tcp-addresses listener #t)]) port))
  (define token (fresh-token))
  (set! doors-opened (add1 doors-opened))
  (define file
    (path->complete-path
     (build-path directory (format "~a-~a-~a.json" (file-name-of name) (getpid) doors-opened))))
  (define d (door name file port token (if (procedure? windows) windows (lambda () windows)) act? cust
                  (make-weak-hasheq) 1 #f #f))
  (with-handlers ([exn:fail? (lambda (e) (custodian-shutdown-all cust) (raise e))])
    (write-door-file! file (hasheq 'rally-door door-version 'name name 'pid (getpid) 'port port 'token token)))
  ;; the file goes when the program exits, however it was left
  (set-door-flush! d (plumber-add-flush! (current-plumber) (lambda (_) (remove-file! d))))
  (parameterize ([current-custodian cust])
    (thread (lambda () (accept-loop d listener))))
  d)

(define (file-name-of name)
  (define safe (regexp-replace* #rx"[^A-Za-z0-9._-]" name "_"))
  (if (regexp-match? #rx"[A-Za-z0-9]" safe) safe "rally"))

(define (remove-file! d)
  (with-handlers ([exn:fail:filesystem? void])
    (when (file-exists? (door-file d)) (delete-file (door-file d)))))

(define (door-close! d)
  (unless (door-closed? d)
    (set-door-closed?! d #t)
    (remove-file! d)
    (plumber-flush-handle-remove! (door-flush d))
    (custodian-shutdown-all (door-custodian d)))
  (void))

;; ---- connections ----------------------------------------------------------------------------------

;; Each connection's ports are in a custodian of their own, so closing them is one call; its thread is in the door's,
;; so it ends by itself when a read fails and gives its place back.
(define (accept-loop d listener)
  (define places (make-semaphore most-connections))
  (let loop ()
    (define cust (make-custodian (door-custodian d)))
    (define-values (in out)
      (with-handlers ([exn:fail:network? (lambda (_) (sleep 0.1) (values #f #f))])
        (parameterize ([current-custodian cust]) (tcp-accept listener))))
    (cond
      [(and in (semaphore-try-wait? places))
       (thread (lambda ()
                 (dynamic-wind void
                               (lambda () (serve d in out cust))
                               (lambda () (semaphore-post places) (custodian-shutdown-all cust)))))]
      [else (custodian-shutdown-all cust)])
    (loop)))

(define (serve d in out cust)
  (define greeted? (box #f))
  (thread (lambda () (sleep hello-seconds) (unless (unbox greeted?) (custodian-shutdown-all cust))))
  ;; the other side went, or was closed for saying nothing: the connection ends. A line that cannot be read is
  ;; answered, where there is still someone to answer, and ends it too
  (with-handlers ([exn:fail? (lambda (e)
                               (with-handlers ([exn:fail? void])
                                 (when (unbox greeted?)
                                   (write-message out (failure (json-null) "bad-request" (exn-message e))))))])
    (define hello (read-message in))
    (unless (eof-object? hello)
      (define reply (greet d hello))
      (when (hash-ref reply 'ok) (set-box! greeted? #t))
      (write-message out reply)
      (when (hash-ref reply 'ok)
        (let loop ()
          (define m (read-message in))
          (unless (eof-object? m)
            (write-message out (answer d m))
            (loop)))))))

(define (greet d m)
  (define id (hash-ref m 'id (json-null)))
  (define token (hash-ref m 'token #f))
  (cond
    [(not (and (equal? (hash-ref m 'op #f) "hello") (string? token) (same-token? token (door-token d))))
     (failure id "refused" "the first line is a hello with this door's token")]
    [(not (eqv? (hash-ref m 'version #f) door-version))
     (hash-set (failure id "version" (format "this door speaks version ~a" door-version)) 'versions (list door-version))]
    [else (hasheq 'id id 'ok #t 'version door-version 'application (door-name d)
                  'can (if (door-act? d) '("read" "act") '("read")))]))

(define (answer d m)
  (define id (hash-ref m 'id (json-null)))
  (with-handlers ([exn:door? (lambda (e) (failure id (exn:door-code e) (exn-message e)))]
                  [exn:fail? (lambda (e) (failure id "failed" (exn-message e)))])
    (hash-set* (call-now (lambda () (perform d m))) 'id id 'ok #t)))

;; ---- requests, on the interface thread ------------------------------------------------------------

(define (perform d m)
  (define op (hash-ref m 'op #f))
  (cond
    [(equal? op "windows")
     (hasheq 'windows (for/list ([w (in-list (open-windows d))]) (window->json d w)))]
    [(equal? op "tree")
     (define w (window-of d m))
     (define top (tree-of w))
     (hasheq 'version door-version
             'window (window-id d w)
             'focus (or (accessibility-focus-id (root-focused (window-root w))) (json-null))
             'root (node->json d (if (hash-has-key? m 'node) (node-of top m) top)))]
    [(equal? op "text")
     (define n (node-of (tree-of (window-of d m)) m))
     (define content (and (not (protected? n)) (accessibility-node-read-content n)))
     (define said (hasheq 'text (or (node-text n) (json-null)) 'protected (protected? n)))
     (if content
         (hash-set* said
                    'selection (list (text-content-anchor content) (text-content-caret content))
                    'length (text-content-length content))
         said)]
    [(equal? op "act")
     (unless (door-act? d) (refuse "not-allowed" "this door lets a client read, and do nothing"))
     (define w (window-of d m))
     (define n (node-of (tree-of w) m))
     (define wanted (field m 'action string? "the name of an action"))
     (define actions (accessibility-node-actions n))
     ;; found among the node's own, so a client's words never become symbols
     (define action (for/first ([name (in-hash-keys actions)] #:when (string=? (symbol->string name) wanted)) name))
     (unless action
       (refuse "no-such-action" "the node has no action ~a; it has: ~a" wanted
               (string-join (map symbol->string (accessibility-node-action-names n)) ", ")))
     (define run (hash-ref actions action))
     (define arg (argument (hash-ref m 'arg (json-null))))
     (if run (run arg) (focus-node! w n))
     (hasheq)]
    [else (refuse "unknown-op" "there is no such request; there are: windows, tree, text, act")]))

(define (field m name ok? what)
  (define v (hash-ref m name #f))
  (unless (ok? v) (refuse "bad-request" "~a: expected ~a" name what))
  v)

(define (open-windows d)
  (define ws ((door-windows d)))
  (unless (and (list? ws) (andmap window? ws))
    (refuse "failed" "the program's list of windows is not one"))
  (filter (lambda (w) (not (window-closed? w))) ws))
(define (window-id d w)
  (or (hash-ref (door-ids d) w #f)
      (let ([n (door-next-id d)])
        (set-door-next-id! d (add1 n))
        (hash-set! (door-ids d) w n)
        n)))
(define (window-of d m)
  (define id (field m 'window exact-positive-integer? "a window's number"))
  (or (for/first ([w (in-list (open-windows d))] #:when (eqv? (window-id d w) id)) w)
      (refuse "no-such-window" "there is no window ~a" id)))
(define (window->json d w)
  (hasheq 'window (window-id d w)
          'title (or (root-window-title (window-root w)) "")
          'active (and (window-active? w) #t)
          'width (window-width w)
          'height (window-height w)))

;; The window's tree as a person would see it now: what changed since the last frame is laid out first.
(define (tree-of w)
  (define r (window-root w))
  (when (root-needs-frame? r) (window-run-frame! w))
  (window-node r))
(define (node-of top m)
  (define id (field m 'node exact-positive-integer? "a node's id"))
  (or (let loop ([n top])
        (if (eqv? (accessibility-node-id n) id)
            n
            (for/or ([k (in-list (accessibility-node-children n))]) (loop k))))
      (refuse "no-such-node" "there is no node ~a in the window now" id)))

;; The focus is the one action with no procedure of its own (accessibility.rkt): the root gives it.
(define (focus-node! w n)
  (define r (window-root w))
  (define el (for/or ([top (in-list (cons (root-element r) (root-overlays r)))])
               (accessibility-element top (accessibility-node-id n))))
  (unless el (refuse "no-such-node" "the node is no longer there"))
  (root-focus! r el)
  (void))

;; ---- what is said of a node -----------------------------------------------------------------------

;; A password's field. Nothing that follows from its characters leaves: not the dots it shows, which say how many.
(define (protected? n) (and (memq 'protected (accessibility-node-states n)) #t))

(define (node->json d n)
  (define secret? (protected? n))
  (define b (accessibility-node-bounds n))
  (hasheq 'id (accessibility-node-id n)
          'role (symbol->string (accessibility-node-role n))
          'name (or (accessibility-node-name n) (json-null))
          'value (let ([v (accessibility-node-value n)])
                   (cond [secret? (json-null)] [(string? v) v] [(real? v) (number v)] [else (json-null)]))
          'states (map symbol->string (accessibility-node-states n))
          'actions (if (door-act? d) (map symbol->string (accessibility-node-action-names n)) '())
          'bounds (list (number (rect-x b)) (number (rect-y b)) (number (rect-w b)) (number (rect-h b)))
          'extras (for*/hasheq ([p (in-list (accessibility-node-extras n))]
                                #:when (or (not secret?) (eq? (car p) 'description))
                                [v (in-value (plain (cdr p)))]
                                #:unless (void? v))
                    (values (car p) v))
          'children (for/list ([k (in-list (accessibility-node-children n))]) (node->json d k))))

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

;; What an action is given: nothing, a string, a number, a boolean, or two positions (a selection's ends).
(define (argument v)
  (cond [(eq? v (json-null)) #f]
        [(or (string? v) (boolean? v) (real? v)) v]
        [(and (list? v) (= (length v) 2) (andmap exact-integer? v)) (cons (car v) (cadr v))]
        [else (refuse "bad-request" "arg: expected a string, a number, true, false, null or two whole numbers")]))
